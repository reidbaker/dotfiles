import 'dart:io';

import 'package:args/args.dart';
import 'package:path/path.dart' as p;

import '../process_runner.dart';
import 'log_archiver.dart';
import 'remote_sync.dart';
import 'sqlite_library.dart';

const _usageExitCode = 64;

ArgParser _buildParser(String homeDir, String defaultMachine) => ArgParser()
  ..addFlag('help', abbr: 'h', negatable: false, help: 'Show this help.')
  ..addOption(
    'archive',
    help: 'Archive folder. Each machine writes its own subfolder.',
    defaultsTo: p.join(homeDir, 'agent-log-archive'),
  )
  ..addOption(
    'gemini-dir',
    help: 'Folder that holds the agent app folders.',
    defaultsTo: p.join(homeDir, '.gemini'),
  )
  ..addOption(
    'machine',
    help: "Name of this machine's subfolder in the archive.",
    defaultsTo: defaultMachine,
  )
  ..addOption(
    'remote',
    help:
        'SSH host to exchange archives with: push this machine\'s '
        'subfolder there and pull the other machines\' subfolders.',
  )
  ..addOption(
    'remote-archive',
    help: 'Archive folder on the remote host, relative to its home folder.',
    defaultsTo: 'agent-log-archive',
  );

String _usage(ArgParser parser) => '''
Copies agent logs (transcripts, artifacts, and conversation databases) from
~/.gemini into an archive that is never pruned or deleted from.

Usage: agent-log-backup [options]

${parser.usage}''';

/// Runs the agent log backup and returns the process exit code: 0 when every
/// step worked, 1 when any step failed, 64 for bad arguments.
Future<int> runAgentLogBackupCli(
  List<String> args, {
  required String homeDir,
  required String defaultMachine,
  required SqliteLibrary sqlite,
  required ProcessRunner runProcess,
  required StringSink out,
  required StringSink err,
}) async {
  final parser = _buildParser(homeDir, defaultMachine);
  final ArgResults options;
  try {
    options = parser.parse(args);
  } on FormatException catch (e) {
    err
      ..writeln(e.message)
      ..writeln(_usage(parser));
    return _usageExitCode;
  }
  if (options.flag('help')) {
    out.writeln(_usage(parser));
    return 0;
  }
  final archive = Directory(options.option('archive')!)
    ..createSync(recursive: true);
  final failures = [
    ?await _makePrivate(runProcess, archive),
    ...await _archiveLocal(options, archive, sqlite, runProcess, out),
    ...await _exchange(options, archive, runProcess, out),
  ];
  failures.forEach(err.writeln);
  return failures.isEmpty ? 0 : 1;
}

Future<String?> _makePrivate(ProcessRunner runProcess, Directory dir) async {
  final result = await runProcess('chmod', ['700', dir.path]);
  if (result.exitCode == 0) return null;
  return 'chmod ${dir.path} exited ${result.exitCode}: ${result.stderr}';
}

Future<List<String>> _archiveLocal(
  ArgResults options,
  Directory archive,
  SqliteLibrary sqlite,
  ProcessRunner runProcess,
  StringSink out,
) async {
  final machineArchive = Directory(
    p.join(archive.path, options.option('machine')!),
  );
  final geminiDir = Directory(options.option('gemini-dir')!);
  if (!geminiDir.existsSync()) {
    return ['Agent folder not found: ${geminiDir.path}'];
  }
  final results = await LogArchiver(
    sqlite: sqlite,
    runProcess: runProcess,
  ).archive(geminiDir, machineArchive);
  for (final result in results) {
    out.writeln(
      '${result.app}: copied ${result.databasesCopied}, '
      'unchanged ${result.databasesUnchanged}',
    );
  }
  return [for (final result in results) ...result.failures];
}

Future<List<String>> _exchange(
  ArgResults options,
  Directory archive,
  ProcessRunner runProcess,
  StringSink out,
) async {
  final host = options.option('remote');
  if (host == null) return const [];
  final failures = await RemoteSync(
    runProcess: runProcess,
    host: host,
    remoteArchive: options.option('remote-archive')!,
  ).exchange(archive, options.option('machine')!);
  if (failures.isEmpty) out.writeln('Exchanged archives with $host');
  return failures;
}
