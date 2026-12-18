import 'dart:io';

import '../process_runner.dart';

/// Fail fast instead of prompting when SSH credentials are missing or the
/// host is down.
const _sshOptions = ['-o', 'BatchMode=yes', '-o', 'ConnectTimeout=20'];

/// Exchanges archive folders with another machine over SSH.
///
/// Each machine writes only its own folder in the archive, so this pushes
/// this machine's folder and pulls every other folder. It never deletes, so
/// both machines keep everything either one has archived.
class RemoteSync {
  RemoteSync({
    required this.runProcess,
    required this.host,
    required this.remoteArchive,
  });

  final ProcessRunner runProcess;

  /// SSH destination, such as a host name from `~/.ssh/config`.
  final String host;

  /// Archive folder on [host], relative to its home folder.
  final String remoteArchive;

  /// Pushes `localArchive/machine` to [host] and pulls the other machines'
  /// folders from it. Returns a message for each step that failed.
  Future<List<String>> exchange(Directory localArchive, String machine) async {
    final quoted = "'${remoteArchive.replaceAll("'", r"'\''")}'";
    final prepare = await _run('ssh', [
      ..._sshOptions,
      host,
      'mkdir -p $quoted && chmod 700 $quoted',
    ]);
    if (prepare != null) return [prepare];
    final rsync = [
      '-a',
      '--timeout=600',
      '-e',
      ['ssh', ..._sshOptions].join(' '),
      // A database snapshot still being written on either machine. The next
      // run copies the finished file.
      '--exclude=*.tmp-*',
    ];
    final local = localArchive.path;
    return [
      ?await _run('rsync', [
        ...rsync,
        '$local/$machine/',
        '$host:$remoteArchive/$machine/',
      ]),
      ?await _run('rsync', [
        ...rsync,
        '--exclude=/$machine/',
        '$host:$remoteArchive/',
        '$local/',
      ]),
    ];
  }

  /// Runs a command and returns a failure message, or null if it worked.
  Future<String?> _run(String executable, List<String> arguments) async {
    final result = await runProcess(executable, arguments);
    if (result.exitCode == 0) return null;
    return '$executable ${arguments.last} exited ${result.exitCode}: '
        '${'${result.stderr}'.trim()}';
  }
}
