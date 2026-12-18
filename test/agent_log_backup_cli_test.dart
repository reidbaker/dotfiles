import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/cli.dart';
import 'package:dotfiles/src/agent_log_backup/sqlite_library.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:path/path.dart' as p;
import 'package:test/test.dart';

void main() {
  final sqlite = SqliteLibrary.system();
  late Directory home;
  late StringBuffer out;
  late StringBuffer err;

  setUp(() {
    home = Directory.systemTemp.createTempSync('agent_log_backup_cli_test');
    out = StringBuffer();
    err = StringBuffer();
  });
  tearDown(() => home.deleteSync(recursive: true));

  String path(String relative) => p.join(home.path, relative);

  void createDatabase(String relative) {
    File(path(relative)).parent.createSync(recursive: true);
    sqlite.open(path(relative), SqliteOpenMode.readWriteCreate)
      ..execute('CREATE TABLE t(v TEXT)')
      ..close();
  }

  Future<int> run(
    List<String> args, {
    ProcessRunner runProcess = Process.run,
  }) => runAgentLogBackupCli(
    args,
    homeDir: home.path,
    defaultMachine: 'laptop',
    sqlite: sqlite,
    runProcess: runProcess,
    out: out,
    err: err,
  );

  test('--help prints usage', () async {
    expect(await run(['--help']), 0);
    expect(out.toString(), contains('--remote'));
  });

  test('an unknown option is a usage error', () async {
    expect(await run(['--bogus']), 64);
    expect(err.toString(), contains('--archive'));
  });

  test('archives into this machine\'s folder and prints a summary', () async {
    createDatabase('.gemini/jetski/conversations/c1.db');

    expect(await run([]), 0);

    final copy = path('agent-log-archive/laptop/jetski/conversations/c1.db');
    expect(File(copy).existsSync(), isTrue);
    expect(out.toString(), contains('jetski: copied 1, unchanged 0'));
  });

  test('makes the archive folder readable only by its owner', () async {
    createDatabase('.gemini/jetski/conversations/c1.db');

    await run([]);

    final mode = File(path('agent-log-archive')).statSync().mode;
    expect(mode & 0x1ff, 0x1c0); // 0700
  });

  test('exits 1 and prints the problem when a database fails', () async {
    File(path('.gemini/jetski/conversations/bad.db'))
      ..createSync(recursive: true)
      ..writeAsStringSync('not a database');

    expect(await run([]), 1);
    expect(err.toString(), contains('bad.db'));
  });

  test('reports a missing agent folder and still exchanges', () async {
    final executables = <String>[];
    Future<ProcessResult> recording(String executable, List<String> args) {
      executables.add(executable);
      return Future.value(ProcessResult(0, 0, '', ''));
    }

    final code = await run([
      '--gemini-dir=${path('missing')}',
      '--remote=workstation',
    ], runProcess: recording);

    expect(code, 1);
    expect(err.toString(), contains(path('missing')));
    expect(executables, contains('ssh'));
  });

  test('with --remote, exits 1 when the remote is unreachable', () async {
    createDatabase('.gemini/jetski/conversations/c1.db');
    Future<ProcessResult> unreachable(String executable, List<String> args) =>
        executable == 'ssh'
        ? Future.value(ProcessResult(0, 255, '', 'ssh: no route to host'))
        : Process.run(executable, args);

    final code = await run(['--remote=workstation'], runProcess: unreachable);

    expect(code, 1);
    expect(err.toString(), contains('no route to host'));
    expect(
      File(path('agent-log-archive/laptop/jetski/conversations/c1.db'))
          .existsSync(),
      isTrue,
    );
  });
}
