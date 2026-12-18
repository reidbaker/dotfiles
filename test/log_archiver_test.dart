import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/log_archiver.dart';
import 'package:dotfiles/src/agent_log_backup/sqlite_library.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:path/path.dart' as p;
import 'package:test/test.dart';

void main() {
  final sqlite = SqliteLibrary.system();
  late Directory temp;
  late Directory gemini;
  late Directory archive;

  setUp(() {
    temp = Directory.systemTemp.createTempSync('log_archiver_test');
    gemini = Directory(p.join(temp.path, 'gemini'))..createSync();
    archive = Directory(p.join(temp.path, 'archive'));
  });
  tearDown(() => temp.deleteSync(recursive: true));

  void write(String relative, [String content = 'x']) =>
      File(p.join(gemini.path, relative))
        ..createSync(recursive: true)
        ..writeAsStringSync(content);

  void createDatabase(String relative) {
    final path = p.join(gemini.path, relative);
    File(path).parent.createSync(recursive: true);
    sqlite.open(path, SqliteOpenMode.readWriteCreate)
      ..execute('CREATE TABLE t(v TEXT)')
      ..close();
  }

  bool archived(String relative) =>
      FileSystemEntity.typeSync(p.join(archive.path, relative)) !=
      FileSystemEntityType.notFound;

  LogArchiver archiver([ProcessRunner runProcess = Process.run]) =>
      LogArchiver(sqlite: sqlite, runProcess: runProcess);

  test('copies transcripts and artifacts but skips scratch', () async {
    write('jetski/brain/c1/.system_generated/logs/transcript.jsonl');
    write('jetski/brain/c1/plan.md');
    write('jetski/brain/c1/scratch/repo/big.bin');
    createDatabase('jetski/conversations/c1.db');

    final results = await archiver().archive(gemini, archive);

    expect(results.single.failures, isEmpty);
    expect(
      archived('jetski/brain/c1/.system_generated/logs/transcript.jsonl'),
      isTrue,
    );
    expect(archived('jetski/brain/c1/plan.md'), isTrue);
    expect(archived('jetski/brain/c1/scratch'), isFalse);
    expect(archived('jetski/conversations/c1.db'), isTrue);
  });

  test('keeps archived conversations after the source deletes them', () async {
    write('jetski/brain/c1/plan.md');
    createDatabase('jetski/conversations/c1.db');
    await archiver().archive(gemini, archive);

    Directory(p.join(gemini.path, 'jetski/brain/c1'))
        .deleteSync(recursive: true);
    File(p.join(gemini.path, 'jetski/conversations/c1.db')).deleteSync();
    await archiver().archive(gemini, archive);

    expect(archived('jetski/brain/c1/plan.md'), isTrue);
    expect(archived('jetski/conversations/c1.db'), isTrue);
  });

  test('copies only databases that changed since the last run', () async {
    createDatabase('jetski/conversations/c1.db');
    createDatabase('jetski/conversations/c2.db');
    await archiver().archive(gemini, archive);
    File(p.join(gemini.path, 'jetski/conversations/c2.db'))
        .setLastModifiedSync(DateTime.now().add(const Duration(hours: 1)));

    final results = await archiver().archive(gemini, archive);

    expect(results.single.databasesCopied, 1);
    expect(results.single.databasesUnchanged, 1);
  });

  test('archives the summary database and older conversation files', () async {
    createDatabase('jetski/conversation_summaries.db');
    write('jetski/conversations/old.pb');

    await archiver().archive(gemini, archive);

    expect(archived('jetski/conversation_summaries.db'), isTrue);
    expect(archived('jetski/conversations/old.pb'), isTrue);
  });

  test('does not copy raw -wal or -shm files', () async {
    createDatabase('jetski/conversations/c1.db');
    write('jetski/conversations/c1.db-wal', '');
    write('jetski/conversations/c1.db-shm', '');

    await archiver().archive(gemini, archive);

    expect(archived('jetski/conversations/c1.db'), isTrue);
    expect(archived('jetski/conversations/c1.db-wal'), isFalse);
    expect(archived('jetski/conversations/c1.db-shm'), isFalse);
  });

  test('archives every app folder that has conversations', () async {
    createDatabase('jetski/conversations/c1.db');
    createDatabase('antigravity-cli/conversations/c2.db');
    write('skills/foo/SKILL.md');

    final results = await archiver().archive(gemini, archive);

    expect(results.map((r) => r.app), ['antigravity-cli', 'jetski']);
    expect(archived('antigravity-cli/conversations/c2.db'), isTrue);
    expect(archived('skills'), isFalse);
  });

  test('reports a broken database and still copies the others', () async {
    createDatabase('jetski/conversations/good.db');
    write('jetski/conversations/bad.db', 'not a database');

    final results = await archiver().archive(gemini, archive);

    expect(results.single.failures, [contains('bad.db')]);
    expect(archived('jetski/conversations/good.db'), isTrue);
  });

  group('when rsync exits with', () {
    setUp(() {
      write('jetski/brain/c1/plan.md');
      Directory(p.join(gemini.path, 'jetski/conversations')).createSync();
    });

    ProcessRunner exitingWith(int code) =>
        (executable, arguments) async =>
            ProcessResult(0, code, '', 'rsync said $code');

    test('24 (files vanished mid-copy), it is not a failure', () async {
      final results = await archiver(exitingWith(24)).archive(gemini, archive);

      expect(results.single.failures, isEmpty);
    });

    test('23 once (how macOS rsync reports a vanished file), it retries '
        'and succeeds', () async {
      final codes = [23, 0, 0];
      final calls = <List<String>>[];
      final results = await archiver((executable, arguments) async {
        calls.add(arguments);
        return ProcessResult(0, codes.removeAt(0), '', '');
      }).archive(gemini, archive);

      expect(results.single.failures, isEmpty);
      expect(codes, isEmpty);
      expect(calls[1], calls[0], reason: 'the retry repeats the same copy');
    });

    test('another error, it reports a failure', () async {
      final results = await archiver(exitingWith(23)).archive(gemini, archive);

      expect(results.single.failures, contains(contains('rsync said 23')));
    });
  });
}
