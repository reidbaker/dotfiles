import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/database_snapshot.dart';
import 'package:dotfiles/src/agent_log_backup/sqlite_library.dart';
import 'package:path/path.dart' as p;
import 'package:test/test.dart';

void main() {
  final sqlite = SqliteLibrary.system();
  late Directory temp;

  setUp(() => temp = Directory.systemTemp.createTempSync('db_snapshot_test'));
  tearDown(() => temp.deleteSync(recursive: true));

  File file(String name) => File(p.join(temp.path, name));

  /// Creates a WAL-mode database at [source] holding one row with [value] and
  /// returns the open connection. While it stays open, the row lives only in
  /// the `-wal` file.
  SqliteDatabase createWalDatabase(File source, String value) {
    return sqlite.open(source.path, SqliteOpenMode.readWriteCreate)
      ..execute('PRAGMA journal_mode=WAL')
      ..execute('PRAGMA wal_autocheckpoint=0')
      ..execute('CREATE TABLE t(v TEXT)')
      ..execute("INSERT INTO t VALUES ('$value')");
  }

  /// Creates a closed WAL-mode database file with no `-wal` or `-shm` file
  /// next to it, like an agent conversation nobody has open.
  void createIdleDatabase(File source, String value) {
    createWalDatabase(source, value).close();
    // macOS keeps an empty -wal and a -shm file after close; Linux doesn't.
    for (final suffix in ['-wal', '-shm']) {
      final leftover = File('${source.path}$suffix');
      if (!leftover.existsSync()) continue;
      if (suffix == '-wal') expect(leftover.lengthSync(), 0);
      leftover.deleteSync();
    }
  }

  bool contains(File f, String text) =>
      String.fromCharCodes(f.readAsBytesSync()).contains(text);

  group('snapshotDatabase', () {
    test('copies rows that are still only in the source -wal file', () {
      final source = file('live.db');
      final writer = createWalDatabase(source, 'needle-in-wal');
      addTearDown(writer.close);
      expect(contains(source, 'needle-in-wal'), isFalse);

      final copy = file('archive/live.db');
      snapshotDatabase(sqlite, source, copy);

      expect(contains(copy, 'needle-in-wal'), isTrue);
    });

    test('writes one self-contained file in rollback journal mode', () {
      final source = file('live.db');
      final writer = createWalDatabase(source, 'row');
      addTearDown(writer.close);

      final copy = file('archive/live.db');
      snapshotDatabase(sqlite, source, copy);

      // Bytes 18 and 19 of the header are 1 for rollback journal, 2 for WAL.
      expect(copy.readAsBytesSync().sublist(18, 20), [1, 1]);
      expect(File('${copy.path}-wal').existsSync(), isFalse);
    });

    test('copies an idle database without adding files next to it', () {
      final source = file('idle.db');
      createIdleDatabase(source, 'needle-idle');

      final copy = file('archive/idle.db');
      snapshotDatabase(sqlite, source, copy);

      expect(contains(copy, 'needle-idle'), isTrue);
      expect(
        temp.listSync().map((e) => p.basename(e.path)),
        unorderedEquals(['idle.db', 'archive']),
      );
    });

    test('stamps the copy with the time of the last source write', () {
      final source = file('a.db');
      createIdleDatabase(source, 'row');
      final lastWrite = DateTime(2026, 1, 2, 3, 4, 5);
      source.setLastModifiedSync(lastWrite);

      final copy = file('archive/a.db');
      snapshotDatabase(sqlite, source, copy);

      expect(copy.lastModifiedSync(), lastWrite);
    });

    test('replaces an older copy', () {
      final source = file('a.db');
      final copy = file('archive/a.db');
      createIdleDatabase(source, 'first');
      snapshotDatabase(sqlite, source, copy);

      sqlite.open(source.path, SqliteOpenMode.readWriteCreate)
        ..execute("INSERT INTO t VALUES ('second')")
        ..close();
      snapshotDatabase(sqlite, source, copy);

      expect(contains(copy, 'second'), isTrue);
    });

    test('throws and leaves no partial copy when the source is broken', () {
      final source = file('broken.db')..writeAsStringSync('not a database');
      final copy = file('archive/broken.db');

      expect(
        () => snapshotDatabase(sqlite, source, copy),
        throwsA(isA<SqliteException>()),
      );
      expect(Directory(p.join(temp.path, 'archive')).listSync(), isEmpty);
    });
  });

  group('needsSnapshot', () {
    late File source;
    late File copy;

    setUp(() {
      source = file('a.db');
      copy = file('archive/a.db');
      createIdleDatabase(source, 'row');
    });

    test('is true when there is no copy yet', () {
      expect(needsSnapshot(source, copy), isTrue);
    });

    test('is false right after a snapshot', () {
      snapshotDatabase(sqlite, source, copy);

      expect(needsSnapshot(source, copy), isFalse);
    });

    test('is true after the source changes', () {
      snapshotDatabase(sqlite, source, copy);
      source.setLastModifiedSync(DateTime.now().add(const Duration(hours: 1)));

      expect(needsSnapshot(source, copy), isTrue);
    });

    test('is true after the source -wal file changes', () {
      snapshotDatabase(sqlite, source, copy);
      File('${source.path}-wal')
        ..writeAsStringSync('')
        ..setLastModifiedSync(DateTime.now().add(const Duration(hours: 1)));

      expect(needsSnapshot(source, copy), isTrue);
    });
  });
}
