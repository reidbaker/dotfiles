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

    test('stamps the copy with the source time from before the copy', () {
      final source = file('live.db');
      final writer = createWalDatabase(source, 'row');
      addTearDown(writer.close);
      final before = DateTime(2026, 1, 1);
      final copy = file('archive/live.db');

      snapshotDatabase(
        sqlite,
        source,
        copy,
        modified: writeDuringCopy(
          copy,
          before: before,
          during: DateTime(2026, 1, 2),
        ),
        retryDelay: Duration.zero,
      );

      expect(copy.lastModifiedSync(), before);
    });

    test('copies again when a write landed during a copy without locks', () {
      final source = file('idle.db');
      createIdleDatabase(source, 'row');
      final during = DateTime(2026, 1, 2);
      final copy = file('archive/idle.db');

      snapshotDatabase(
        sqlite,
        source,
        copy,
        modified: writeDuringCopy(
          copy,
          before: DateTime(2026, 1, 1),
          during: during,
          once: true,
        ),
        retryDelay: Duration.zero,
      );

      expect(copy.lastModifiedSync(), during);
    });

    test('does not copy again when only the -wal file came or went', () {
      final source = file('idle.db');
      createIdleDatabase(source, 'row');
      // Another client opened the database and left an empty -wal file.
      final wal = File('${source.path}-wal')..writeAsStringSync('');
      final mainFile = DateTime(2026, 1, 1);
      var tick = 0;

      snapshotDatabase(
        sqlite,
        source,
        file('archive/idle.db'),
        modified: (f) => f.path == wal.path
            ? DateTime(2026, 2).add(Duration(seconds: tick++))
            : mainFile,
        retryDelay: Duration.zero,
      );

      expect(file('archive/idle.db').existsSync(), isTrue);
    });

    test('keeps the old copy when the source changes during every try', () {
      final source = file('idle.db');
      createIdleDatabase(source, 'row');
      final copy = file('archive/idle.db');
      snapshotDatabase(sqlite, source, copy);
      final oldCopy = copy.readAsBytesSync();
      var tick = 0;

      expect(
        () => snapshotDatabase(
          sqlite,
          source,
          copy,
          modified: (_) => DateTime(2026).add(Duration(seconds: tick++)),
          retryDelay: Duration.zero,
        ),
        throwsA(isA<FileSystemException>()),
      );
      expect(copy.readAsBytesSync(), oldCopy);
      expect(copy.parent.listSync().map((e) => p.basename(e.path)), [
        'idle.db',
      ]);
    });

    group('temp files left next to the copy', () {
      late Directory archive;

      setUp(() {
        createIdleDatabase(file('a.db'), 'row');
        archive = Directory(p.join(temp.path, 'archive'))..createSync();
      });

      void leave(String name, {required Duration age}) =>
          File(p.join(archive.path, name))
            ..writeAsStringSync('')
            ..setLastModifiedSync(DateTime.now().subtract(age));

      List<String> archived() =>
          archive.listSync().map((e) => p.basename(e.path)).toList();

      test('are removed when a killed run left them for this database', () {
        const old = Duration(hours: 2);
        leave('a.db.tmp-1', age: old);
        leave('a.db.tmp-1-journal', age: old);
        leave('b.db.tmp-1', age: old);

        snapshotDatabase(sqlite, file('a.db'), file('archive/a.db'));

        expect(archived(), unorderedEquals(['a.db', 'b.db.tmp-1']));
      });

      test('are kept while another run may still be writing them', () {
        leave('a.db.tmp-2', age: Duration.zero);

        snapshotDatabase(sqlite, file('a.db'), file('archive/a.db'));

        expect(archived(), unorderedEquals(['a.db', 'a.db.tmp-2']));
      });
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

    test('is false right after a snapshot of writes still in the -wal', () {
      final live = file('live.db');
      final writer = createWalDatabase(live, 'row');
      addTearDown(writer.close);
      // Make the -wal clearly newer than the main file, as it is while an
      // agent has the conversation open.
      live.setLastModifiedSync(DateTime(2026, 1, 1));
      final liveCopy = file('archive/live.db');

      snapshotDatabase(sqlite, live, liveCopy);

      expect(needsSnapshot(live, liveCopy), isFalse);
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

/// Fakes file modified times: [before] until the copy's temp file exists,
/// then [during], as if a write landed while the copy ran. With [once],
/// only the first check after the copy sees the write, and later checks
/// keep seeing [during].
DateTime Function(File) writeDuringCopy(
  File copy, {
  required DateTime before,
  required DateTime during,
  bool once = false,
}) {
  var seen = false;
  return (_) {
    final copying = File('${copy.path}.tmp-$pid').existsSync();
    if (copying || (once && seen)) {
      seen = true;
      return during;
    }
    return before;
  };
}
