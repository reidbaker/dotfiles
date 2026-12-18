import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/sqlite_library.dart';
import 'package:path/path.dart' as p;
import 'package:test/test.dart';

void main() {
  final sqlite = SqliteLibrary.system();
  late Directory temp;

  setUp(() => temp = Directory.systemTemp.createTempSync('sqlite_test'));
  tearDown(() => temp.deleteSync(recursive: true));

  String path(String name) => p.join(temp.path, name);

  test('creates a database file and runs statements', () {
    sqlite.open(path('a.db'), SqliteOpenMode.readWriteCreate)
      ..execute('CREATE TABLE t(v TEXT)')
      ..execute("INSERT INTO t VALUES ('hello-sqlite')")
      ..close();

    final bytes = File(path('a.db')).readAsBytesSync();
    expect(String.fromCharCodes(bytes), contains('hello-sqlite'));
  });

  test('reports SQL errors with the SQLite message', () {
    final db = sqlite.open(path('a.db'), SqliteOpenMode.readWriteCreate);
    addTearDown(db.close);

    expect(
      () => db.execute('NOT SQL'),
      throwsA(
        isA<SqliteException>().having(
          (e) => e.message,
          'message',
          contains('syntax error'),
        ),
      ),
    );
  });

  test('refuses to open a missing file read-only', () {
    expect(
      () => sqlite.open(path('missing.db'), SqliteOpenMode.readOnly),
      throwsA(isA<SqliteException>()),
    );
  });

  test('rejects writes in immutable mode', () {
    sqlite.open(path('a.db'), SqliteOpenMode.readWriteCreate)
      ..execute('CREATE TABLE t(v TEXT)')
      ..close();
    final db = sqlite.open(path('a.db'), SqliteOpenMode.immutable);
    addTearDown(db.close);

    expect(
      () => db.execute("INSERT INTO t VALUES ('x')"),
      throwsA(isA<SqliteException>()),
    );
  });
}
