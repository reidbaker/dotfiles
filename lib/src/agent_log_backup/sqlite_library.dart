import 'dart:ffi';
import 'dart:io';

import 'package:ffi/ffi.dart';

/// How [SqliteLibrary.open] opens a database file.
enum SqliteOpenMode {
  /// Read and write, creating the file if it doesn't exist.
  readWriteCreate,

  /// Read only, through SQLite's normal locking, so writes that another
  /// connection left in the `-wal` file are visible.
  readOnly,

  /// Read only, treating the file as unchangeable: SQLite takes no locks and
  /// never creates `-wal` or `-shm` files. Only correct when no `-wal` file
  /// holds writes that aren't in the main file yet.
  immutable,
}

/// An error reported by SQLite.
class SqliteException implements Exception {
  SqliteException(this.message);

  final String message;

  @override
  String toString() => 'SqliteException: $message';
}

typedef _OpenNative = Int32 Function(
  Pointer<Utf8>,
  Pointer<Pointer<Void>>,
  Int32,
  Pointer<Utf8>,
);
typedef _Open = int Function(
  Pointer<Utf8>,
  Pointer<Pointer<Void>>,
  int,
  Pointer<Utf8>,
);
typedef _ExecNative = Int32 Function(
  Pointer<Void>,
  Pointer<Utf8>,
  Pointer<Void>,
  Pointer<Void>,
  Pointer<Pointer<Utf8>>,
);
typedef _Exec = int Function(
  Pointer<Void>,
  Pointer<Utf8>,
  Pointer<Void>,
  Pointer<Void>,
  Pointer<Pointer<Utf8>>,
);
typedef _CloseNative = Int32 Function(Pointer<Void>);
typedef _Close = int Function(Pointer<Void>);
typedef _ErrorMessage = Pointer<Utf8> Function(Pointer<Void>);
typedef _FreeNative = Void Function(Pointer<Void>);
typedef _Free = void Function(Pointer<Void>);

const _ok = 0;
const _openReadOnly = 0x01;
const _openReadWrite = 0x02;
const _openCreate = 0x04;
const _openUri = 0x40;

/// Minimal binding to the SQLite library that ships with the OS: just enough
/// to open a database, run statements, and close it.
///
/// This uses FFI instead of running the `sqlite3` command-line tool because
/// that tool isn't installed on every machine we back up (our gLinux
/// workstation doesn't have it), while `libsqlite3` is.
class SqliteLibrary {
  SqliteLibrary._(DynamicLibrary library)
    : _open = library.lookupFunction<_OpenNative, _Open>('sqlite3_open_v2'),
      _exec = library.lookupFunction<_ExecNative, _Exec>('sqlite3_exec'),
      _close = library.lookupFunction<_CloseNative, _Close>('sqlite3_close_v2'),
      _errorMessage = library.lookupFunction<_ErrorMessage, _ErrorMessage>(
        'sqlite3_errmsg',
      ),
      _free = library.lookupFunction<_FreeNative, _Free>('sqlite3_free');

  /// Loads `libsqlite3` from the OS.
  factory SqliteLibrary.system() => SqliteLibrary._(
    DynamicLibrary.open(
      Platform.isMacOS ? 'libsqlite3.dylib' : 'libsqlite3.so.0',
    ),
  );

  final _Open _open;
  final _Exec _exec;
  final _Close _close;
  final _ErrorMessage _errorMessage;
  final _Free _free;

  /// Opens the database at [path]. Throws [SqliteException] on failure.
  SqliteDatabase open(String path, SqliteOpenMode mode) {
    final (name, flags) = switch (mode) {
      SqliteOpenMode.readWriteCreate => (path, _openReadWrite | _openCreate),
      SqliteOpenMode.readOnly => (path, _openReadOnly),
      SqliteOpenMode.immutable => (
        '${Uri.file(path)}?immutable=1',
        _openReadOnly | _openUri,
      ),
    };
    return using((arena) {
      final handle = arena<Pointer<Void>>();
      final code = _open(
        name.toNativeUtf8(allocator: arena),
        handle,
        flags,
        nullptr,
      );
      final database = SqliteDatabase._(this, handle.value);
      if (code != _ok) {
        final message = database._lastError();
        database.close();
        throw SqliteException('cannot open $path: $message');
      }
      return database;
    });
  }
}

/// An open SQLite connection from [SqliteLibrary.open].
class SqliteDatabase {
  SqliteDatabase._(this._library, this._handle);

  final SqliteLibrary _library;
  Pointer<Void> _handle;

  /// Runs one or more SQL statements that return no rows.
  void execute(String sql) {
    using((arena) {
      final error = arena<Pointer<Utf8>>();
      final code = _library._exec(
        _handle,
        sql.toNativeUtf8(allocator: arena),
        nullptr,
        nullptr,
        error,
      );
      if (code == _ok) return;
      final message = error.value == nullptr
          ? _lastError()
          : error.value.toDartString();
      if (error.value != nullptr) _library._free(error.value.cast());
      throw SqliteException(message);
    });
  }

  /// Closes the connection. Safe to call more than once.
  void close() {
    if (_handle == nullptr) return;
    _library._close(_handle);
    _handle = nullptr;
  }

  String _lastError() => _handle == nullptr
      ? 'out of memory'
      : _library._errorMessage(_handle).toDartString();
}
