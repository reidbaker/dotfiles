import 'dart:io';

import 'package:path/path.dart' as p;

import 'sqlite_library.dart';

/// How many times [snapshotDatabase] tries to copy a database that keeps
/// changing while it reads it without locks.
const _attempts = 3;

/// Copies the SQLite database at [source] to [destination] as one compact
/// file, including writes that are still in the source's `-wal` file.
///
/// Never writes to [source] or its `-wal` file. When the `-wal` file has
/// content, it reads through SQLite's normal locks, which may create the
/// `-shm` file. Otherwise it reads the main file without locks and copies
/// again if the database changed meanwhile, so a copy never mixes two
/// versions. If the database changes during every try, it throws a
/// [FileSystemException] and leaves the old copy in place.
///
/// The copy goes to a temporary file first and is renamed into place, so
/// [destination] is never left half written. The copy's modified time is the
/// source's [lastChange] from before the copy started, so [needsSnapshot]
/// catches any write that lands while the copy runs.
void snapshotDatabase(
  SqliteLibrary sqlite,
  File source,
  File destination, {
  DateTime Function(File database) lastChange = _lastChange,
  Duration retryDelay = const Duration(milliseconds: 200),
}) {
  destination.parent.createSync(recursive: true);
  _deleteTemporaries(destination);
  for (var attempt = 1; attempt <= _attempts; attempt++) {
    if (attempt > 1) sleep(retryDelay);
    if (_tryCopy(sqlite, source, destination, lastChange)) return;
  }
  throw FileSystemException(
    'changed during each of $_attempts copies',
    source.path,
  );
}

/// Whether [source] changed since [destination] was copied from it by
/// [snapshotDatabase].
bool needsSnapshot(File source, File destination) =>
    !destination.existsSync() ||
    _lastChange(source).isAfter(destination.lastModifiedSync());

/// Copies [source] to [destination] once. Returns false when a copy made
/// without locks overlapped a write and has to be redone.
bool _tryCopy(
  SqliteLibrary sqlite,
  File source,
  File destination,
  DateTime Function(File database) lastChange,
) {
  final changedAt = lastChange(source);
  final wal = File('${source.path}-wal');
  // With an empty or missing -wal file, everything is in the main file. The
  // macOS SQLite can't open such a database read-only without creating a
  // -shm file, so read it as immutable (no locks) and check afterwards that
  // nothing wrote to it during the copy.
  final locked = wal.existsSync() && wal.lengthSync() > 0;
  final temporary = File('${destination.path}.tmp-$pid');
  try {
    final database = sqlite.open(
      source.path,
      locked ? SqliteOpenMode.readOnly : SqliteOpenMode.immutable,
    );
    try {
      final target = temporary.path.replaceAll("'", "''");
      database
        ..execute('PRAGMA busy_timeout = 5000')
        ..execute("VACUUM INTO '$target'");
    } finally {
      database.close();
    }
    if (!locked && lastChange(source) != changedAt) return false;
    temporary
      ..setLastModifiedSync(changedAt)
      ..renameSync(destination.path);
    return true;
  } finally {
    for (final leftover in [temporary, File('${temporary.path}-journal')]) {
      if (leftover.existsSync()) leftover.deleteSync();
    }
  }
}

/// Deletes the temporary files and SQLite journals that a run killed in the
/// middle of copying [destination] left behind.
void _deleteTemporaries(File destination) {
  final prefix = '${p.basename(destination.path)}.tmp-';
  for (final entity in destination.parent.listSync()) {
    if (entity is File && p.basename(entity.path).startsWith(prefix)) {
      entity.deleteSync();
    }
  }
}

/// The latest modified time of a database file and its `-wal` file.
DateTime _lastChange(File database) {
  final changed = database.lastModifiedSync();
  final wal = File('${database.path}-wal');
  if (!wal.existsSync()) return changed;
  final walChanged = wal.lastModifiedSync();
  return walChanged.isAfter(changed) ? walChanged : changed;
}
