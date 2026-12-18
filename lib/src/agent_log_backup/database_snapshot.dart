import 'dart:io';

import 'sqlite_library.dart';

/// Copies the SQLite database at [source] to [destination] as one compact
/// file, including writes that are still in the source's `-wal` file.
///
/// Never writes to [source] or adds files next to it. The copy goes to a
/// temporary file first and is renamed into place, so [destination] is never
/// left half written. The copy's modified time is set to the source's last
/// change from before the copy started, so [needsSnapshot] catches any write
/// that lands while the copy runs.
void snapshotDatabase(SqliteLibrary sqlite, File source, File destination) {
  final changedAt = _lastChange(source);
  final wal = File('${source.path}-wal');
  // With an empty or missing -wal file, everything is in the main file. The
  // macOS SQLite can't open such a database read-only without creating a
  // -shm file, so read it as immutable instead.
  final mode = wal.existsSync() && wal.lengthSync() > 0
      ? SqliteOpenMode.readOnly
      : SqliteOpenMode.immutable;
  destination.parent.createSync(recursive: true);
  final temporary = File('${destination.path}.tmp-$pid');
  if (temporary.existsSync()) temporary.deleteSync();
  try {
    final database = sqlite.open(source.path, mode);
    try {
      final target = temporary.path.replaceAll("'", "''");
      database.execute("VACUUM INTO '$target'");
    } finally {
      database.close();
    }
    temporary.setLastModifiedSync(changedAt);
    temporary.renameSync(destination.path);
  } finally {
    if (temporary.existsSync()) temporary.deleteSync();
  }
}

/// Whether [source] changed since [destination] was copied from it by
/// [snapshotDatabase].
bool needsSnapshot(File source, File destination) =>
    !destination.existsSync() ||
    _lastChange(source).isAfter(destination.lastModifiedSync());

/// The latest modified time of a database file and its `-wal` file.
DateTime _lastChange(File database) {
  final changed = database.lastModifiedSync();
  final wal = File('${database.path}-wal');
  if (!wal.existsSync()) return changed;
  final walChanged = wal.lastModifiedSync();
  return walChanged.isAfter(changed) ? walChanged : changed;
}
