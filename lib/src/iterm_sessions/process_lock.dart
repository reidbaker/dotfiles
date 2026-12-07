import 'dart:io';

final _heldLocks = <RandomAccessFile>[];

/// Takes an exclusive OS lock on [path] for the rest of this process's life
/// and writes this process's pid into the file.
///
/// Returns false when another process holds the lock. The OS releases the
/// lock when the process exits, however it exits, so a crashed holder never
/// leaves a stale lock behind. Locks are per process: a second call in the
/// same process succeeds. Because POSIX `fcntl` drops a process's locks on a
/// file whenever that process closes any descriptor for it, callers must not
/// open and close [path] again after acquiring the lock.
bool tryHoldExclusiveLock(String path) {
  final file = File(path)..parent.createSync(recursive: true);
  final handle = file.openSync(mode: FileMode.append);
  try {
    handle.lockSync(FileLock.exclusive);
  } on FileSystemException {
    handle.closeSync();
    return false;
  }
  _heldLocks.add(handle);
  handle
    ..truncateSync(0)
    ..setPositionSync(0)
    ..writeStringSync('$pid\n')
    ..flushSync();
  return true;
}
