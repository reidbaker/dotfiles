import 'dart:io';

import 'package:path/path.dart' as p;

/// Walks up from [Directory.current] to locate the repository root containing
/// `pubspec.yaml`.
String findRepoRoot() {
  var dir = Directory.current.absolute;
  while (!File(p.join(dir.path, 'pubspec.yaml')).existsSync()) {
    final parent = dir.parent;
    if (parent.path == dir.path) {
      throw StateError(
        'Could not locate pubspec.yaml from ${Directory.current}',
      );
    }
    dir = parent;
  }
  return dir.path;
}
