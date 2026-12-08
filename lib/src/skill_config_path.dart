/// Locates per-skill `resources/config.yaml` files across working directories
/// and `$HOME`.
library;

import 'package:file/file.dart';

/// Segments of `<root>/.agents/skills/<skillName>/resources/config.yaml`.
List<String> _configSegments(String skillName) => [
  '.agents',
  'skills',
  skillName,
  'resources',
  'config.yaml',
];

/// Relative path `.agents/skills/<skillName>/resources/config.yaml`.
String skillConfigRelativePath(String skillName) =>
    _configSegments(skillName).join('/');

/// Locates `.agents/skills/<skillName>/resources/config.yaml` by walking up
/// from [cwd] (defaulting to `fs.currentDirectory.path`), falling back to
/// `<homeDir>/.agents/skills/<skillName>/resources/config.yaml` when [homeDir]
/// is provided and non-empty.
String? findSkillConfig(
  FileSystem fs,
  String skillName, {
  String? cwd,
  String? homeDir,
}) {
  final segments = _configSegments(skillName);
  final path = fs.path;
  var dir = path.normalize(
    fs.directory(cwd ?? fs.currentDirectory.path).absolute.path,
  );
  while (true) {
    final candidate = path.joinAll([dir, ...segments]);
    if (fs.file(candidate).existsSync()) return candidate;
    final parent = path.dirname(dir);
    if (parent == dir) break;
    dir = parent;
  }
  if (homeDir != null && homeDir.isNotEmpty) {
    final fallback = path.joinAll([homeDir, ...segments]);
    if (fs.file(fallback).existsSync()) return fallback;
  }
  return null;
}
