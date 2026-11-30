import 'package:file/file.dart';
import 'package:path/path.dart' as p;

/// Default cap, in characters, on the instructions every session loads:
/// the repository `AGENTS.md` plus every `.agents/rules/*.md` file.
const int kDefaultAlwaysLoadedCap = 15000;

/// Default cap, in characters, on a single first-party `SKILL.md`.
const int kDefaultSkillCap = 25000;

/// One file or group of files that is over its size cap.
final class SizeViolation {
  /// Creates a violation for [label] at [chars] characters against [cap].
  const SizeViolation({
    required this.label,
    required this.chars,
    required this.cap,
  });

  /// A repository-relative path, or a description of a group of files.
  final String label;

  /// The measured size in Unicode code points.
  final int chars;

  /// The cap that [chars] exceeds.
  final int cap;

  @override
  String toString() => '$label: $chars chars (cap $cap)';
}

/// The result of measuring agent instruction sizes in a repository.
final class SizeReport {
  /// Creates a report.
  const SizeReport({
    required this.alwaysLoadedChars,
    required this.alwaysLoadedFiles,
    required this.violations,
  });

  /// Total characters across [alwaysLoadedFiles].
  final int alwaysLoadedChars;

  /// Repository-relative paths counted as always loaded.
  final List<String> alwaysLoadedFiles;

  /// Every cap that was exceeded. Empty when the repository is within caps.
  final List<SizeViolation> violations;

  /// Whether every measured file or group is within its cap.
  bool get ok => violations.isEmpty;
}

/// Measures the always-loaded instructions and first-party skills under
/// [root] against [alwaysLoadedCap] and [skillCap].
///
/// Always-loaded instructions are `AGENTS.md` plus `.agents/rules/*.md`.
/// First-party skills are `.agents/skills/*/SKILL.md`; vendored skills under
/// `third_party/` are not checked because this repository does not own them.
/// Sizes are counted in Unicode code points.
SizeReport measureAgentDocs(
  FileSystem fs,
  String root, {
  int alwaysLoadedCap = kDefaultAlwaysLoadedCap,
  int skillCap = kDefaultSkillCap,
}) {
  final alwaysLoaded = _alwaysLoadedFiles(fs, root);
  final total = alwaysLoaded.fold<int>(0, (sum, f) => sum + _chars(f));
  final violations = <SizeViolation>[
    if (total > alwaysLoadedCap)
      SizeViolation(
        label: 'AGENTS.md + .agents/rules/*.md',
        chars: total,
        cap: alwaysLoadedCap,
      ),
    for (final skill in _skillFiles(fs, root))
      if (_chars(skill) > skillCap)
        SizeViolation(
          label: p.relative(skill.path, from: root),
          chars: _chars(skill),
          cap: skillCap,
        ),
  ];
  return SizeReport(
    alwaysLoadedChars: total,
    alwaysLoadedFiles: [
      for (final f in alwaysLoaded) p.relative(f.path, from: root),
    ],
    violations: violations,
  );
}

List<File> _alwaysLoadedFiles(FileSystem fs, String root) {
  final agents = fs.file(p.join(root, 'AGENTS.md'));
  final rulesDir = fs.directory(p.join(root, '.agents', 'rules'));
  final rules = rulesDir.existsSync()
      ? rulesDir
            .listSync()
            .whereType<File>()
            .where((f) => p.extension(f.path) == '.md')
            .toList()
      : <File>[];
  rules.sort((a, b) => a.path.compareTo(b.path));
  return [if (agents.existsSync()) agents, ...rules];
}

List<File> _skillFiles(FileSystem fs, String root) {
  final skillsDir = fs.directory(p.join(root, '.agents', 'skills'));
  if (!skillsDir.existsSync()) return const [];
  final skills =
      [
          for (final dir in skillsDir.listSync().whereType<Directory>())
            fs.file(p.join(dir.path, 'SKILL.md')),
        ].where((f) => f.existsSync()).toList()
        ..sort((a, b) => a.path.compareTo(b.path));
  return skills;
}

int _chars(File file) => file.readAsStringSync().runes.length;
