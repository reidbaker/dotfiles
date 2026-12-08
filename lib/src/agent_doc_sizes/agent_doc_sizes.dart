import 'package:dotfiles/machine_selector.dart';
import 'package:file/file.dart';
import 'package:yaml/yaml.dart';

/// Default cap, in characters, on the instructions every session loads:
/// the repository `AGENTS.md` plus the `.agents/rules/*.md` files that
/// `bin/sync_agents.dart` links on a given machine with `trigger: always_on`.
const int kDefaultAlwaysLoadedCap = 15000;

/// Default cap, in characters, on a single first-party `SKILL.md`.
const int _kDefaultSkillCap = 25000;

const Set<String> _validTriggers = {
  'always_on',
  'model_decision',
  'glob',
  'manual',
};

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
    required this.machine,
    required this.alwaysLoadedChars,
    required this.alwaysLoadedFiles,
    required this.violations,
    this.frontmatterErrors = const [],
  });

  /// The machine whose always-loaded set is largest, such as `mac`.
  final String machine;

  /// Total characters across [alwaysLoadedFiles].
  final int alwaysLoadedChars;

  /// Repository-relative paths counted as always loaded.
  final List<String> alwaysLoadedFiles;

  /// Every cap that was exceeded. Empty when the repository is within caps.
  final List<SizeViolation> violations;

  /// Enabled rule files whose frontmatter will prevent Jetski from loading
  /// them properly (missing/unknown `trigger:`, or `model_decision` without
  /// `description:`).
  final List<String> frontmatterErrors;

  /// Whether every measured file or group is within its cap and every
  /// enabled rule has valid frontmatter.
  bool get ok => violations.isEmpty && frontmatterErrors.isEmpty;
}

/// Measures the always-loaded instructions and first-party skills under
/// [root] against [alwaysLoadedCap] and [skillCap].
///
/// Always-loaded instructions are `AGENTS.md` plus the rule files that
/// `.agents/rules/rules_config.json` enables and that declare
/// `trigger: always_on`; Jetski loads other triggers on demand. Enabled
/// rules with missing or invalid frontmatter are reported in
/// [SizeReport.frontmatterErrors]. The total is measured for each
/// machine in [MachineSelector.hostProfiles], and the largest one is checked
/// against the cap.
/// First-party skills are `.agents/skills/*/SKILL.md`; vendored skills under
/// `third_party/` are not checked because this repository does not own them.
/// Sizes are counted in Unicode code points.
SizeReport measureAgentDocs(
  FileSystem fs,
  String root, {
  int alwaysLoadedCap = kDefaultAlwaysLoadedCap,
  int skillCap = _kDefaultSkillCap,
}) {
  final rulesByMachine = _enabledRulesByMachine(fs, root);
  final metaByPath = _loadRuleFrontmatter(rulesByMachine);
  final (machine, alwaysLoaded, total) = _largestAlwaysLoaded(
    fs,
    root,
    rulesByMachine,
    metaByPath,
  );
  final violations = <SizeViolation>[
    if (total > alwaysLoadedCap)
      SizeViolation(
        label: 'AGENTS.md + always_on rules on $machine',
        chars: total,
        cap: alwaysLoadedCap,
      ),
    ..._skillViolations(fs, root, skillCap),
  ];
  return SizeReport(
    machine: machine,
    alwaysLoadedChars: total,
    alwaysLoadedFiles: [
      for (final f in alwaysLoaded) fs.path.relative(f.path, from: root),
    ],
    violations: violations,
    frontmatterErrors: _frontmatterErrors(fs, root, metaByPath),
  );
}

Map<String, List<File>> _enabledRulesByMachine(FileSystem fs, String root) {
  final rulesDir = fs.path.join(root, '.agents', 'rules');
  return {
    for (final MapEntry(key: machine, value: tags)
        in MachineSelector.hostProfiles.entries)
      machine: SyncConfig.partitionRuleFiles(
        fs: fs,
        rulesDirPath: rulesDir,
        selector: MachineSelector(activeTags: tags),
      ).enabled,
  };
}

Map<String, Map<Object?, Object?>?> _loadRuleFrontmatter(
  Map<String, List<File>> rulesByMachine,
) {
  final metaByPath = <String, Map<Object?, Object?>?>{};
  for (final files in rulesByMachine.values) {
    for (final file in files) {
      metaByPath.putIfAbsent(file.path, () => _frontmatter(file));
    }
  }
  return metaByPath;
}

(String, List<File>, int) _largestAlwaysLoaded(
  FileSystem fs,
  String root,
  Map<String, List<File>> rulesByMachine,
  Map<String, Map<Object?, Object?>?> metaByPath,
) {
  var best = ('', <File>[], -1);
  for (final MapEntry(key: machine, value: enabledRules)
      in rulesByMachine.entries) {
    final files = _alwaysLoadedFiles(fs, root, enabledRules, metaByPath);
    final total = files.fold<int>(0, (sum, f) => sum + _chars(f));
    if (total > best.$3) best = (machine, files, total);
  }
  return best;
}

/// `AGENTS.md` plus the enabled rules that Jetski loads unconditionally.
List<File> _alwaysLoadedFiles(
  FileSystem fs,
  String root,
  List<File> enabledRules,
  Map<String, Map<Object?, Object?>?> metaByPath,
) {
  final agents = fs.file(fs.path.join(root, 'AGENTS.md'));
  return [
    if (agents.existsSync()) agents,
    for (final f in enabledRules)
      if (metaByPath[f.path]?['trigger'] == 'always_on') f,
  ];
}

List<String> _frontmatterErrors(
  FileSystem fs,
  String root,
  Map<String, Map<Object?, Object?>?> metaByPath,
) {
  final errors = <String>[];
  for (final MapEntry(key: path, value: meta) in metaByPath.entries) {
    final error = _validateRuleFrontmatter(meta);
    if (error != null) {
      errors.add('${fs.path.relative(path, from: root)}: $error');
    }
  }
  errors.sort();
  return errors;
}

String? _validateRuleFrontmatter(Map<Object?, Object?>? meta) {
  if (meta == null) return 'missing YAML frontmatter with `trigger:`';
  final trigger = meta['trigger'];
  if (trigger is! String || !_validTriggers.contains(trigger)) {
    return 'invalid or missing `trigger:` ($trigger)';
  }
  if (trigger == 'model_decision' && !_hasNonEmptyString(meta['description'])) {
    return '`trigger: model_decision` requires a non-empty `description:`';
  }
  if (trigger == 'glob' &&
      !_hasNonEmptyString(meta['globs']) &&
      !_hasNonEmptyString(meta['glob'])) {
    return '`trigger: glob` requires a non-empty `globs:`';
  }
  return null;
}

bool _hasNonEmptyString(Object? value) =>
    value is String && value.trim().isNotEmpty;

final RegExp _closingFence = RegExp(r'\n---[ \t]*(?=\n|$)');

/// Parses the leading YAML frontmatter map of [rule], or returns null when
/// absent or malformed.
Map<Object?, Object?>? _frontmatter(File rule) {
  final text = rule.readAsStringSync().replaceAll('\r\n', '\n');
  if (!text.startsWith('---\n')) return null;
  final end = _closingFence.allMatches(text, 4).firstOrNull?.start;
  if (end == null) return null;
  try {
    final parsed = loadYaml(text.substring(4, end));
    return parsed is YamlMap ? parsed : null;
  } on YamlException {
    return null;
  }
}

List<SizeViolation> _skillViolations(FileSystem fs, String root, int skillCap) {
  final violations = <SizeViolation>[];
  for (final skill in _skillFiles(fs, root)) {
    final chars = _chars(skill);
    if (chars > skillCap) {
      violations.add(
        SizeViolation(
          label: fs.path.relative(skill.path, from: root),
          chars: chars,
          cap: skillCap,
        ),
      );
    }
  }
  return violations;
}

List<File> _skillFiles(FileSystem fs, String root) {
  final skillsDir = fs.directory(fs.path.join(root, '.agents', 'skills'));
  if (!skillsDir.existsSync()) return const [];
  final skills =
      [
          for (final dir in skillsDir.listSync().whereType<Directory>())
            fs.file(fs.path.join(dir.path, 'SKILL.md')),
        ].where((f) => f.existsSync()).toList()
        ..sort((a, b) => a.path.compareTo(b.path));
  return skills;
}

int _chars(File file) => file.readAsStringSync().runes.length;
