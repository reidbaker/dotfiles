import 'package:dotfiles/machine_selector.dart';
import 'package:file/file.dart';
import 'package:path/path.dart' as p;
import 'package:yaml/yaml.dart';

/// Default cap, in characters, on the instructions every session loads:
/// the repository `AGENTS.md` plus the `.agents/rules/*.md` files that
/// `bin/sync_agents.dart` links on a given machine with `trigger: always_on`.
const int kDefaultAlwaysLoadedCap = 15000;

/// Default cap, in characters, on a single first-party `SKILL.md`.
const int kDefaultSkillCap = 25000;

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
/// machine in [kMachines], and the largest one is checked against the cap.
/// First-party skills are `.agents/skills/*/SKILL.md`; vendored skills under
/// `third_party/` are not checked because this repository does not own them.
/// Sizes are counted in Unicode code points.
SizeReport measureAgentDocs(
  FileSystem fs,
  String root, {
  int alwaysLoadedCap = kDefaultAlwaysLoadedCap,
  int skillCap = kDefaultSkillCap,
}) {
  final (machine, alwaysLoaded, total) = _largestAlwaysLoaded(fs, root);
  final violations = <SizeViolation>[
    if (total > alwaysLoadedCap)
      SizeViolation(
        label: 'AGENTS.md + always_on rules on $machine',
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
    machine: machine,
    alwaysLoadedChars: total,
    alwaysLoadedFiles: [
      for (final f in alwaysLoaded) p.relative(f.path, from: root),
    ],
    violations: violations,
    frontmatterErrors: _frontmatterErrors(fs, root),
  );
}

/// Machine tag sets, matching what `MachineSelector.detect` reports on each
/// host that `bin/sync_agents.dart` runs on.
const Map<String, Set<String>> kMachines = {
  'mac': {'mac', 'macos'},
  'cloudtop': {'linux', 'cloudtop'},
};

(String, List<File>, int) _largestAlwaysLoaded(FileSystem fs, String root) {
  var best = ('', <File>[], -1);
  for (final MapEntry(key: machine, value: tags) in kMachines.entries) {
    final selector = MachineSelector(activeTags: tags);
    final files = _alwaysLoadedFiles(fs, root, selector);
    final total = files.fold<int>(0, (sum, f) => sum + _chars(f));
    if (total > best.$3) best = (machine, files, total);
  }
  return best;
}

/// `AGENTS.md` plus the enabled rules that Jetski loads unconditionally.
List<File> _alwaysLoadedFiles(
  FileSystem fs,
  String root,
  MachineSelector selector,
) {
  final agents = fs.file(p.join(root, 'AGENTS.md'));
  return [
    if (agents.existsSync()) agents,
    for (final f in _enabledRules(fs, root, selector))
      if (_frontmatter(f)?['trigger'] == 'always_on') f,
  ];
}

List<String> _frontmatterErrors(FileSystem fs, String root) {
  final seen = <String>{};
  final errors = <String>[];
  for (final tags in kMachines.values) {
    for (final f in _enabledRules(
      fs,
      root,
      MachineSelector(activeTags: tags),
    )) {
      final rel = p.relative(f.path, from: root);
      if (!seen.add(rel)) continue;
      final error = _validateRuleFrontmatter(f);
      if (error != null) errors.add('$rel: $error');
    }
  }
  errors.sort();
  return errors;
}

String? _validateRuleFrontmatter(File rule) {
  final meta = _frontmatter(rule);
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

/// Mirrors `AgentSyncer.syncRules`: every `.md` rule when there is no
/// `rules_config.json`, otherwise only the names it enables for [selector].
List<File> _enabledRules(FileSystem fs, String root, MachineSelector selector) {
  final rulesDir = fs.directory(p.join(root, '.agents', 'rules'));
  if (!rulesDir.existsSync()) return const [];
  final config = SyncConfig.tryLoad(
    configFile: fs.file(p.join(rulesDir.path, 'rules_config.json')),
    listKey: 'rules',
    selector: selector,
  );
  bool enabled(String name) =>
      config == null ||
      (config.enabledNames.contains(name) &&
          !config.disabledNames.contains(name));
  return rulesDir
      .listSync()
      .whereType<File>()
      .where((f) => p.extension(f.path) == '.md')
      .where((f) => enabled(p.basename(f.path)))
      .toList()
    ..sort((a, b) => a.path.compareTo(b.path));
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
