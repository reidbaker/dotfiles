import 'dart:io';

import 'package:path/path.dart' as p;
import 'package:test/test.dart';
import 'package:yaml/yaml.dart';

final _directivePattern = RegExp(
  r'''^\s*(?:import|export)\s+['"]([^'"]+)['"]''',
  multiLine: true,
);
final _processRunnerTypedef = RegExp(
  r'^\s*typedef\s+ProcessRunner\b',
  multiLine: true,
);
final _commandRunnerTypedef = RegExp(
  r'^\s*typedef\s+CommandRunner\b',
  multiLine: true,
);

/// Rare Python scripts explicitly permitted under AGENTS.md Hard Rule #1
/// (hard tool constraints where Dart cannot execute, e.g. `run_workflow`).
const Set<String> _allowedPythonFiles = {};

const _requiredGateCommands = [
  'dart run skills_lint',
  'dart run bin/check_agent_doc_sizes.dart',
  'dart analyze --fatal-infos',
  'dart run cognitive_complexity --fail-threshold 15',
  'dart test',
];

String _findRepoRoot() {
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

List<String> _listDartFiles(String root, String subdir) {
  final dir = Directory(p.join(root, subdir));
  if (!dir.existsSync()) return const [];
  return [
    for (final entity in dir.listSync(recursive: true))
      if (entity is File && entity.path.endsWith('.dart'))
        p.posix.normalize(
          p.relative(entity.path, from: root).replaceAll(r'\', '/'),
        ),
  ]..sort();
}

List<String> _resolveLocalTargets(String root, String relFile) {
  final source = File(p.join(root, relFile)).readAsStringSync();
  final fileDir = p.posix.dirname(relFile);
  return [
    for (final match in _directivePattern.allMatches(source))
      ?_resolveUri(match.group(1)!, fileDir),
  ];
}

String? _resolveUri(String uri, String fileDir) {
  if (uri.startsWith('package:dotfiles/')) {
    return p.posix.normalize(
      'lib/${uri.substring('package:dotfiles/'.length)}',
    );
  }
  if (uri.startsWith('dart:') || uri.startsWith('package:')) {
    return null;
  }
  return p.posix.normalize(p.posix.join(fileDir, uri));
}

List<String>? _findCycle(Map<String, List<String>> graph) {
  final visited = <String>{};
  for (final node in graph.keys) {
    if (visited.contains(node)) continue;
    final cycle = _dfsCycle(node, graph, <String>[], <String>{}, visited);
    if (cycle != null) return cycle;
  }
  return null;
}

List<String>? _dfsCycle(
  String node,
  Map<String, List<String>> graph,
  List<String> path,
  Set<String> onStack,
  Set<String> visited,
) {
  path.add(node);
  onStack.add(node);
  for (final next in graph[node] ?? const <String>[]) {
    if (onStack.contains(next)) {
      return [...path.sublist(path.indexOf(next)), next];
    }
    if (visited.contains(next)) continue;
    final cycle = _dfsCycle(next, graph, path, onStack, visited);
    if (cycle != null) return cycle;
  }
  path.removeLast();
  onStack.remove(node);
  visited.add(node);
  return null;
}

List<String> _findPrTriageBoundaryViolations(String root) {
  final files = [
    ..._listDartFiles(root, 'lib'),
    ..._listDartFiles(root, 'bin'),
  ];
  return [
    for (final file in files)
      if (file != 'bin/pr_triage.dart' &&
          !file.startsWith('lib/src/pr_triage/'))
        for (final target in _resolveLocalTargets(root, file))
          if (target.startsWith('lib/src/pr_triage/')) '$file -> $target',
  ];
}

List<String> _findLeafImportViolations(String root) {
  final leaves = _listDartFiles(
    root,
    'lib/src',
  ).where((f) => p.posix.dirname(f) == 'lib/src');
  return [
    for (final leaf in leaves)
      for (final target in _resolveLocalTargets(root, leaf))
        if (target.startsWith('lib/src/') &&
            target.substring('lib/src/'.length).contains('/'))
          '$leaf -> $target',
  ];
}

List<String> _filesMatching(String root, String subdir, RegExp pattern) => [
  for (final file in _listDartFiles(root, subdir))
    if (pattern.hasMatch(File(p.join(root, file)).readAsStringSync())) file,
];

List<String> _findPythonFiles(String root) {
  final found = <String>[];
  _collectPythonFiles(Directory(root), root, found);
  found.sort();
  return found;
}

void _collectPythonFiles(Directory dir, String root, List<String> found) {
  for (final entity in dir.listSync(followLinks: false)) {
    final name = p.basename(entity.path);
    if (entity is Directory) {
      if (!const {'.git', '.dart_tool', 'third_party'}.contains(name)) {
        _collectPythonFiles(entity, root, found);
      }
    } else if (entity is File && name.endsWith('.py')) {
      final rel = p.posix.normalize(
        p.relative(entity.path, from: root).replaceAll(r'\', '/'),
      );
      if (!_allowedPythonFiles.contains(rel)) found.add(rel);
    }
  }
}

List<String> _activeLines(String text) => [
  for (final line in text.split('\n'))
    if (!line.trimLeft().startsWith('#')) line,
];

bool _coversAgentDartFile(
  List<String> lines,
  String commandToken,
  String relDart,
) => lines.any(
  (line) => line.contains(commandToken) && _lineCoversAgentPath(line, relDart),
);

bool _lineCoversAgentPath(String line, String relDart) {
  for (final raw in line.split(RegExp(r'\s+'))) {
    final token = raw.replaceAll(RegExp(r'''^['"`]|['"`]$'''), '');
    if (!token.startsWith('.agents')) continue;
    final normalized = p.posix.normalize(token);
    if (normalized == relDart || p.posix.isWithin(normalized, relDart)) {
      return true;
    }
  }
  return false;
}

void _expectGateParity(String label, String text, List<String> agentDartFiles) {
  final lines = _activeLines(text);
  final activeText = lines.join('\n');
  for (final command in _requiredGateCommands) {
    expect(activeText, contains(command), reason: '$label missing $command');
  }
  for (final dartFile in agentDartFiles) {
    expect(
      _coversAgentDartFile(lines, 'dart analyze', dartFile),
      isTrue,
      reason: '$label dart analyze must cover $dartFile',
    );
    expect(
      _coversAgentDartFile(lines, 'cognitive_complexity', dartFile),
      isTrue,
      reason: '$label cognitive_complexity must cover $dartFile',
    );
  }
}

Set<String> _configuredSkillsLintDirs(String root) {
  final config = loadYaml(
    File(p.join(root, 'skills_lint.yaml')).readAsStringSync(),
  ) as YamlMap;
  final dirs = (config['skills_lint'] as YamlMap)['directories'] as YamlList;
  return {for (final entry in dirs) (entry as YamlMap)['path'] as String};
}

List<String> _actualThirdPartySkillDirs(String root) {
  final thirdParty = Directory(p.join(root, 'third_party'));
  return [
    for (final repo in thirdParty.listSync().whereType<Directory>())
      if (Directory(p.join(repo.path, 'skills')).existsSync())
        p.posix.join('third_party', p.basename(repo.path), 'skills'),
  ]..sort();
}

void main() {
  final root = _findRepoRoot();
  _boundaryTests(root);
  _toolingParityTests(root);
}

void _boundaryTests(String root) {
  group('Dart module boundaries', () {
    test('lib/ has no circular relative or package:dotfiles imports', () {
      final graph = {
        for (final file in _listDartFiles(root, 'lib'))
          file: _resolveLocalTargets(root, file),
      };
      expect(_findCycle(graph), isNull);
    });

    test('non-pr_triage code under lib/ and bin/ never imports pr_triage', () {
      expect(_findPrTriageBoundaryViolations(root), isEmpty);
    });

    test('top-level lib/src/*.dart leaves do not import subsystem folders', () {
      final leaves = _listDartFiles(
        root,
        'lib/src',
      ).where((f) => p.posix.dirname(f) == 'lib/src');
      expect(leaves, isNotEmpty);
      expect(_findLeafImportViolations(root), isEmpty);
    });

    test('iterm_state_reader.dart does not import live_tabs.dart', () {
      final targets = _resolveLocalTargets(
        root,
        'lib/src/iterm_sessions/iterm_state_reader.dart',
      );
      expect(targets, isNot(contains('lib/src/iterm_sessions/live_tabs.dart')));
    });

    test('lib/ declares exactly one ProcessRunner and zero CommandRunner', () {
      expect(_filesMatching(root, 'lib', _processRunnerTypedef), [
        'lib/src/process_runner.dart',
      ]);
      expect(_filesMatching(root, 'lib', _commandRunnerTypedef), isEmpty);
    });
  });
}

void _toolingParityTests(String root) {
  group('Repository tooling & verification parity', () {
    test('no Python files exist outside third_party/', () {
      expect(_findPythonFiles(root), isEmpty);
    });

    test('pre-commit and CI workflow invoke required gates', () {
      final hookFile = File(p.join(root, '.githooks', 'pre-commit'));
      final ciFile = File(
        p.join(root, '.github', 'workflows', 'skills_lint.yaml'),
      );
      expect(hookFile.existsSync(), isTrue);
      expect(ciFile.existsSync(), isTrue);
      if (!Platform.isWindows) {
        expect(hookFile.statSync().mode & 0x49, isNonZero);
      }
      final agentDartFiles = _listDartFiles(root, '.agents');
      expect(agentDartFiles, isNotEmpty);
      _expectGateParity(
        'pre-commit',
        hookFile.readAsStringSync(),
        agentDartFiles,
      );
      _expectGateParity('CI', ciFile.readAsStringSync(), agentDartFiles);
      expect(
        _lineCoversAgentPath(
          'dart analyze --fatal-infos .agents/skills',
          '.agents/skills/foo/bar.dart',
        ),
        isTrue,
      );
      expect(
        _lineCoversAgentPath(
          'dart analyze --fatal-infos .agents/skills',
          '.agents/rules/bar.dart',
        ),
        isFalse,
      );
      expect(
        _lineCoversAgentPath(
          'dart analyze --fatal-infos .agents/skills',
          '.agents/skills_extra/bar.dart',
        ),
        isFalse,
      );
    });

    test('skills_lint.yaml covers every third_party/*/skills directory', () {
      final configured = _configuredSkillsLintDirs(root);
      final actual = _actualThirdPartySkillDirs(root);
      expect(actual, isNotEmpty);
      expect(configured, containsAll(actual));
    });
  });
}
