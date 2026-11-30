import 'package:dotfiles/src/agent_doc_sizes/agent_doc_sizes.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

void main() {
  late MemoryFileSystem fs;
  const root = '/repo';

  void write(String path, int chars, {String char = 'a'}) {
    fs.file('$root/$path')
      ..createSync(recursive: true)
      ..writeAsStringSync(char * chars);
  }

  setUp(() => fs = MemoryFileSystem());

  test('passes when every file is within its cap', () {
    write('AGENTS.md', 100);
    write('.agents/rules/a.md', 50);
    write('.agents/skills/s/SKILL.md', 200);

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 150);

    expect(report.ok, isTrue);
    expect(report.alwaysLoadedChars, 150);
    expect(report.alwaysLoadedFiles, ['AGENTS.md', '.agents/rules/a.md']);
  });

  test('sums AGENTS.md and rule files against the always-loaded cap', () {
    write('AGENTS.md', 100);
    write('.agents/rules/a.md', 30);
    write('.agents/rules/b.md', 30);

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 150);

    expect(report.ok, isFalse);
    expect(report.violations.single.chars, 160);
    expect(report.violations.single.cap, 150);
  });

  test('ignores non-markdown files in the rules folder', () {
    write('AGENTS.md', 10);
    write('.agents/rules/rules_config.json', 1000);

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 100);

    expect(report.ok, isTrue);
    expect(report.alwaysLoadedChars, 10);
  });

  test('flags each first-party SKILL.md over the skill cap', () {
    write('.agents/skills/small/SKILL.md', 10);
    write('.agents/skills/big/SKILL.md', 30);

    final report = measureAgentDocs(fs, root, skillCap: 20);

    expect(report.violations.single.label, '.agents/skills/big/SKILL.md');
    expect(report.violations.single.chars, 30);
  });

  test('does not check vendored third_party skills', () {
    write('third_party/x/skills/huge/SKILL.md', 100);

    expect(measureAgentDocs(fs, root, skillCap: 20).ok, isTrue);
  });

  test('counts code points, not UTF-16 units', () {
    write('AGENTS.md', 10, char: '😀');

    expect(measureAgentDocs(fs, root).alwaysLoadedChars, 10);
  });

  test('handles a repository with no agent docs', () {
    final report = measureAgentDocs(fs, root);

    expect(report.ok, isTrue);
    expect(report.alwaysLoadedFiles, isEmpty);
  });
}
