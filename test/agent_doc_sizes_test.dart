import 'package:dotfiles/src/agent_doc_sizes/agent_doc_sizes.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

void main() {
  late MemoryFileSystem fs;
  const root = '/repo';

  const alwaysOn = '---\ntrigger: always_on\n---\n';

  /// Writes [chars] total characters to [path], including the leading YAML
  /// frontmatter prefix on rule files.
  void write(String path, int chars, {String char = 'a', String? head}) {
    final isRule = path.startsWith('.agents/rules/') && path.endsWith('.md');
    final prefix = head ?? (isRule ? alwaysOn : '');
    RangeError.checkNotNegative(chars - prefix.length, 'chars');
    fs.file('$root/$path')
      ..createSync(recursive: true)
      ..writeAsStringSync(prefix + char * (chars - prefix.length));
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
    write('.agents/rules/notes.txt', 1000);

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

  test('skips rules that rules_config.json does not enable', () {
    write('AGENTS.md', 10);
    write('.agents/rules/listed.md', 30);
    write('.agents/rules/unlisted-draft.md', 1000);
    fs
        .file('$root/.agents/rules/rules_config.json')
        .writeAsStringSync('{"rules": ["listed.md"]}');

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 100);

    expect(report.ok, isTrue);
    expect(report.alwaysLoadedChars, 40);
  });

  test('checks the larger machine-scoped set, not both summed', () {
    write('AGENTS.md', 10);
    write('.agents/rules/mac-only.md', 50);
    write('.agents/rules/cloudtop-only.md', 70);
    fs.file('$root/.agents/rules/rules_config.json').writeAsStringSync('''
{"rules": [
  {"name": "mac-only.md", "machines": ["mac"]},
  {"name": "cloudtop-only.md", "machines": ["cloudtop"]}
]}''');

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 100);

    expect(report.ok, isTrue);
    expect(report.machine, 'cloudtop');
    expect(report.alwaysLoadedChars, 80);
    expect(report.alwaysLoadedFiles, [
      'AGENTS.md',
      '.agents/rules/cloudtop-only.md',
    ]);
  });

  test('counts only always_on rules and validates rule frontmatter', () {
    write('AGENTS.md', 10);
    write('.agents/rules/on.md', 50);
    write(
      '.agents/rules/lazy.md',
      500,
      head: '---\ntrigger: model_decision\ndescription: "When needed."\n---\n',
    );
    write('.agents/rules/inert.md', 500, head: '');
    write(
      '.agents/rules/no-desc.md',
      100,
      head: '---\ntrigger: model_decision\n---\n',
    );
    write(
      '.agents/rules/bad-trigger.md',
      100,
      head: '---\ntrigger: sometimes\n---\n',
    );
    write('.agents/rules/no-glob.md', 100, head: '---\ntrigger: glob\n---\n');

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 100);

    expect(report.alwaysLoadedChars, 60);
    expect(report.alwaysLoadedFiles, ['AGENTS.md', '.agents/rules/on.md']);
    expect(report.frontmatterErrors.map((e) => e.split(':').first), [
      '.agents/rules/bad-trigger.md',
      '.agents/rules/inert.md',
      '.agents/rules/no-desc.md',
      '.agents/rules/no-glob.md',
    ]);
    expect(report.ok, isFalse);
  });

  test('accepts valid glob, manual, CRLF, and EOF-fenced frontmatter', () {
    fs.file('$root/.agents/rules/glob-rule.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('---\ntrigger: glob\nglobs: "*.dart"\n---\n# Glob\n');
    fs.file('$root/.agents/rules/manual-rule.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('---\ntrigger: manual\n---\n# Manual\n');
    fs.file('$root/.agents/rules/crlf-eof.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('---\r\ntrigger: always_on\r\n---');
    fs.file('$root/.agents/rules/dashed-desc.md')
      ..createSync(recursive: true)
      ..writeAsStringSync(
        '---\ntrigger: model_decision\ndescription: "a\\n---b"\n---\n# Ok\n',
      );

    final report = measureAgentDocs(fs, root, alwaysLoadedCap: 100);

    expect(report.ok, isTrue, reason: '${report.frontmatterErrors}');
    expect(report.alwaysLoadedFiles, ['.agents/rules/crlf-eof.md']);
  });

  test('rejects non-standalone closing fences and non-map or empty YAML', () {
    fs.file('$root/.agents/rules/extra-fence.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('---\ntrigger: always_on\n----\n# Rule\n');
    fs.file('$root/.agents/rules/empty-yaml.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('---\n\n---\n# Empty\n');
    fs.file('$root/.agents/rules/non-string.md')
      ..createSync(recursive: true)
      ..writeAsStringSync(
        '---\ntrigger: model_decision\ndescription: 123\n---\n# Num\n',
      );

    final report = measureAgentDocs(fs, root);

    expect(report.ok, isFalse);
    expect(report.frontmatterErrors.map((e) => e.split(':').first), [
      '.agents/rules/empty-yaml.md',
      '.agents/rules/extra-fence.md',
      '.agents/rules/non-string.md',
    ]);
  });

  test('uses the injected FileSystem path style consistently', () {
    final winFs = MemoryFileSystem(style: FileSystemStyle.windows);
    const winRoot = r'C:\repo';
    winFs.file(r'C:\repo\AGENTS.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('12345');
    winFs.file(r'C:\repo\.agents\rules\a.md')
      ..createSync(recursive: true)
      ..writeAsStringSync(alwaysOn);
    winFs.file(r'C:\repo\.agents\skills\s\SKILL.md')
      ..createSync(recursive: true)
      ..writeAsStringSync('1234567890');

    final report = measureAgentDocs(
      winFs,
      winRoot,
      alwaysLoadedCap: 100,
      skillCap: 5,
    );

    expect(report.alwaysLoadedFiles, ['AGENTS.md', r'.agents\rules\a.md']);
    expect(report.violations.single.label, r'.agents\skills\s\SKILL.md');
    expect(report.violations.single.chars, 10);
  });
}
