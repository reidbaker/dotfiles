import 'package:dotfiles/src/skill_config_path.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

void main() {
  group('findSkillConfig', () {
    test('walks up from cwd to find config.yaml', () {
      final fs = MemoryFileSystem();
      const expected =
          '/work/repo/.agents/skills/pr-triage/resources/config.yaml';
      fs.file(expected).createSync(recursive: true);
      fs.directory('/work/repo/a/b').createSync(recursive: true);

      expect(findSkillConfig(fs, 'pr-triage', cwd: '/work/repo/a/b'), expected);
    });

    test('walks up from a relative cwd against fs.currentDirectory', () {
      final fs = MemoryFileSystem();
      const expected =
          '/work/repo/.agents/skills/pr-triage/resources/config.yaml';
      fs.file(expected).createSync(recursive: true);
      fs.directory('/work/repo/a/b').createSync(recursive: true);
      fs.currentDirectory = fs.directory('/work/repo/a');

      expect(findSkillConfig(fs, 'pr-triage', cwd: 'b'), expected);
    });

    test('falls back to homeDir when not found above cwd', () {
      final fs = MemoryFileSystem();
      const expected =
          '/home/me/.agents/skills/adversarial-review/resources/config.yaml';
      fs.file(expected).createSync(recursive: true);
      fs.directory('/tmp/elsewhere').createSync(recursive: true);

      expect(
        findSkillConfig(
          fs,
          'adversarial-review',
          cwd: '/tmp/elsewhere',
          homeDir: '/home/me',
        ),
        expected,
      );
    });

    test('returns null when neither cwd ancestors nor homeDir has config', () {
      final fs = MemoryFileSystem();
      fs.directory('/tmp/empty').createSync(recursive: true);

      expect(
        findSkillConfig(
          fs,
          'pr-triage',
          cwd: '/tmp/empty',
          homeDir: '/home/me',
        ),
        isNull,
      );
    });
  });
}
