import 'package:path/path.dart' as p;
import 'package:skills_lint/skills_lint.dart';
import 'package:test/test.dart';

import 'support/repo_root.dart';

void main() {
  test('skills pass skills_lint with zero config errors', () async {
    final root = findRepoRoot();
    final config = await ConfigParser.loadConfig(
      path: p.join(root, 'skills_lint.yaml'),
    );
    expect(
      config.parsingErrors,
      isEmpty,
      reason: 'Fix the skills_lint.yaml errors listed in this failure.',
    );
    expect(
      config.directoryConfigs,
      isNotEmpty,
      reason: 'skills_lint.yaml must list at least one skills directory.',
    );

    // Use ValidationSession with OutputFormat.json without calling
    // emitFormattedOutput so no raw text is written to dart:io stdout
    // (preserving `dart test --reporter json`).
    final session = ValidationSession(
      config: config,
      ignoreFileOverride: null,
      customRules: const [],
      printWarnings: true,
      fastFail: false,
      quiet: true,
      generateBaseline: false,
      fix: false,
      fixApply: false,
      format: OutputFormat.json,
    );

    for (final target in config.directoryConfigs) {
      await session.processSkillRoot(target.path, declaredBy: target);
    }
    for (final target in config.individualSkillConfigs) {
      await session.processIndividualSkill(target.path, declaredBy: target);
    }
    session.reportNoSkillsValidated([
      for (final target in config.directoryConfigs) target.path,
    ]);

    final failures = [
      for (final result in session.results)
        if (!result.isValid)
          '${result.context?.directory.path ?? 'skill'}: '
              '${result.errors.join('; ')}',
    ];
    expect(
      session.anyFailed,
      isFalse,
      reason: 'skills_lint found errors:\n${failures.join('\n')}',
    );
  });
}
