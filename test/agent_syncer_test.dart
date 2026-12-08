import 'dart:io' show Platform, Process;

import 'package:dotfiles/agent_syncer.dart';
import 'package:dotfiles/machine_selector.dart';
import 'package:dotfiles/sync_action.dart';
import 'package:file/file.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

void main() {
  const dotfilesDir = '/users/testuser/dotfiles';
  const homeDir = '/users/testuser';

  late MemoryFileSystem fs;

  void createSkillFile(String path, String name) {
    fs.directory(path).createSync(recursive: true);
    fs.file('$path/SKILL.md').writeAsStringSync('---\nname: $name\n---\n');
  }

  void createCustomSkill(String name) {
    createSkillFile('$dotfilesDir/.agents/skills/$name', name);
  }

  void createThirdPartySkill(String repo, String name) {
    createSkillFile('$dotfilesDir/third_party/$repo/skills/$name', name);
    fs
        .file('$dotfilesDir/third_party/$repo/LICENSE')
        .writeAsStringSync('MIT License');
  }

  void createAgentPersona(String name) {
    final path = '$dotfilesDir/.agents/agents/$name';
    fs.directory(path).createSync(recursive: true);
    fs.file('$path/agent.json').writeAsStringSync('{"name": "$name"}');
  }

  Link userSkillLink(String name) => fs.link('$homeDir/.agents/skills/$name');

  Link geminiSkillLink(String name) =>
      fs.link('$dotfilesDir/.gemini/skills/$name');

  Link userAgentLink(String name) => fs.link('$homeDir/.agents/agents/$name');

  void expectSymlink(Link link, String expectedTarget) {
    expect(link.existsSync(), isTrue, reason: '${link.path} should exist');
    expect(link.targetSync(), equals(expectedTarget));
  }

  AgentSyncer createSyncer({
    bool dryRun = false,
    void Function(String)? logger,
    FileSystem? fileSystem,
    MachineSelector? machineSelector,
    List<String> externalSkillRoots = const [],
  }) {
    return AgentSyncer(
      fs: fileSystem ?? fs,
      dotfilesDir: dotfilesDir,
      homeDir: homeDir,
      dryRun: dryRun,
      logger: logger,
      machineSelector:
          machineSelector ?? const MachineSelector(activeTags: {'mac'}),
      externalSkillRoots: externalSkillRoots,
    );
  }

  setUp(() {
    fs = MemoryFileSystem(style: FileSystemStyle.posix);
    createCustomSkill('custom-skill');
    createThirdPartySkill('superpowers', 'brainstorming');
    createAgentPersona('reidbaker-agent');
  });

  group('AgentSyncer Unit Tests', () {
    test('creates symlinks for custom and third-party skills', () {
      final syncer = createSyncer();
      final result = syncer.syncAll();

      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
      expectSymlink(
        geminiSkillLink('custom-skill'),
        '../../.agents/skills/custom-skill',
      );
      expectSymlink(
        userSkillLink('brainstorming'),
        '$dotfilesDir/third_party/superpowers/skills/brainstorming',
      );
      expectSymlink(
        geminiSkillLink('brainstorming'),
        '../../third_party/superpowers/skills/brainstorming',
      );
      expectSymlink(
        userAgentLink('reidbaker-agent'),
        '$dotfilesDir/.agents/agents/reidbaker-agent',
      );

      expect(result.totalLinked, equals(5));
    });

    test('is idempotent on successive runs', () {
      final syncer = createSyncer();

      final firstRun = syncer.syncAll();
      expect(firstRun.totalLinked, equals(5));

      final secondRun = syncer.syncAll();
      expect(secondRun.totalLinked, equals(0));
      for (final action in secondRun.allActions) {
        expect(action.type, equals(SyncActionType.ok));
      }
    });

    test('updates outdated symlinks when target changes', () {
      final syncer = createSyncer();
      syncer.syncAll();

      // Redirect link to invalid target
      final link = userSkillLink('custom-skill');
      link.deleteSync();
      link.createSync('/wrong/path');

      final result = syncer.syncAll();
      final updatedAction = result.customSkillActions.firstWhere(
        (a) => a.name == 'custom-skill',
      );

      expect(updatedAction.type, equals(SyncActionType.updated));
      expectSymlink(link, '$dotfilesDir/.agents/skills/custom-skill');
    });

    test('backs up existing directories to .bak before symlinking', () {
      final realDir = fs.directory('$homeDir/.agents/skills/custom-skill');
      realDir.createSync(recursive: true);
      fs.file('${realDir.path}/file.txt').writeAsStringSync('existing');

      final syncer = createSyncer();
      final result = syncer.syncAll();

      final backupAction = result.customSkillActions.firstWhere(
        (a) => a.name == 'custom-skill',
      );
      expect(backupAction.type, equals(SyncActionType.backedUpAndLinked));

      expect(
        fs.directory('$homeDir/.agents/skills/custom-skill.bak').existsSync(),
        isTrue,
      );
      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
    });

    test('skips directories missing SKILL.md', () {
      fs
          .directory('$dotfilesDir/.agents/skills/empty-folder')
          .createSync(recursive: true);

      final syncer = createSyncer();
      final result = syncer.syncAll();

      final skipped = result.customSkillActions.firstWhere(
        (a) => a.name == 'empty-folder',
      );
      expect(skipped.type, equals(SyncActionType.skipped));
      expect(userSkillLink('empty-folder').existsSync(), isFalse);
    });

    test('dry-run previews actions without filesystem modifications', () {
      final syncer = createSyncer(dryRun: true);
      final result = syncer.syncAll();

      expect(result.totalLinked, equals(5));
      expect(fs.directory('$homeDir/.agents').existsSync(), isFalse);
      expect(userSkillLink('custom-skill').existsSync(), isFalse);
    });

    test('handles missing optional source directories gracefully', () {
      final emptyFs = MemoryFileSystem(style: FileSystemStyle.posix);
      emptyFs
          .directory('$dotfilesDir/.agents/skills')
          .createSync(recursive: true);

      final syncer = createSyncer(fileSystem: emptyFs);
      final result = syncer.syncAll();

      expect(result.customSkillActions, isEmpty);
      expect(result.thirdPartySkillActions, isEmpty);
      expect(result.agentActions, isEmpty);
    });

    test('deduplicates skills with precedence to custom skills', () {
      createThirdPartySkill('superpowers', 'custom-skill');

      final syncer = createSyncer();
      final result = syncer.syncAll();

      final customAction = result.customSkillActions.firstWhere(
        (a) => a.name == 'custom-skill',
      );
      final duplicateAction = result.thirdPartySkillActions.firstWhere(
        (a) => a.name == 'custom-skill',
      );

      expect(customAction.type, equals(SyncActionType.linked));
      expect(duplicateAction.type, equals(SyncActionType.skipped));
      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
    });

    test('unlists third-party skills omitted from skills_config.json while retaining source', () {
      createThirdPartySkill('gspencergoog_skills', 'api-review');
      createThirdPartySkill('gspencergoog_skills', 'code-review');

      final syncer = createSyncer();
      syncer.syncAll();

      expect(userSkillLink('code-review').existsSync(), isTrue);
      expect(geminiSkillLink('code-review').existsSync(), isTrue);

      fs
          .file(
            '$dotfilesDir/third_party/gspencergoog_skills/skills_config.json',
          )
          .writeAsStringSync('{"skills": ["api-review"]}');

      syncer.syncAll();

      expect(userSkillLink('api-review').existsSync(), isTrue);
      expect(geminiSkillLink('api-review').existsSync(), isTrue);
      expect(userSkillLink('code-review').existsSync(), isFalse);
      expect(geminiSkillLink('code-review').existsSync(), isFalse);
      expect(
        fs
            .directory(
              '$dotfilesDir/third_party/gspencergoog_skills/skills/code-review',
            )
            .existsSync(),
        isTrue,
      );
    });

    test('filters machine-specific skills and rules while preserving foreign links', () {
      createCustomSkill('mac-only-skill');
      createCustomSkill('cloudtop-only-skill');
      fs
          .file('$dotfilesDir/.agents/skills/skills_config.json')
          .writeAsStringSync('''
{
  "skills": [
    "custom-skill",
    {"name": "mac-only-skill", "machines": ["mac"]},
    {"name": "cloudtop-only-skill", "machines": ["cloudtop"]}
  ]
}
''');

      fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
      fs
          .file('$dotfilesDir/.agents/rules/keep-awake.md')
          .writeAsStringSync('# mac rule\n');
      fs
          .file('$dotfilesDir/.agents/rules/secret-hygiene.md')
          .writeAsStringSync('# all rule\n');
      fs.file('$dotfilesDir/.agents/rules/rules_config.json').writeAsStringSync(
        '''
{
  "rules": [
    {"name": "keep-awake.md", "machines": ["mac"]},
    "secret-hygiene.md"
  ]
}
''',
      );

      // Foreign link managed outside dotfiles must never be removed.
      fs.directory('$homeDir/.agents/skills').createSync(recursive: true);
      fs
          .link('$homeDir/.agents/skills/foreign-skill')
          .createSync('/some/external/path');

      // First sync as mac:
      createSyncer(machineSelector: const MachineSelector(activeTags: {'mac'}))
          .syncAll();

      expect(userSkillLink('mac-only-skill').existsSync(), isTrue);
      expect(userSkillLink('cloudtop-only-skill').existsSync(), isFalse);
      expect(
        fs.link('$homeDir/.gemini/config/rules/keep-awake.md').existsSync(),
        isTrue,
      );
      expect(
        fs.link('$homeDir/.gemini/config/rules/secret-hygiene.md').existsSync(),
        isTrue,
      );
      expect(userSkillLink('foreign-skill').existsSync(), isTrue);

      // Re-sync as cloudtop: mac-only links unlink, cloudtop-only links appear, foreign stays.
      createSyncer(
        machineSelector: const MachineSelector(activeTags: {'cloudtop'}),
      ).syncAll();

      expect(userSkillLink('mac-only-skill').existsSync(), isFalse);
      expect(userSkillLink('cloudtop-only-skill').existsSync(), isTrue);
      expect(
        fs.link('$homeDir/.gemini/config/rules/keep-awake.md').existsSync(),
        isFalse,
      );
      expect(
        fs.link('$homeDir/.gemini/config/rules/secret-hygiene.md').existsSync(),
        isTrue,
      );
      expect(userSkillLink('foreign-skill').existsSync(), isTrue);
    });

    test('links external skill roots with ~ expansion', () {
      createSkillFile(
        '$homeDir/ai-team/skills/persona-review',
        'persona-review',
      );
      fs
          .file('$homeDir/ai-team/skills/skills_config.json')
          .writeAsStringSync('{"skills": ["persona-review"]}');

      final syncer = createSyncer(externalSkillRoots: ['~/ai-team/skills']);
      syncer.syncAll();

      expectSymlink(
        userSkillLink('persona-review'),
        '$homeDir/ai-team/skills/persona-review',
      );
    });

    test('prunes dangling symlinks for deleted rules while keeping foreign '
        'links', () {
      fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
      fs.file('$dotfilesDir/.agents/rules/keep.md').writeAsStringSync('# keep');
      fs.file('$dotfilesDir/.agents/rules/gone.md').writeAsStringSync('# gone');
      fs.directory('$homeDir/foreign').createSync(recursive: true);
      fs.file('$homeDir/foreign/other.md').writeAsStringSync('# foreign');
      fs.directory('$homeDir/.gemini/config/rules').createSync(recursive: true);
      fs
          .link('$homeDir/.gemini/config/rules/other.md')
          .createSync('$homeDir/foreign/other.md');

      createSyncer().syncRules();
      expect(
        fs.link('$homeDir/.gemini/config/rules/gone.md').existsSync(),
        isTrue,
      );

      // Delete the source rule and re-sync: dangling link must be removed,
      // while keep.md and the foreign symlink stay intact.
      fs.file('$dotfilesDir/.agents/rules/gone.md').deleteSync();
      createSyncer().syncRules();

      expect(
        fs.typeSync(
          '$homeDir/.gemini/config/rules/gone.md',
          followLinks: false,
        ),
        FileSystemEntityType.notFound,
      );
      expect(
        fs.link('$homeDir/.gemini/config/rules/keep.md').existsSync(),
        isTrue,
      );
      expect(
        fs.link('$homeDir/.gemini/config/rules/other.md').existsSync(),
        isTrue,
      );
    });

    test(
      'backs up an existing regular rule file to .bak before symlinking',
      () {
        fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
        fs
            .file('$dotfilesDir/.agents/rules/custom-rule.md')
            .writeAsStringSync('# new rule');
        fs
            .directory('$homeDir/.gemini/config/rules')
            .createSync(recursive: true);
        fs
            .file('$homeDir/.gemini/config/rules/custom-rule.md')
            .writeAsStringSync('# local rule');

        final logs = <String>[];
        final actions = createSyncer(logger: logs.add).syncRules();

        expect(actions.single.type, equals(SyncActionType.backedUpAndLinked));
        expect(
          fs
              .file('$homeDir/.gemini/config/rules/custom-rule.md.bak')
              .readAsStringSync(),
          equals('# local rule'),
        );
        expectSymlink(
          fs.link('$homeDir/.gemini/config/rules/custom-rule.md'),
          '$dotfilesDir/.agents/rules/custom-rule.md',
        );
        expect(logs, contains(contains('[BACKUP]')));
      },
    );

    test('dry-run reports rule file backup without modifying disk', () {
      fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
      fs
          .file('$dotfilesDir/.agents/rules/custom-rule.md')
          .writeAsStringSync('# new rule');
      fs.directory('$homeDir/.gemini/config/rules').createSync(recursive: true);
      fs
          .file('$homeDir/.gemini/config/rules/custom-rule.md')
          .writeAsStringSync('# local rule');

      final logs = <String>[];
      final actions = createSyncer(dryRun: true, logger: logs.add).syncRules();

      expect(actions.single.type, equals(SyncActionType.backedUpAndLinked));
      expect(
        fs.typeSync(
          '$homeDir/.gemini/config/rules/custom-rule.md',
          followLinks: false,
        ),
        equals(FileSystemEntityType.file),
      );
      expect(
        fs
            .file('$homeDir/.gemini/config/rules/custom-rule.md')
            .readAsStringSync(),
        equals('# local rule'),
      );
      expect(
        fs
            .file('$homeDir/.gemini/config/rules/custom-rule.md.bak')
            .existsSync(),
        isFalse,
      );
      expect(logs, contains(contains('[BACKUP]')));
    });

    test(
      'backs up an existing conflicting regular file at a skill target to .bak',
      () {
        fs.directory('$homeDir/.agents/skills').createSync(recursive: true);
        fs
            .file('$homeDir/.agents/skills/custom-skill')
            .writeAsStringSync('stray file');

        final result = createSyncer().syncAll();
        final action = result.customSkillActions.firstWhere(
          (a) => a.targetPath == '$homeDir/.agents/skills/custom-skill',
        );

        expect(action.type, equals(SyncActionType.backedUpAndLinked));
        expect(
          fs
              .file('$homeDir/.agents/skills/custom-skill.bak')
              .readAsStringSync(),
          equals('stray file'),
        );
        expectSymlink(
          userSkillLink('custom-skill'),
          '$dotfilesDir/.agents/skills/custom-skill',
        );
      },
    );

    test(
      'backs up an existing conflicting directory at a rule target to .bak',
      () {
        fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
        fs
            .file('$dotfilesDir/.agents/rules/custom-rule.md')
            .writeAsStringSync('# new rule');
        fs
            .directory('$homeDir/.gemini/config/rules/custom-rule.md')
            .createSync(recursive: true);
        fs
            .file('$homeDir/.gemini/config/rules/custom-rule.md/nested.txt')
            .writeAsStringSync('keep me');

        final actions = createSyncer().syncRules();

        expect(actions.single.type, equals(SyncActionType.backedUpAndLinked));
        expect(
          fs
              .file(
                '$homeDir/.gemini/config/rules/custom-rule.md.bak/nested.txt',
              )
              .readAsStringSync(),
          equals('keep me'),
        );
        expectSymlink(
          fs.link('$homeDir/.gemini/config/rules/custom-rule.md'),
          '$dotfilesDir/.agents/rules/custom-rule.md',
        );
      },
    );

    test('picks .bak.1 without overwriting an existing .bak file or throwing on a .bak dir', () {
      fs.directory('$dotfilesDir/.agents/rules').createSync(recursive: true);
      fs.file('$dotfilesDir/.agents/rules/a.md').writeAsStringSync('# new a');
      fs.file('$dotfilesDir/.agents/rules/b.md').writeAsStringSync('# new b');
      final rulesTarget = '$homeDir/.gemini/config/rules';
      fs.directory(rulesTarget).createSync(recursive: true);
      // Existing .bak file collision for a.md:
      fs.file('$rulesTarget/a.md').writeAsStringSync('# local a');
      fs.file('$rulesTarget/a.md.bak').writeAsStringSync('# older backup a');
      // Existing .bak directory collision for b.md:
      fs.file('$rulesTarget/b.md').writeAsStringSync('# local b');
      fs.directory('$rulesTarget/b.md.bak').createSync(recursive: true);

      final dryActions = createSyncer(dryRun: true).syncRules();
      expect(
        dryActions.map((a) => a.message),
        everyElement(endsWith('.bak.1')),
      );
      expect(fs.file('$rulesTarget/a.md.bak.1').existsSync(), isFalse);
      expect(fs.file('$rulesTarget/b.md.bak.1').existsSync(), isFalse);

      final actions = createSyncer().syncRules();
      expect(
        actions.map((a) => a.type),
        everyElement(equals(SyncActionType.backedUpAndLinked)),
      );
      expect(
        fs.file('$rulesTarget/a.md.bak').readAsStringSync(),
        equals('# older backup a'),
      );
      expect(
        fs.file('$rulesTarget/a.md.bak.1').readAsStringSync(),
        equals('# local a'),
      );
      expect(fs.directory('$rulesTarget/b.md.bak').existsSync(), isTrue);
      expect(
        fs.file('$rulesTarget/b.md.bak.1').readAsStringSync(),
        equals('# local b'),
      );
    });
  });

  group('sync_agents CLI', () {
    test('exits 64 on invalid flags and 0 on --help', () async {
      final bad = await Process.run(Platform.resolvedExecutable, [
        'bin/sync_agents.dart',
        '--unknown-flag',
      ]);
      expect(bad.exitCode, equals(64));
      expect(bad.stderr, contains('Error parsing arguments'));

      final help = await Process.run(Platform.resolvedExecutable, [
        'bin/sync_agents.dart',
        '--help',
      ]);
      expect(help.exitCode, equals(0));
      expect(help.stdout, contains('Usage: dart run bin/sync_agents.dart'));
    });
  });

  group('MachineSelector and SyncConfig', () {
    test('detect uses canonical hostProfiles tags', () {
      final mac = MachineSelector.detect(isMacOS: true, isLinux: false);
      final linux = MachineSelector.detect(isMacOS: false, isLinux: true);

      expect(mac.activeTags, equals(MachineSelector.hostProfiles['mac']));
      expect(
        linux.activeTags,
        equals(MachineSelector.hostProfiles['cloudtop']),
      );
    });

    test('SyncConfig.isEnabled respects enabled and disabled sets', () {
      const config = SyncConfig(
        enabledNames: {'allowed', 'both'},
        disabledNames: {'blocked', 'both'},
      );

      expect(config.isEnabled('allowed'), isTrue);
      expect(config.isEnabled('blocked'), isFalse);
      expect(config.isEnabled('both'), isFalse);
      expect(config.isEnabled('unlisted'), isFalse);
    });

    test('SyncConfig.partitionRuleFiles filters markdown rules by machine', () {
      final rulesDir = '$dotfilesDir/.agents/rules';
      fs.directory(rulesDir).createSync(recursive: true);
      fs.file('$rulesDir/b-mac.md').writeAsStringSync('# mac');
      fs.file('$rulesDir/a-all.md').writeAsStringSync('# all');
      fs.file('$rulesDir/c-cloudtop.md').writeAsStringSync('# cloudtop');
      fs.file('$rulesDir/notes.txt').writeAsStringSync('ignored');
      fs.file('$rulesDir/rules_config.json').writeAsStringSync('''
{
  "rules": [
    "a-all.md",
    {"name": "b-mac.md", "machines": ["mac"]},
    {"name": "c-cloudtop.md", "machines": ["cloudtop"]}
  ]
}
''');

      final macRules = SyncConfig.partitionRuleFiles(
        fs: fs,
        rulesDirPath: rulesDir,
        selector: MachineSelector(
          activeTags: MachineSelector.hostProfiles['mac']!,
        ),
      );

      expect(
        macRules.enabled.map((f) => fs.path.basename(f.path)),
        equals(['a-all.md', 'b-mac.md']),
      );
      expect(
        macRules.disabled.map((f) => fs.path.basename(f.path)),
        equals(['c-cloudtop.md']),
      );
    });
  });
}
