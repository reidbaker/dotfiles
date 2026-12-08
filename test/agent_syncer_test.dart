import 'dart:io' show Platform, Process, ProcessException, ProcessResult;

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
    GitCloner? gitCloner,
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
      gitCloner: gitCloner,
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

    test(
      'SyncConfig parses external git_url/clone_dir and skips invalid entries',
      () {
        final configFile = fs.file(
          '$dotfilesDir/.agents/skills/skills_config.json',
        );
        configFile.parent.createSync(recursive: true);
        configFile.writeAsStringSync('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "valid-skill",
      "path": "~/repos/demo/skills/valid-skill",
      "git_url": "  https://github.com/example/demo.git  ",
      "clone_dir": "  ~/repos/demo  "
    },
    {
      "name": "no-clone-meta",
      "path": "~/repos/local/skill",
      "git_url": "   ",
      "clone_dir": 123
    },
    {
      "name": "   ",
      "path": "~/repos/empty-name/skill"
    },
    {
      "name": "empty-path",
      "path": ""
    },
    {
      "name": "linux-only",
      "path": "~/repos/linux/skill",
      "machines": ["cloudtop"],
      "git_url": "https://github.com/example/linux.git",
      "clone_dir": "~/repos/linux"
    }
  ]
}
''');

        final config = SyncConfig.tryLoad(
          configFile: configFile,
          listKey: 'skills',
          selector: const MachineSelector(activeTags: {'mac'}),
        )!;

        expect(
          config.externalSources,
          equals({
            'valid-skill': const ExternalSkillSource(
              path: '~/repos/demo/skills/valid-skill',
              gitUrl: 'https://github.com/example/demo.git',
              cloneDir: '~/repos/demo',
            ),
            'no-clone-meta': const ExternalSkillSource(
              path: '~/repos/local/skill',
            ),
          }),
        );
        expect(
          config.disabledExternalSources,
          equals({
            'linux-only': const ExternalSkillSource(
              path: '~/repos/linux/skill',
              gitUrl: 'https://github.com/example/linux.git',
              cloneDir: '~/repos/linux',
            ),
          }),
        );
      },
    );
  });

  group('External skill auto-clone', () {
    void writeCustomSkillsConfig(String jsonContent) {
      fs
          .file('$dotfilesDir/.agents/skills/skills_config.json')
          .writeAsStringSync(jsonContent);
    }

    test('auto-clones missing repo, creates parent dir, and links skill', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "packrat",
      "path": "~/.local/share/external-skills/demo/skills/packrat",
      "git_url": "https://github.com/example/demo.git",
      "clone_dir": "~/.local/share/external-skills/demo"
    }
  ]
}
''');

      final cloneCalls = <(String, String)>[];
      final logs = <String>[];
      final expectedCloneDir = '$homeDir/.local/share/external-skills/demo';

      createSyncer(
        logger: logs.add,
        gitCloner: (url, targetDir) {
          cloneCalls.add((url, targetDir));
          expect(
            fs.directory('$homeDir/.local/share/external-skills').existsSync(),
            isTrue,
          );
          createSkillFile('$targetDir/skills/packrat', 'packrat');
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(
        cloneCalls,
        equals([('https://github.com/example/demo.git', expectedCloneDir)]),
      );
      expectSymlink(
        userSkillLink('packrat'),
        '$expectedCloneDir/skills/packrat',
      );
      expect(
        logs,
        contains(
          '  [CLONE] https://github.com/example/demo.git -> $expectedCloneDir',
        ),
      );
    });

    test('deduplicates shared clone_dir across sibling skills on success', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "skill-a",
      "path": "~/repos/shared/skills/skill-a",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared"
    },
    {
      "name": "skill-b",
      "path": "~/repos/shared/skills/skill-b",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared/"
    }
  ]
}
''');

      final cloneCalls = <(String, String)>[];
      createSyncer(
        gitCloner: (url, targetDir) {
          cloneCalls.add((url, targetDir));
          createSkillFile('$targetDir/skills/skill-a', 'skill-a');
          createSkillFile('$targetDir/skills/skill-b', 'skill-b');
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(cloneCalls, hasLength(1));
      expectSymlink(
        userSkillLink('skill-a'),
        '$homeDir/repos/shared/skills/skill-a',
      );
      expectSymlink(
        userSkillLink('skill-b'),
        '$homeDir/repos/shared/skills/skill-b',
      );
    });

    test('does not retry a failed shared clone_dir for sibling skills', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "skill-a",
      "path": "~/repos/shared/skills/skill-a",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared"
    },
    {
      "name": "skill-b",
      "path": "~/repos/shared/skills/skill-b",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared/"
    }
  ]
}
''');

      var cloneAttempts = 0;
      final logs = <String>[];
      createSyncer(
        logger: logs.add,
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 128, '', 'fatal: could not read repo\n');
        },
      ).syncAll();

      expect(cloneAttempts, equals(1));
      expect(logs, contains(contains('[WARN] Failed to clone')));
      expect(logs, contains(contains('fatal: could not read repo')));
      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
    });

    test('skips cloning when clone_dir already exists and links directly', () {
      createSkillFile('$homeDir/repos/existing/skills/demo', 'demo');
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "demo",
      "path": "~/repos/existing/skills/demo",
      "git_url": "https://github.com/example/existing.git",
      "clone_dir": "~/repos/existing"
    }
  ]
}
''');

      var cloneAttempts = 0;
      createSyncer(
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(cloneAttempts, equals(0));
      expectSymlink(
        userSkillLink('demo'),
        '$homeDir/repos/existing/skills/demo',
      );
    });

    test('does not clone disabled external entries and still unlinks them', () {
      final skillPath = '$homeDir/repos/cloudtop-only/skills/remote-skill';
      fs.directory('$homeDir/.agents/skills').createSync(recursive: true);
      userSkillLink('remote-skill').createSync(skillPath);

      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "remote-skill",
      "path": "~/repos/cloudtop-only/skills/remote-skill",
      "machines": ["cloudtop"],
      "git_url": "https://github.com/example/cloudtop-only.git",
      "clone_dir": "~/repos/cloudtop-only"
    }
  ]
}
''');

      var cloneAttempts = 0;
      createSyncer(
        machineSelector: const MachineSelector(activeTags: {'mac'}),
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(cloneAttempts, equals(0));
      expect(
        fs.typeSync(userSkillLink('remote-skill').path, followLinks: false),
        equals(FileSystemEntityType.notFound),
      );
    });

    test('dry-run logs planned clone without invoking cloner or mkdir', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "packrat",
      "path": "~/.local/share/external-skills/demo/skills/packrat",
      "git_url": "https://github.com/example/demo.git",
      "clone_dir": "~/.local/share/external-skills/demo"
    }
  ]
}
''');

      var cloneAttempts = 0;
      final logs = <String>[];
      createSyncer(
        dryRun: true,
        logger: logs.add,
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(cloneAttempts, equals(0));
      expect(
        fs.directory('$homeDir/.local/share/external-skills').existsSync(),
        isFalse,
      );
      expect(
        logs,
        contains(
          '  [DRY-RUN] Would clone https://github.com/example/demo.git -> '
          '$homeDir/.local/share/external-skills/demo',
        ),
      );
    });

    test('logs warning on ProcessException and continues syncing', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "broken-skill",
      "path": "~/repos/broken/skills/broken-skill",
      "git_url": "https://github.com/example/broken.git",
      "clone_dir": "~/repos/broken"
    }
  ]
}
''');

      final logs = <String>[];
      createSyncer(
        logger: logs.add,
        gitCloner: (url, targetDir) {
          throw const ProcessException('git', ['clone'], 'git not found', 2);
        },
      ).syncAll();

      expect(
        logs,
        contains(
          '  [WARN] Failed to clone https://github.com/example/broken.git -> '
          '$homeDir/repos/broken: git not found',
        ),
      );
      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
      expectSymlink(
        userSkillLink('brainstorming'),
        '$dotfilesDir/third_party/superpowers/skills/brainstorming',
      );
    });

    test(
      'logs warning and skips clone on partial git_url/clone_dir config',
      () {
        createSkillFile('$homeDir/repos/present/skills/only-url', 'only-url');
        writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "only-url",
      "path": "~/repos/present/skills/only-url",
      "git_url": "https://github.com/example/present.git"
    },
    {
      "name": "only-dir",
      "path": "~/repos/missing/skills/only-dir",
      "clone_dir": "~/repos/missing"
    }
  ]
}
''');

        var cloneAttempts = 0;
        final logs = <String>[];
        createSyncer(
          logger: logs.add,
          gitCloner: (url, targetDir) {
            cloneAttempts++;
            return ProcessResult(0, 0, '', '');
          },
        ).syncAll();

        expect(cloneAttempts, equals(0));
        expect(
          logs.where((line) => line.contains('[WARN]')).toList(),
          hasLength(2),
        );
        expectSymlink(
          userSkillLink('only-url'),
          '$homeDir/repos/present/skills/only-url',
        );
      },
    );

    test('deduplicates failed clone_dir across custom and external roots in syncAll', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "skill-a",
      "path": "~/repos/shared/skills/skill-a",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared"
    }
  ]
}
''');
      fs.directory('$homeDir/extra-root').createSync(recursive: true);
      fs.file('$homeDir/extra-root/skills_config.json').writeAsStringSync('''
{
  "external": [
    {
      "name": "skill-b",
      "path": "~/repos/shared/skills/skill-b",
      "git_url": "https://github.com/example/shared.git",
      "clone_dir": "~/repos/shared"
    }
  ]
}
''');

      var cloneAttempts = 0;
      createSyncer(
        externalSkillRoots: ['~/extra-root'],
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 128, '', 'network unavailable');
        },
      ).syncAll();

      expect(cloneAttempts, equals(1));
    });

    test('skips cloning when external skill name is shadowed by seenNames', () {
      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "custom-skill",
      "path": "~/repos/shadow/skills/custom-skill",
      "git_url": "https://github.com/example/shadow.git",
      "clone_dir": "~/repos/shadow"
    }
  ]
}
''');

      var cloneAttempts = 0;
      final result = createSyncer(
        gitCloner: (url, targetDir) {
          cloneAttempts++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(cloneAttempts, equals(0));
      expect(
        result.customSkillActions.any(
          (a) =>
              a.name == 'custom-skill' &&
              a.type == SyncActionType.skipped &&
              a.message == 'Duplicate skill name',
        ),
        isTrue,
      );
      expectSymlink(
        userSkillLink('custom-skill'),
        '$dotfilesDir/.agents/skills/custom-skill',
      );
    });

    test('warns once and skips clone or dry-run when non-directory occupies clone_dir', () {
      fs.directory('$homeDir/repos').createSync(recursive: true);
      fs.file('$homeDir/repos/blocking-file').writeAsStringSync('not a dir');
      fs
          .link('$homeDir/repos/dangling-link')
          .createSync('$homeDir/repos/missing-target');

      writeCustomSkillsConfig('''
{
  "skills": ["custom-skill"],
  "external": [
    {
      "name": "file-skill-a",
      "path": "~/repos/blocking-file/skills/a",
      "git_url": "https://github.com/example/a.git",
      "clone_dir": "~/repos/blocking-file"
    },
    {
      "name": "file-skill-b",
      "path": "~/repos/blocking-file/skills/b",
      "git_url": "https://github.com/example/a.git",
      "clone_dir": "~/repos/blocking-file/"
    },
    {
      "name": "dangling-skill",
      "path": "~/repos/dangling-link/skills/c",
      "git_url": "https://github.com/example/c.git",
      "clone_dir": "~/repos/dangling-link"
    }
  ]
}
''');

      var liveClones = 0;
      final liveLogs = <String>[];
      createSyncer(
        logger: liveLogs.add,
        gitCloner: (url, targetDir) {
          liveClones++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(liveClones, equals(0));
      expect(
        liveLogs
            .where((line) => line.contains('(non-directory exists)'))
            .toList(),
        hasLength(2),
      );
      expect(
        liveLogs,
        contains(
          '  [WARN] file-skill-a -> cannot clone into '
          '$homeDir/repos/blocking-file (non-directory exists)',
        ),
      );
      expect(
        liveLogs,
        contains(
          '  [WARN] dangling-skill -> cannot clone into '
          '$homeDir/repos/dangling-link (non-directory exists)',
        ),
      );

      var dryRunClones = 0;
      final dryLogs = <String>[];
      createSyncer(
        dryRun: true,
        logger: dryLogs.add,
        gitCloner: (url, targetDir) {
          dryRunClones++;
          return ProcessResult(0, 0, '', '');
        },
      ).syncAll();

      expect(dryRunClones, equals(0));
      expect(
        dryLogs.where((line) => line.contains('[DRY-RUN] Would clone')),
        isEmpty,
      );
      expect(
        dryLogs
            .where((line) => line.contains('(non-directory exists)'))
            .toList(),
        hasLength(2),
      );
    });
  });
}
