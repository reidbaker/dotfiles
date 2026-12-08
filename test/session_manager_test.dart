import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/live_tabs.dart'
    show parseSessionList;
import 'package:dotfiles/src/iterm_sessions/process_table.dart';
import 'package:dotfiles/src/iterm_sessions/session_manager.dart';
import 'package:file/local.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

import 'fake_iterm.dart';

const manifestPath = '$home/.config/jetski-tabs.json';
const historyPath = '$home/.gemini/jetski/cli/history.jsonl';

const flutterWork = '$home/flutter-work';
const docsSkillsLint = '$home/Documents/skills_lint.dart';
const scratch = '$home/Documents/ai-sandbox/scratch';
const devconfig = '$home/devconfig';
const sandboxSkillsLint = '$home/Documents/ai-sandbox/skills_lint.dart';

const cidFlutter = '1c831640-1953-4756-9423-e08fc45581c7';
const cidDocsLint = '729631cc-cebc-4d9c-85bf-5cee5ac8dcdb';
const cidScratchA = '4095fdd5-5a6a-453d-bb03-ca2453ea15b6';
const cidScratchB = 'd4bc3934-ba35-4c4b-a849-439bbd14cd2b';
const cidScratchPlain = 'aeb759e9-080e-4bd6-8128-31222c223e4e';
const cidDevconfig = '5ba8eae2-ac0e-40aa-b83b-1ad1f4b6440c';
const cidSandboxLint = '56e7f5a9-6116-4cd4-90df-b7646c1f2907';

/// "Now" in tests: 2026-12-07 15:32:32 local-independent epoch time.
final now = DateTime.fromMillisecondsSinceEpoch(1796675552000);

/// iTerm2 tabs on 2026-12-07, in tab order: folder and running conversation.
/// Tab 5 runs plain `jetskic`; tab 7 is a shell in the home folder.
const realTabs = [
  (flutterWork, cidFlutter),
  (docsSkillsLint, cidDocsLint),
  (scratch, cidScratchA),
  (scratch, cidScratchB),
  (scratch, cidScratchPlain),
  (devconfig, cidDevconfig),
  (home, null),
  (sandboxSkillsLint, cidSandboxLint),
];

String ttyAt(int index) => 'ttys${(index + 2).toString().padLeft(3, '0')}';

/// The tabs as iTerm2 restores them after a reboot: plain shells.
List<FakeTab> rebootedTabs() => [
  for (final (i, (folder, _)) in realTabs.indexed)
    FakeTab(tty: ttyAt(i), cwd: folder),
];

/// The tabs while Jetski runs. Tab 1 uses `--conversation <id>`, tab 5 has
/// no flag, and the rest use `--conversation=<id>`.
List<FakeTab> runningTabs() => [
  for (final (i, (folder, cid)) in realTabs.indexed)
    FakeTab(
      tty: ttyAt(i),
      cwd: folder,
      name: cid == null ? '-zsh' : 'Mayor ${i + 1}',
      jetskiArgs: switch ((i, cid)) {
        (_, null) => null,
        (0, final c?) => '--conversation $c',
        (4, _) => '',
        (_, final c?) => '--conversation=$c',
      },
      jetskiElapsed: i == 4 ? '13:01' : '08:37',
    ),
];

List<TabSpec> realManifest() => [
  for (final (i, (folder, cid)) in realTabs.indexed)
    if (cid != null)
      TabSpec(name: 'Mayor ${i + 1}', workspace: folder, conversationId: cid),
];

String historyLine(String cid, String workspace, DateTime at) =>
    '{"display":"continue","timestamp":${at.millisecondsSinceEpoch},'
    '"workspace":"$workspace","conversationId":"$cid"}\n';

late MemoryFileSystem fs;
late List<Duration> sleeps;
late Set<String> foreignLocks;

SessionManager managerFor(
  Future<ProcessResult> Function(String, List<String>) runner, {
  int selfPid = 99999,
  MemoryFileSystem? fileSystem,
  String? homeDir,
}) => SessionManager(
  fs: fileSystem ?? fs,
  manifestPath: manifestPath,
  historyPath: historyPath,
  homeDir: homeDir ?? home,
  runner: runner,
  clock: () => now,
  selfPid: selfPid,
  sleep: (d) async => sleeps.add(d),
  tryLock: (path) => !foreignLocks.contains(path),
);

Future<ProcessResult> noopRunner(String exe, List<String> args) async =>
    ProcessResult(0, 0, '', '');

void main() {
  setUp(() {
    fs = MemoryFileSystem();
    sleeps = [];
    foreignLocks = {};
  });

  _parsingTests();
  _restoreTests();
  _snapshotTests();
  _watchAndCliTests();
  _stateReaderTests();
  _snapshotIoTests();
}

void _parsingTests() {
  group('JetskiHistory', () {
    test('discovers latest conversations grouped by conversationId', () {
      fs.file(historyPath)
        ..createSync(recursive: true)
        ..writeAsStringSync(
          '{"display":"hello flutter","timestamp":1794860000000,'
          '"workspace":"/home/flutter-work","conversationId":"cid-flutter"}\n'
          '{"display":"old session","timestamp":1790000000000,'
          '"workspace":"/home/old","conversationId":"cid-old"}\n'
          '{"display":"later flutter","timestamp":1794870000000,'
          '"workspace":"/home/flutter-work","conversationId":"cid-flutter"}\n'
          '{"display":"yellow tab dart-lang","timestamp":1794865000000,'
          '"workspace":"/home/devconfig","conversationId":"cid-devconfig"}\n',
        );

      final discovered = discoverRecentSessions(
        fs: fs,
        historyPath: historyPath,
        now: DateTime.fromMillisecondsSinceEpoch(1794878000000),
        maxAge: const Duration(hours: 24),
      );

      expect(discovered.map((s) => s.conversationId), [
        'cid-flutter',
        'cid-devconfig',
      ]);
      expect(discovered.first.workspace, '/home/flutter-work');
      expect(discovered.first.firstTimestampMs, 1794860000000);
      expect(discovered.first.lastTimestampMs, 1794870000000);
    });

    test('infers tab color and name from workspace and prompt cues', () {
      final tab = inferSessionConfig(
        conversationId: 'cid-1',
        workspace: '/home/user/devconfig',
        firstPrompt: 'You were my yellow tab',
      );
      expect(tab.colorName, 'yellow');
      expect(tab.rgb, const RgbColor(251, 188, 4));
    });

    test('isJtabs matches only the jtabs binary or jetski_tabs.dart', () {
      PsEntry row(String command) => PsEntry(
        pid: 1,
        ppid: 0,
        tty: '/dev/ttys002',
        stat: 'S+',
        elapsed: const Duration(seconds: 1),
        command: command,
      );
      expect(row('vim /x/jtabs-reboot-restore/README.md').isJtabs, isFalse);
      expect(row('$home/bin/jtabs restore').isJtabs, isTrue);
      expect(row('dart run bin/jetski_tabs.dart restore').isJtabs, isTrue);
    });
  });

  group('SessionManifest', () {
    test('round-trips saved tabs through JSON', () {
      const tabs = [
        TabSpec(
          name: 'Flutter Mayor',
          workspace: '/home/user/flutter-work',
          conversationId: '22f61621',
          rgb: RgbColor(66, 133, 244),
        ),
        TabSpec(
          name: 'devconfig Mayor',
          workspace: '/home/user/devconfig',
          conversationId: '08088458',
          rgb: RgbColor(251, 188, 4),
        ),
      ];

      final manager = managerFor(noopRunner);
      expect(manager.saveManifest(tabs), isTrue);
      expect(manager.saveManifest(tabs), isFalse, reason: 'unchanged');
      final loaded = manager.loadManifest();

      expect(loaded, hasLength(2));
      expect(loaded[0].name, 'Flutter Mayor');
      expect(loaded[0].rgb, const RgbColor(66, 133, 244));
      expect(loaded[1].conversationId, '08088458');
    });
  });

  group('process table', () {
    test('parses ps etime forms', () {
      expect(parseEtime('05:03'), const Duration(minutes: 5, seconds: 3));
      expect(
        parseEtime('01:02:03'),
        const Duration(hours: 1, minutes: 2, seconds: 3),
      );
      expect(
        parseEtime('2-01:02:03'),
        const Duration(days: 2, hours: 1, minutes: 2, seconds: 3),
      );
      expect(parseEtime('garbage'), isNull);
      expect(parseEtime('1-02:03'), isNull, reason: 'days need hours');
      expect(parseEtime('12'), isNull);
      expect(parseEtime('a:b'), isNull);
    });

    test('drops only job-name suffixes from session names', () {
      expect(
        parseSessionList(
          '/dev/ttys002|zsh (jetski)\n'
          '/dev/ttys003|api (staging)\n'
          '/dev/ttys004|Flutter Mayor\n',
        ),
        [
          ('/dev/ttys002', 'zsh'),
          ('/dev/ttys003', 'api (staging)'),
          ('/dev/ttys004', 'Flutter Mayor'),
        ],
      );
    });

    test('rejects a malformed manifest with a FormatException', () {
      fs.file(manifestPath)
        ..createSync(recursive: true)
        ..writeAsStringSync('{"tabs":[{"workspace":"/w"}]}');
      expect(
        () => managerFor(noopRunner).loadManifest(),
        throwsA(isA<FormatException>()),
      );
    });

    test('skips history fields of the wrong type', () {
      fs.file(historyPath)
        ..createSync(recursive: true)
        ..writeAsStringSync(
          '{"conversationId":"c1","timestamp":1,"workspace":{},"display":3}\n',
        );
      final summary = summarizeHistory(fs: fs, historyPath: historyPath);
      expect(summary['c1']?.workspace, '');
    });

    test('reads conversation ids from both flag forms', () {
      expect(
        conversationIdFromCommand('jetski --conversation=$cidFlutter'),
        cidFlutter,
      );
      expect(
        conversationIdFromCommand('jetski --conversation $cidFlutter'),
        cidFlutter,
      );
      expect(
        conversationIdFromCommand("jetski --conversation='$cidFlutter'"),
        cidFlutter,
      );
      expect(conversationIdFromCommand('jetski --dangerously'), isNull);
    });

    test('findOpenConversationIds accepts --conversation=<id> and '
        '--conversation <id> and ignores non-jetski commands', () async {
      final mac = FakeMac(
        runningTabs(),
        extraPsRows: [
          '700 600 ttys011 Ss+ 00:09 zsh -c echo --conversation=$cidDevconfig '
              '--conversation 00000000-dead-beef',
        ],
      );
      final ids = await managerFor(mac.run).findOpenConversationIds();
      expect(ids, {
        cidFlutter,
        cidDocsLint,
        cidScratchA,
        cidScratchB,
        cidDevconfig,
        cidSandboxLint,
      });
    });
  });
}

void _restoreTests() {
  group('restore', () {
    test('resumes a manifest in the 8 tabs iTerm2 restored after a reboot '
        'without opening new tabs', () async {
      final mac = FakeMac(rebootedTabs());
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open, isEmpty);
      expect(plan.alreadyRunning, isEmpty);
      expect(mac.restoreScripts, hasLength(1));
      final script = mac.restoreScripts.single;
      expect(openedTabCount(script), 0);
      final calls = resumeCalls(script);
      expect(calls, hasLength(7));
      final expected = [
        for (final (i, (_, cid)) in realTabs.indexed)
          if (cid != null) (ttyAt(i), cid),
      ];
      for (final (i, (tty, cid)) in expected.indexed) {
        expect(calls[i], startsWith('resumeInTty("/dev/$tty", '));
        expect(calls[i], contains("--conversation='$cid'"));
      }
      expect(script, isNot(contains('/dev/${ttyAt(6)}')), reason: 'home tab');
      expect(sleeps, isEmpty);
    });

    test('opens exactly one new tab for a stale entry with no matching '
        'tab', () async {
      final mac = FakeMac(rebootedTabs());
      final manager = managerFor(mac.run)
        ..saveManifest([
          ...realManifest(),
          const TabSpec(
            name: 'Old Mayor',
            workspace: '$home/old-project',
            conversationId: 'e5b8e23e-5e35-4df0-89fd-7b00e036c02f',
          ),
        ]);

      final plan = await manager.restore();

      expect(plan.reuse, hasLength(7));
      expect(plan.open.map((t) => t.name), ['Old Mayor']);
      final script = mac.restoreScripts.single;
      expect(openedTabCount(script), 1);
      expect(resumeCalls(script), hasLength(7));
      expect(
        script,
        contains("--conversation='e5b8e23e-5e35-4df0-89fd-7b00e036c02f'"),
      );
    });

    test('does nothing when every saved conversation already runs, in '
        'either flag form or as plain jetski', () async {
      final history = fs.file(historyPath)..createSync(recursive: true);
      history.writeAsStringSync(
        historyLine(cidScratchPlain, scratch, now.subtract(_plainAge)),
      );
      final mac = FakeMac(runningTabs());
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.alreadyRunning, hasLength(7));
      expect(mac.restoreScripts, isEmpty);
    });

    test('never types into a tab running another program or another '
        'conversation', () async {
      final tabs = rebootedTabs();
      tabs[0].foregroundCommand = 'vim pubspec.yaml';
      tabs[5].jetskiArgs =
          '--conversation=0badc0de-0000-0000-0000-000000000000';
      final mac = FakeMac(tabs);
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open.map((t) => t.conversationId), [
        cidFlutter,
        cidDevconfig,
      ]);
      final script = mac.restoreScripts.single;
      expect(script, isNot(contains('/dev/${tabs[0].tty}')));
      expect(script, isNot(contains('/dev/${tabs[5].tty}')));
      expect(openedTabCount(script), 2);
      expect(sleeps, hasLength(3), reason: 'waits for busy tabs to settle');
    });

    test('treats a running shell script as busy', () async {
      final tabs = rebootedTabs();
      tabs[0].foregroundCommand = 'bash ./deploy.sh';
      final mac = FakeMac(tabs);
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open.map((t) => t.conversationId), [cidFlutter]);
      expect(mac.restoreScripts.single, isNot(contains('/dev/ttys002')));
    });

    test('treats an editor that shelled out to restore as busy', () async {
      final tabs = rebootedTabs();
      tabs[0]
        ..foregroundCommand = 'vim notes.md'
        ..foregroundPid = 4000;
      final mac = FakeMac(
        tabs,
        extraPsRows: [
          '4001 4000 ttys002 S+ 00:01 /bin/sh -c jtabs restore',
          '4242 4001 ttys002 S+ 00:01 $home/bin/jtabs restore',
        ],
      );
      final manager = managerFor(mac.run, selfPid: 4242)
        ..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open.map((t) => t.conversationId), [cidFlutter]);
      expect(mac.restoreScripts.single, isNot(contains('/dev/ttys002')));
    });

    test('aborts without opening tabs when iTerm2 cannot be queried', () async {
      final mac = FakeMac(rebootedTabs(), itermQueryFails: true);
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      await expectLater(manager.restore(), throwsA(isA<ProcessException>()));
      expect(mac.restoreScripts, isEmpty);
    });

    test('skips a plain jetski already running outside iTerm2', () async {
      final ts = now
          .subtract(const Duration(minutes: 5))
          .millisecondsSinceEpoch;
      fs.file(historyPath)
        ..createSync(recursive: true)
        ..writeAsStringSync(
          '{"display":"work","timestamp":$ts,"workspace":"$flutterWork",'
          '"conversationId":"$cidFlutter"}\n',
        );
      final mac = FakeMac(
        [FakeTab(tty: 'ttys002', name: 'zsh', cwd: flutterWork)],
        extraPsRows: [
          '900 1 ?? S 10:00 /usr/local/bin/jetski --dangerously-skip-permissions',
        ],
        extraCwds: {900: flutterWork},
      );
      final manager = managerFor(mac.run)
        ..saveManifest([
          const TabSpec(
            name: 'Flutter',
            workspace: flutterWork,
            conversationId: cidFlutter,
          ),
        ]);

      final plan = await manager.restore();

      expect(plan.alreadyRunning.map((t) => t.conversationId), [cidFlutter]);
      expect(plan.reuse, isEmpty);
      expect(plan.open, isEmpty);
      expect(mac.restoreScripts, isEmpty);
    });

    test('reuses the tab that runs restore itself', () async {
      final tabs = rebootedTabs();
      tabs[0]
        ..foregroundCommand = '$home/bin/jtabs restore'
        ..foregroundPid = 4242;
      final mac = FakeMac(tabs);
      final manager = managerFor(mac.run, selfPid: 4242)
        ..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open, isEmpty);
      expect(
        resumeCalls(mac.restoreScripts.single).first,
        startsWith('resumeInTty("/dev/${tabs[0].tty}", '),
      );
    });

    test('opens new tabs when iTerm2 has no windows yet', () async {
      final mac = FakeMac([]);
      final manager = managerFor(mac.run)..saveManifest(realManifest());

      final plan = await manager.restore();

      expect(plan.open, hasLength(7));
      final script = mac.restoreScripts.single;
      expect(openedTabCount(script), 7);
      expect(script, contains('create window with default profile'));
      expect(script, contains("--conversation='$cidFlutter'"));
    });
  });
}

void _snapshotTests() {
  group('snapshot', () {
    late File history;

    setUp(() {
      history = fs.file(historyPath)..createSync(recursive: true);
    });

    test('captures the real tabs in order, naming the plain jetski '
        'conversation from history', () async {
      final plainStart = now.subtract(_plainAge);
      history.writeAsStringSync(
        // Older scratch conversation: first prompt predates the process.
        historyLine(
              'e5b8e23e-5e35-4df0-89fd-7b00e036c02f',
              scratch,
              plainStart.subtract(const Duration(days: 1)),
            ) +
            // Claimed by a --conversation process in the same folder.
            historyLine(
              cidScratchA,
              scratch,
              plainStart.add(const Duration(seconds: 30)),
            ) +
            historyLine(
              cidScratchPlain,
              scratch,
              plainStart.add(const Duration(seconds: 90)),
            ),
      );
      final mac = FakeMac(runningTabs());

      final saved = await managerFor(mac.run).snapshot();

      expect(saved.map((t) => (t.workspace, t.conversationId)), [
        for (final (folder, cid) in realTabs)
          if (cid != null) (folder, cid),
      ]);
      expect(managerFor(mac.run).loadManifest(), hasLength(7));
    });

    test('a snapshot restores into the rebooted tabs with 7 writes', () async {
      history.writeAsStringSync(
        historyLine(
          cidScratchPlain,
          scratch,
          now.subtract(const Duration(minutes: 10)),
        ),
      );
      await managerFor(FakeMac(runningTabs()).run).snapshot();

      final rebooted = FakeMac(rebootedTabs());
      final plan = await managerFor(rebooted.run).restore();

      expect(plan.open, isEmpty);
      expect(resumeCalls(rebooted.restoreScripts.single), hasLength(7));
    });

    test('a plain jetski outside iTerm2 competes for conversations in its '
        'folder', () async {
      // The tab's jetski has no prompt yet; the conversation that began
      // after both started may belong to either process.
      history.writeAsStringSync(
        historyLine(
          'f00dcafe-0000-0000-0000-000000000000',
          scratch,
          now.subtract(const Duration(minutes: 1)),
        ),
      );
      final mac = FakeMac(
        [
          FakeTab(
            tty: 'ttys002',
            cwd: scratch,
            name: 'Mayor',
            jetskiArgs: '',
            jetskiElapsed: '10:00',
          ),
        ],
        extraPsRows: [
          '900 1 ?? S 05:00 /usr/local/bin/jetski --dangerously-skip-permissions',
        ],
        extraCwds: {900: scratch},
      );

      final saved = await managerFor(mac.run).snapshot();

      expect(saved, isEmpty);
    });

    test('keeps saved names when iTerm2 shows only the job name', () async {
      history.writeAsStringSync(historyLine(cidDevconfig, devconfig, now));
      final mac = FakeMac([
        FakeTab(
          tty: 'ttys002',
          cwd: flutterWork,
          name: 'jetskic',
          jetskiArgs: '--conversation=$cidFlutter',
        ),
        FakeTab(
          tty: 'ttys003',
          cwd: devconfig,
          name: 'cd',
          jetskiArgs: '--conversation=$cidDevconfig',
        ),
        FakeTab(
          tty: 'ttys004',
          cwd: scratch,
          name: 'Release Mayor',
          jetskiArgs: '--conversation=$cidScratchA',
        ),
      ]);
      final manager = managerFor(mac.run)
        ..saveManifest(const [
          TabSpec(
            name: 'Custom Flutter Mayor',
            workspace: flutterWork,
            conversationId: cidFlutter,
          ),
        ]);

      final saved = await manager.snapshot();

      expect(saved.map((t) => t.name), [
        'Custom Flutter Mayor',
        'devconfig Mayor',
        'Release Mayor',
      ]);
    });

    test(
      'snapshot leaves the manifest alone when no tab runs jetski',
      () async {
        history.writeAsStringSync(
          historyLine(cidFlutter, flutterWork, now.subtract(_plainAge)),
        );
        final manager = managerFor(FakeMac(rebootedTabs()).run)
          ..saveManifest(realManifest());
        final before = fs.file(manifestPath).readAsStringSync();

        final saved = await manager.snapshot();

        expect(saved, isEmpty);
        expect(fs.file(manifestPath).readAsStringSync(), before);
      },
    );

    test('updates manifest from open processes and history', () async {
      history.writeAsStringSync(
        historyLine(cidFlutter, '/home/user/flutter-work', now),
      );
      final mac = FakeMac(
        [],
        itermRunning: false,
        extraPsRows: [
          '500 1 ttys002 S+ 01:00 /usr/local/bin/jetski '
              '--dangerously-skip-permissions --conversation $cidFlutter',
        ],
      );

      final saved = await managerFor(mac.run).snapshot(historyFallback: true);

      expect(saved, hasLength(1));
      expect(saved.single.conversationId, cidFlutter);
      expect(saved.single.name, 'Flutter Mayor');
      expect(saved.single.colorName, 'blue');
    });

    test('preserves custom name and color for existing IDs', () async {
      history.writeAsStringSync(historyLine(cidFlutter, flutterWork, now));
      final mac = FakeMac(
        [],
        itermRunning: false,
        extraPsRows: [
          '500 1 ttys002 S+ 01:00 jetski --conversation=$cidFlutter',
        ],
      );
      final manager = managerFor(mac.run)
        ..saveManifest(const [
          TabSpec(
            name: 'Custom Release Mayor',
            workspace: flutterWork,
            conversationId: cidFlutter,
            colorName: 'red',
            rgb: RgbColor(234, 67, 53),
          ),
        ]);

      final saved = await manager.snapshot(historyFallback: true);

      expect(saved.single.name, 'Custom Release Mayor');
      expect(saved.single.colorName, 'red');
    });
  });

  group('resolvePlainJetskiConversations', () {
    DiscoveredSession conv(String cid, String ws, int firstMs) =>
        DiscoveredSession(
          conversationId: cid,
          workspace: ws,
          firstTimestampMs: firstMs,
          lastTimestampMs: firstMs + 1000,
          firstPrompt: '',
          lastPrompt: '',
        );

    test('matches processes in one folder when each conversation began '
        'before the next process started', () {
      final result = resolvePlainJetskiConversations(
        processes: const [
          PlainJetski(pid: 2, cwd: scratch, startMs: 50000),
          PlainJetski(pid: 1, cwd: scratch, startMs: 10000),
        ],
        conversations: [
          conv('second', scratch, 60000),
          conv('first', scratch, 20000),
        ],
        claimed: const {},
      );
      expect(result, {1: 'first', 2: 'second'});
    });

    test('leaves processes unresolved when either could own a '
        'conversation', () {
      // Both processes were running before either conversation began, so
      // the older process may own the earlier conversation or the later one.
      final result = resolvePlainJetskiConversations(
        processes: const [
          PlainJetski(pid: 1, cwd: scratch, startMs: 10000),
          PlainJetski(pid: 2, cwd: scratch, startMs: 50000),
        ],
        conversations: [conv('c1', scratch, 60000), conv('c2', scratch, 70000)],
        claimed: const {},
      );
      expect(result, isEmpty);
    });

    test('skips claimed, earlier and other-folder conversations', () {
      final result = resolvePlainJetskiConversations(
        processes: const [
          PlainJetski(pid: 1, cwd: '$scratch/', startMs: 50000),
        ],
        conversations: [
          conv('claimed', scratch, 60000),
          conv('earlier', scratch, 10000),
          conv('elsewhere', devconfig, 60000),
        ],
        claimed: const {'claimed'},
      );
      expect(result, isEmpty);
    });
  });
}

void _watchAndCliTests() {
  group('watch', () {
    test('keeps the manifest current and skips unchanged writes', () async {
      fs.file(historyPath).createSync(recursive: true);
      final tabs = runningTabs()
        ..[4].jetskiArgs = '--conversation=$cidScratchPlain';
      final mac = FakeMac(tabs);
      final out = StringBuffer();
      final manager = managerFor(mac.run);

      final code = await manager.watch(
        interval: const Duration(minutes: 5),
        out: out,
        err: StringBuffer(),
        maxIterations: 2,
      );

      expect(code, 0);
      expect(sleeps, [const Duration(minutes: 5), const Duration(minutes: 5)]);
      expect(manager.loadManifest(), hasLength(7));
      expect('Saved 7 tab(s)'.allMatches(out.toString()), hasLength(1));
    });

    test('keeps a saved tab that is not running for '
        '${SessionManager.watchGraceSnapshots - 1} snapshots, then drops it, '
        'and backs up the replaced manifest', () async {
      fs.file(historyPath).createSync(recursive: true);
      // Only the flutter-work tab has resumed; the others are plain shells.
      final tabs = rebootedTabs()
        ..[0].jetskiArgs = '--conversation=$cidFlutter';
      final manager = managerFor(FakeMac(tabs).run)
        ..saveManifest(realManifest());
      final original = fs.file(manifestPath).readAsStringSync();

      Future<List<String>> idsAfter(int snapshots) async {
        await manager.watch(
          interval: const Duration(minutes: 5),
          out: StringBuffer(),
          err: StringBuffer(),
          maxIterations: snapshots,
        );
        return [for (final t in manager.loadManifest()) t.conversationId];
      }

      final kept = await idsAfter(SessionManager.watchGraceSnapshots - 1);
      expect(kept, hasLength(7));
      expect(kept.first, cidFlutter);
      expect(fs.file(manifestPath).readAsStringSync(), original);
      expect(fs.file(manager.backupPath).existsSync(), isFalse);

      expect(await idsAfter(SessionManager.watchGraceSnapshots), [cidFlutter]);
      expect(fs.file(manager.backupPath).readAsStringSync(), original);
    });

    test('exits when another watch loop holds the lock', () async {
      final manager = managerFor(FakeMac([]).run);
      foreignLocks.add(manager.watchLockPath);
      final out = StringBuffer();

      final code = await manager.watch(
        interval: const Duration(minutes: 5),
        out: out,
        err: StringBuffer(),
        maxIterations: 1,
      );

      expect(code, 0);
      expect(out.toString(), contains('already running'));
      expect(sleeps, isEmpty);
    });

    test('the OS lock excludes another process until it exits', () async {
      final dir = Directory.systemTemp.createTempSync('jtabs_lock_');
      addTearDown(() => dir.deleteSync(recursive: true));
      final path = '${dir.path}/watch.pid';
      // Pre-seed a longer file to catch missing setPositionSync(0) NUL padding.
      File(path).writeAsStringSync('999999999999999\n');
      final holder = await Process.start(Platform.resolvedExecutable, [
        'test/support/hold_lock.dart',
        path,
      ]);
      final ready = await holder.stdout
          .transform(const SystemEncoding().decoder)
          .first;
      expect(ready.trim(), 'locked');
      expect(
        int.tryParse(File(path).readAsStringSync().trim()),
        holder.pid,
        reason: 'pid file must have no leading NUL bytes after truncate',
      );

      // Run the check in another process too: locks are per process.
      Future<String> tryFromChild() async {
        final res = await Process.run(Platform.resolvedExecutable, [
          'test/support/hold_lock.dart',
          path,
          '--try',
        ]);
        return (res.stdout as String).trim();
      }

      expect(await tryFromChild(), 'busy');
      holder.kill();
      await holder.exitCode;
      expect(await tryFromChild(), 'locked');
    });

    test(
      'watch uses OS lock on LocalFileSystem and in-memory lock on MemoryFS',
      () async {
        final dir = Directory.systemTemp.createTempSync('jtabs_watch_');
        addTearDown(() => dir.deleteSync(recursive: true));
        final localManager = SessionManager(
          fs: const LocalFileSystem(),
          manifestPath: '${dir.path}/jetski-tabs.json',
          historyPath: '${dir.path}/history.jsonl',
          runner: FakeMac([]).run,
          clock: () => now,
          sleep: (_) async {},
        );
        final code = await localManager.watch(
          interval: const Duration(minutes: 5),
          out: StringBuffer(),
          err: StringBuffer(),
          maxIterations: 0,
        );
        expect(code, 0);
        expect(
          int.tryParse(
            File(localManager.watchLockPath).readAsStringSync().trim(),
          ),
          pid,
        );

        // MemoryFileSystem default tryLock must not touch the host disk.
        final memManager = SessionManager(
          fs: MemoryFileSystem(),
          manifestPath: '/nonexistent_root_jtabs/m.json',
          historyPath: '/nonexistent_root_jtabs/h.jsonl',
          runner: FakeMac([]).run,
          clock: () => now,
          sleep: (_) async {},
        );
        expect(
          await memManager.watch(
            interval: const Duration(minutes: 5),
            out: StringBuffer(),
            err: StringBuffer(),
            maxIterations: 0,
          ),
          0,
        );
      },
    );
  });

  group('AppleScript & OSC 6 generation', () {
    test('formats iTerm2 OSC 6 escape sequence for RGB color', () {
      const yellow = RgbColor(251, 188, 4);
      expect(
        yellow.toOsc6ShellPrintf(),
        r"printf '\033]6;1;bg;red;brightness;251\a"
        r"\033]6;1;bg;green;brightness;188\a"
        r"\033]6;1;bg;blue;brightness;4\a'",
      );
    });
  });

  group('CLI commands', () {
    test('parses live iTerm2 tab order and Bookmark Tab Color XML', () {
      const sampleXml = '''
<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0">
<dict>
  <key>\$objects</key>
  <array>
    <string>\$null</string>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>2</integer></dict>
        <dict><key>CF\$UID</key><integer>3</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>4</integer></dict>
        <dict><key>CF\$UID</key><integer>5</integer></dict>
      </array>
    </dict>
    <string>TTY</string>
    <string>Bookmark</string>
    <string>/dev/ttys002</string>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>6</integer></dict>
        <dict><key>CF\$UID</key><integer>7</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>8</integer></dict>
        <dict><key>CF\$UID</key><integer>9</integer></dict>
      </array>
    </dict>
    <string>Use Tab Color</string>
    <string>Tab Color</string>
    <true/>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>10</integer></dict>
        <dict><key>CF\$UID</key><integer>11</integer></dict>
        <dict><key>CF\$UID</key><integer>12</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>13</integer></dict>
        <dict><key>CF\$UID</key><integer>14</integer></dict>
        <dict><key>CF\$UID</key><integer>15</integer></dict>
      </array>
    </dict>
    <string>Red Component</string>
    <string>Green Component</string>
    <string>Blue Component</string>
    <real>0.9294117647058824</real>
    <real>0.8666666666666667</real>
    <real>0.40784313725490196</real>
  </array>
  <key>\$top</key>
  <dict>
    <key>root</key>
    <dict><key>CF\$UID</key><integer>1</integer></dict>
  </dict>
</dict>
</plist>
''';

      final parsed = parseSavedSessionXml(sampleXml);
      expect(parsed?.tty, '/dev/ttys002');
      expect(parsed?.rgb, const RgbColor(237, 221, 104));
    });

    test('parses real-world Session XML containing empty <string/> tags', () {
      const xmlWithSelfClosing = '''
<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0">
<dict>
  <key>\$objects</key>
  <array>
    <string>\$null</string>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>2</integer></dict>
        <dict><key>CF\$UID</key><integer>3</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>4</integer></dict>
        <dict><key>CF\$UID</key><integer>5</integer></dict>
      </array>
    </dict>
    <string>EmptyField</string>
    <string>TTY</string>
    <string/>
    <string>/dev/ttys005</string>
  </array>
</dict>
</plist>
''';
      final parsed = parseSavedSessionXml(xmlWithSelfClosing);
      expect(parsed?.tty, '/dev/ttys005');
    });

    test('CLI runner handles list subcommand', () async {
      final out = StringBuffer();
      final err = StringBuffer();
      managerFor(noopRunner).saveManifest(const [
        TabSpec(
          name: 'Flutter Mayor',
          workspace: '/home/user/flutter-work',
          conversationId: '22f61621',
          colorName: 'blue',
          rgb: RgbColor(66, 133, 244),
        ),
      ]);

      final code = await runJetskiTabsCli(
        ['list', '--manifest', manifestPath],
        fs: fs,
        runner: noopRunner,
        out: out,
        err: err,
      );

      expect(code, 0);
      expect(out.toString(), contains('Flutter Mayor'));
      expect(out.toString(), contains('blue'));
    });

    test('CLI rejects a bad watch interval', () async {
      final err = StringBuffer();
      final code = await runJetskiTabsCli(
        ['watch', '--interval', '0', '--manifest', manifestPath],
        fs: fs,
        runner: noopRunner,
        out: StringBuffer(),
        err: err,
      );
      expect(code, 64);
      expect(err.toString(), contains('--interval'));
    });
  });
}

/// How long the plain `jetski` in tab 5 has run (`ps` etime `13:01`).
const _plainAge = Duration(minutes: 13, seconds: 1);

const _sampleColorSessionXml = '''
<?xml version="1.0" encoding="UTF-8"?>
<plist version="1.0">
<dict>
  <key>\$objects</key>
  <array>
    <string>\$null</string>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>2</integer></dict>
        <dict><key>CF\$UID</key><integer>3</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>4</integer></dict>
        <dict><key>CF\$UID</key><integer>5</integer></dict>
      </array>
    </dict>
    <string>TTY</string>
    <string>Bookmark</string>
    <string>/dev/ttys002</string>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>6</integer></dict>
        <dict><key>CF\$UID</key><integer>7</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>8</integer></dict>
        <dict><key>CF\$UID</key><integer>9</integer></dict>
      </array>
    </dict>
    <string>Use Tab Color</string>
    <string>Tab Color</string>
    <true/>
    <dict>
      <key>NS.keys</key>
      <array>
        <dict><key>CF\$UID</key><integer>10</integer></dict>
        <dict><key>CF\$UID</key><integer>11</integer></dict>
        <dict><key>CF\$UID</key><integer>12</integer></dict>
      </array>
      <key>NS.objects</key>
      <array>
        <dict><key>CF\$UID</key><integer>13</integer></dict>
        <dict><key>CF\$UID</key><integer>14</integer></dict>
        <dict><key>CF\$UID</key><integer>15</integer></dict>
      </array>
    </dict>
    <string>Red Component</string>
    <string>Green Component</string>
    <string>Blue Component</string>
    <real>0.2</real>
    <real>0.4</real>
    <real>0.6</real>
  </array>
</dict>
</plist>
''';

(MemoryFileSystem, Map<String, int>) _countingMemoryFs() {
  final readCounts = <String, int>{};
  final counted = MemoryFileSystem(
    opHandle: (path, op) {
      if (op == FileSystemOp.read) {
        readCounts.update(path, (n) => n + 1, ifAbsent: () => 1);
      }
    },
  );
  return (counted, readCounts);
}

Future<ProcessResult> _sqliteHexRunner(
  String exe,
  List<String> args,
  Future<ProcessResult> Function(String plistPath) onPlutil,
) {
  if (exe == 'sqlite3') {
    return Future.value(ProcessResult(0, 0, '62706c697374\n', ''));
  }
  expect(exe, 'plutil');
  return onPlutil(args[2]);
}

void _stateReaderTests() {
  group('readItermSavedTabColors', () {
    test(
      'decodes hex bytes into a temp dir, runs plutil, and cleans up',
      () async {
        List<int>? writtenBytes;
        String? tempDirPath;

        final colors = await readItermSavedTabColors(
          sqlitePath: '/db/state.sqlite',
          fs: fs,
          runner: (exe, args) => _sqliteHexRunner(exe, args, (plistPath) async {
            final plistFile = fs.file(plistPath);
            writtenBytes = plistFile.readAsBytesSync();
            tempDirPath = plistFile.parent.path;
            return ProcessResult(0, 0, _sampleColorSessionXml, '');
          }),
        );

        expect(writtenBytes, utf8.encode('bplist'));
        expect(colors, {'/dev/ttys002': const RgbColor(51, 102, 153)});
        expect(fs.directory(tempDirPath!).existsSync(), isFalse);
      },
    );

    test('cleans up temp dir when plutil fails or throws', () async {
      final seenDirs = <String>[];

      final failed = await readItermSavedTabColors(
        sqlitePath: '/db/state.sqlite',
        fs: fs,
        runner: (exe, args) => _sqliteHexRunner(exe, args, (plistPath) async {
          seenDirs.add(fs.file(plistPath).parent.path);
          return ProcessResult(0, 1, '', 'bad plist');
        }),
      );
      expect(failed, isEmpty);
      expect(fs.directory(seenDirs.single).existsSync(), isFalse);

      await expectLater(
        readItermSavedTabColors(
          sqlitePath: '/db/state.sqlite',
          fs: fs,
          runner: (exe, args) => _sqliteHexRunner(exe, args, (plistPath) async {
            seenDirs.add(fs.file(plistPath).parent.path);
            throw StateError('plutil crashed');
          }),
        ),
        throwsStateError,
      );
      expect(fs.directory(seenDirs.last).existsSync(), isFalse);
    });
  });
}

void _snapshotIoTests() {
  group('snapshot I/O and injected homeDir', () {
    test(
      'skips manifest and history reads when no live jetski tab exists',
      () async {
        final (countingFs, readCounts) = _countingMemoryFs();
        countingFs.file(historyPath)
          ..createSync(recursive: true)
          ..writeAsStringSync(historyLine(cidFlutter, flutterWork, now));
        managerFor(
          noopRunner,
          fileSystem: countingFs,
        ).saveManifest(realManifest());
        readCounts.clear();

        final saved = await managerFor(
          FakeMac(rebootedTabs()).run,
          fileSystem: countingFs,
        ).snapshot();

        expect(saved, isEmpty);
        expect(readCounts[historyPath], isNull);
        expect(readCounts[manifestPath], isNull);
      },
    );

    test(
      'snapshot(historyFallback: true) parses history and manifest once',
      () async {
        final (countingFs, readCounts) = _countingMemoryFs();
        final stale = now.subtract(const Duration(days: 5));
        countingFs.file(historyPath)
          ..createSync(recursive: true)
          ..writeAsStringSync(historyLine(cidFlutter, flutterWork, stale));
        managerFor(
          noopRunner,
          fileSystem: countingFs,
        ).saveManifest(realManifest());
        readCounts.clear();

        final emptyFallback = await managerFor(
          FakeMac([], itermRunning: false).run,
          fileSystem: countingFs,
        ).snapshot(historyFallback: true);

        expect(emptyFallback, isEmpty);
        expect(readCounts[historyPath], 1);
        expect(readCounts[manifestPath], 1);

        // With a recent conversation, history is still parsed only once.
        countingFs
            .file(historyPath)
            .writeAsStringSync(historyLine(cidFlutter, flutterWork, now));
        readCounts.clear();

        final recentFallback = await managerFor(
          FakeMac([], itermRunning: false).run,
          fileSystem: countingFs,
        ).snapshot(historyFallback: true);

        expect(recentFallback.map((t) => t.conversationId), [cidFlutter]);
        expect(readCounts[historyPath], 1);
      },
    );

    test(
      'snapshot reads history.jsonl only once even when a plain jetski runs',
      () async {
        final (countingFs, readCounts) = _countingMemoryFs();
        countingFs.file(historyPath)
          ..createSync(recursive: true)
          ..writeAsStringSync(
            historyLine(
              cidScratchPlain,
              scratch,
              now.subtract(const Duration(minutes: 10)),
            ),
          );
        readCounts.clear();

        final saved = await managerFor(
          FakeMac(runningTabs()).run,
          fileSystem: countingFs,
        ).snapshot();

        expect(saved.map((t) => t.conversationId), contains(cidScratchPlain));
        expect(readCounts[historyPath], 1);
      },
    );

    test(
      'uses injected homeDir for default sqlite path and CLI paths',
      () async {
        const customHome = '/custom/home';
        const sqlitePath =
            '$customHome/Library/Application Support/iTerm2/SavedState/'
            'restorable-state.sqlite';
        fs.file(sqlitePath)
          ..createSync(recursive: true)
          ..writeAsStringSync('');

        final mac = FakeMac([
          FakeTab(
            tty: 'ttys002',
            cwd: flutterWork,
            name: 'Flutter Mayor',
            jetskiArgs: '--conversation=$cidFlutter',
          ),
        ]);
        String? queriedSqlite;
        final saved = await managerFor((exe, args) async {
          return switch (exe) {
            'sqlite3' => () {
              queriedSqlite = args.first;
              return ProcessResult(0, 0, '62706c697374\n', '');
            }(),
            'plutil' => ProcessResult(0, 0, _sampleColorSessionXml, ''),
            _ => await mac.run(exe, args),
          };
        }, homeDir: customHome).snapshot();

        expect(queriedSqlite, sqlitePath);
        expect(saved.single.rgb, const RgbColor(51, 102, 153));

        final out = StringBuffer();
        final code = await runJetskiTabsCli(
          const ['list'],
          fs: fs,
          homeDir: customHome,
          runner: noopRunner,
          out: out,
          err: StringBuffer(),
        );
        expect(code, 0);
        expect(
          out.toString(),
          contains('$customHome/.config/jetski-tabs.json'),
        );
      },
    );
  });
}
