import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/session_manager.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

void main() {
  late MemoryFileSystem fs;
  late List<List<String>> osascriptCalls;

  setUp(() {
    fs = MemoryFileSystem();
    osascriptCalls = [];
  });

  Future<ProcessResult> fakeRunner(String exe, List<String> args) async {
    if (exe == 'osascript') {
      osascriptCalls.add(args);
    }
    return ProcessResult(0, 0, '', '');
  }

  group('JetskiHistory', () {
    test('discovers latest conversations grouped by conversationId', () {
      fs.file('/home/.gemini/jetski/cli/history.jsonl')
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
        historyPath: '/home/.gemini/jetski/cli/history.jsonl',
        now: DateTime.fromMillisecondsSinceEpoch(1794878000000),
        maxAge: const Duration(hours: 24),
      );

      expect(discovered.map((s) => s.conversationId), [
        'cid-flutter',
        'cid-devconfig',
      ]);
      expect(discovered.first.workspace, '/home/flutter-work');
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

      final manager = SessionManager(
        fs: fs,
        manifestPath: '/home/.config/jetski-tabs.json',
        runner: fakeRunner,
      );
      manager.saveManifest(tabs);
      final loaded = manager.loadManifest();

      expect(loaded, hasLength(2));
      expect(loaded[0].name, 'Flutter Mayor');
      expect(loaded[0].rgb, const RgbColor(66, 133, 244));
      expect(loaded[1].conversationId, '08088458');
    });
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

    test(
      'restores unopen tabs via osascript and skips already-open IDs',
      () async {
        const tabs = [
          TabSpec(
            name: 'Flutter Mayor',
            workspace: '/home/user/flutter-work',
            conversationId: 'cid-open',
            rgb: RgbColor(66, 133, 244),
          ),
          TabSpec(
            name: 'Persona Mayor',
            workspace: '/home/user/Documents/ai-sandbox/scratch',
            conversationId: 'cid-closed',
            rgb: RgbColor(161, 66, 244),
          ),
        ];

        final manager = SessionManager(
          fs: fs,
          manifestPath: '/home/.config/jetski-tabs.json',
          runner: fakeRunner,
        );
        manager.saveManifest(tabs);

        final restored = await manager.restore(
          alreadyOpenConversationIds: {'cid-open'},
        );

        expect(restored.map((t) => t.conversationId), ['cid-closed']);
        expect(osascriptCalls, hasLength(1));
        final script = osascriptCalls.single.last;
        expect(script, contains('Persona Mayor'));
        expect(script, contains("--conversation 'cid-closed'"));
        expect(script, contains('brightness;161'));
        expect(script, isNot(contains('cid-open')));
      },
    );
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

    test('snapshot updates manifest from open processes and history', () async {
      fs.file('/home/.gemini/jetski/cli/history.jsonl')
        ..createSync(recursive: true)
        ..writeAsStringSync(
          '{"display":"hello flutter","timestamp":1794870000000,'
          '"workspace":"/home/user/flutter-work",'
          '"conversationId":"cid-live"}\n',
        );

      Future<ProcessResult> psRunner(String exe, List<String> args) async {
        if (exe == 'ps') {
          return ProcessResult(
            0,
            0,
            '/usr/local/bin/jetski --dangerously-skip-permissions '
                '--conversation cid-live\n',
            '',
          );
        }
        return ProcessResult(0, 0, '', '');
      }

      final manager = SessionManager(
        fs: fs,
        manifestPath: '/home/.config/jetski-tabs.json',
        runner: psRunner,
      );
      final saved = await manager.snapshot(
        historyPath: '/home/.gemini/jetski/cli/history.jsonl',
        now: DateTime.fromMillisecondsSinceEpoch(1794878000000),
      );

      expect(saved, hasLength(1));
      expect(saved.single.conversationId, 'cid-live');
      expect(saved.single.name, 'Flutter Mayor');
      expect(saved.single.colorName, 'blue');
    });

    test('snapshot preserves custom name and color for existing IDs', () async {
      fs.file('/home/.gemini/jetski/cli/history.jsonl')
        ..createSync(recursive: true)
        ..writeAsStringSync(
          '{"display":"hello","timestamp":1794870000000,'
          '"workspace":"/home/user/flutter-work",'
          '"conversationId":"cid-live"}\n',
        );

      Future<ProcessResult> psRunner(String exe, List<String> args) async {
        if (exe == 'ps') {
          return ProcessResult(0, 0, 'jetski --conversation cid-live\n', '');
        }
        return ProcessResult(0, 0, '', '');
      }

      final manager =
          SessionManager(
            fs: fs,
            manifestPath: '/home/.config/jetski-tabs.json',
            runner: psRunner,
          )..saveManifest(const [
            TabSpec(
              name: 'Custom Release Mayor',
              workspace: '/home/user/flutter-work',
              conversationId: 'cid-live',
              colorName: 'red',
              rgb: RgbColor(234, 67, 53),
            ),
          ]);

      final saved = await manager.snapshot(
        historyPath: '/home/.gemini/jetski/cli/history.jsonl',
        now: DateTime.fromMillisecondsSinceEpoch(1794878000000),
      );

      expect(saved.single.name, 'Custom Release Mayor');
      expect(saved.single.colorName, 'red');
    });

    test('CLI runner handles list, color, and restore subcommands', () async {
      final out = StringBuffer();
      final err = StringBuffer();
      const tabs = [
        TabSpec(
          name: 'Flutter Mayor',
          workspace: '/home/user/flutter-work',
          conversationId: '22f61621',
          colorName: 'blue',
          rgb: RgbColor(66, 133, 244),
        ),
      ];
      SessionManager(
        fs: fs,
        manifestPath: '/home/.config/jetski-tabs.json',
        runner: fakeRunner,
      ).saveManifest(tabs);

      final code = await runJetskiTabsCli(
        ['list', '--manifest', '/home/.config/jetski-tabs.json'],
        fs: fs,
        runner: fakeRunner,
        out: out,
        err: err,
      );

      expect(code, 0);
      expect(out.toString(), contains('Flutter Mayor'));
      expect(out.toString(), contains('blue'));
    });
  });
}
