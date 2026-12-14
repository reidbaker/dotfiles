import 'dart:io';

import 'package:test/test.dart';

import '../.agents/skills/flutter-google-testing/bin/run_google_testing.dart';

void main() {
  _parseArgsTests();
  _configAndScriptInvariantTests();
  _workflowSuccessTests();
  _workflowErrorTests();
  _postClickConfirmationTests();
}

void _parseArgsTests() {
  group('run_google_testing parseArgs', () {
    test('accepts valid flutter and packages positional arguments', () {
      final flutter = parseArgs([
        'flutter',
        '198637',
        '151978678564',
      ], environment: const {});
      expect(flutter.error, isNull);
      expect(flutter.showHelp, isFalse);
      expect(flutter.config!.repo, 'flutter');
      expect(flutter.config!.pr, '198637');
      expect(flutter.config!.checkRunId, '151978678564');
      expect(flutter.config!.expectedUser, defaultExpectedUser);
      expect(flutter.config!.windowUrlMatch, isNull);
      expect(flutter.config!.dryRun, isFalse);

      final packages = parseArgs(['packages', '1', '9'], environment: const {});
      expect(packages.error, isNull);
      expect(packages.config!.repo, 'packages');
    });

    test('parses flags, equals syntax, help, and env fallback', () {
      final cli = parseArgs(
        [
          '--dry-run',
          '--user',
          'octo-cat',
          '--window-url=github.com',
          '--',
          'flutter',
          '42',
          '99',
        ],
        environment: const {windowUrlEnvVar: 'ignored.example'},
      );
      expect(cli.error, isNull);
      expect(cli.config!.dryRun, isTrue);
      expect(cli.config!.expectedUser, 'octo-cat');
      expect(cli.config!.windowUrlMatch, 'github.com');

      final fromEnv = parseArgs(
        ['--user=ReidBaker', 'packages', '7', '88'],
        environment: const {windowUrlEnvVar: '  work.example  '},
      );
      expect(fromEnv.error, isNull);
      expect(fromEnv.config!.expectedUser, 'ReidBaker');
      expect(fromEnv.config!.windowUrlMatch, 'work.example');

      final blankEnv = parseArgs(
        ['flutter', '7', '88'],
        environment: const {windowUrlEnvVar: '   '},
      );
      expect(blankEnv.config!.windowUrlMatch, isNull);

      expect(parseArgs(['--help']).showHelp, isTrue);
      expect(parseArgs(['-h']).showHelp, isTrue);
    });

    test('rejects wrong positional count and invalid repos or IDs', () {
      expect(parseArgs([]).error, contains('expected 3 positional'));
      expect(
        parseArgs(['flutter', '1']).error,
        contains('expected 3 positional'),
      );
      expect(
        parseArgs(['flutter', '1', '2', '3']).error,
        contains('expected 3 positional'),
      );
      expect(parseArgs(['engine', '1', '2']).error, contains('repo must be'));
      expect(
        parseArgs(['flutter/flutter', '1', '2']).error,
        contains('repo must be'),
      );

      for (final bad in ['0', '01', 'abc', '']) {
        expect(
          parseArgs(['flutter', bad, '10']).error,
          contains('pr must be'),
          reason: 'pr="$bad"',
        );
        expect(
          parseArgs(['flutter', '10', bad]).error,
          contains('check_run_id must be'),
          reason: 'check_run_id="$bad"',
        );
      }
      expect(
        parseArgs(['--', 'flutter', '-1', '10']).error,
        contains('pr must be'),
      );
    });

    test('rejects invalid options and GitHub usernames', () {
      expect(
        parseArgs(['--bogus', 'flutter', '1', '2']).error,
        contains('unknown option'),
      );
      expect(parseArgs(['--user']).error, contains('missing value for --user'));
      expect(
        parseArgs(['--user=', 'flutter', '1', '2']).error,
        contains('--user cannot be empty'),
      );
      expect(
        parseArgs(['--window-url']).error,
        contains('missing value for --window-url'),
      );
      expect(
        parseArgs(['--window-url=  ', 'flutter', '1', '2']).error,
        contains('--window-url cannot be empty'),
      );

      for (final badLogin in [
        '-lead',
        'trail-',
        'two--hyphens',
        'has_under',
        'a' * 40,
      ]) {
        expect(
          parseArgs(['--user', badLogin, 'flutter', '1', '2']).error,
          contains('invalid GitHub login'),
          reason: 'login="$badLogin"',
        );
      }
    });
  });
}

void _configAndScriptInvariantTests() {
  group('RunConfig and script safety invariants', () {
    test('builds exact GitHub URLs and form action path', () {
      const config = RunConfig(
        repo: 'packages',
        pr: '456',
        checkRunId: '7890123',
      );
      expect(
        config.checkRunUri.toString(),
        'https://github.com/flutter/packages/pull/456/checks?check_run_id=7890123',
      );
      expect(
        config.checksPrefix,
        'https://github.com/flutter/packages/pull/456/checks',
      );
      expect(config.checkRunQuery, 'check_run_id=7890123');
      expect(
        config.runsPrefix,
        'https://github.com/flutter/packages/runs/7890123',
      );
      expect(
        config.expectedActionPath,
        '/flutter/packages/runs/7890123/request_action',
      );
    });

    test(
      'buildInspectJs omits click in dry-run and includes click in live mode',
      () {
        const dryConfig = RunConfig(
          repo: 'flutter',
          pr: '198637',
          checkRunId: '151978678564',
          expectedUser: 'ReidBaker',
          dryRun: true,
        );
        final dryJs = buildInspectJs(dryConfig);
        expect(dryJs, contains('DRY_RUN_READY:'));
        expect(dryJs, isNot(contains('.click()')));
        expect(dryJs, contains('"reidbaker"'));
        expect(
          dryJs,
          contains('"/flutter/flutter/runs/151978678564/request_action"'),
        );
        expect(
          dryJs,
          contains('input[name="identifier"][value="run_tests_now"]'),
        );

        const liveConfig = RunConfig(
          repo: 'flutter',
          pr: '198637',
          checkRunId: '151978678564',
        );
        final liveJs = buildInspectJs(liveConfig);
        expect(liveJs, contains('window.__fgtClicked = true; button.click();'));
        expect(liveJs, contains('CLICKED:'));

        final confirmJs = buildConfirmJs();
        expect(confirmJs, contains('#js-flash-container'));
        expect(confirmJs, contains(confirmationBannerText));
      },
    );

    test('AppleScripts satisfy Chrome safety guardrails', () {
      const scripts = [
        openTabByGithubLoginScript,
        openTabByUrlMatchScript,
        runJsScript,
        closeTabScript,
      ];
      for (final script in scripts) {
        expect(script, isNot(contains('make new window')));
        expect(script, isNot(contains('window 1')));
        expect(script, isNot(contains('tab 1')));
      }
      expect(
        openTabByGithubLoginScript,
        contains('set active tab index of window id wid to origIdx'),
      );
      expect(
        openTabByUrlMatchScript,
        contains('set active tab index of window id wid to origIdx'),
      );
      expect(runJsScript, contains('exists window id winId'));
      expect(runJsScript, contains('URL guard failed:'));
      expect(closeTabScript, contains('exists window id winId'));
      expect(closeTabScript, contains('if (id of t as string) is tabId'));
    });
  });
}

void _workflowSuccessTests() {
  group('runGoogleTesting success flows', () {
    test('clicks button, polls confirmation, and closes tab', () async {
      final calls = <List<String>>[];
      final responses = [
        _ok('100,200,3'),
        _ok('LOADING'),
        _ok('CLICKED:check-action-button-Run tests now'),
        _ok('NAVIGATING'),
        _ok('CONFIRMED'),
        _ok('CLOSED'),
      ];
      final out = StringBuffer();
      const config = RunConfig(
        repo: 'flutter',
        pr: '198637',
        checkRunId: '151978678564',
      );

      await runGoogleTesting(
        config,
        osaRunner: _fakeRunner(calls, responses),
        pollInterval: Duration.zero,
        pollCount: 4,
        confirmPollCount: 4,
        out: out,
      );

      expect(calls, hasLength(6));
      expect(calls[0][1], openTabByGithubLoginScript);
      expect(calls[0][3], config.checkRunUri.toString());
      expect(calls[0][4], defaultExpectedUser);
      expect(calls[1][1], runJsScript);
      expect(calls[1][8], '0', reason: 'pre-click forbids /runs redirect');
      expect(calls[3][8], '1', reason: 'post-click allows /runs redirect');
      expect(calls[5][1], closeTabScript);
      expect(calls[5].sublist(3), ['100', '200', '3']);
      expect(out.toString(), contains('Confirmation result: CONFIRMED'));
      expect(out.toString(), contains('Cleanup tab: CLOSED'));
    });

    test(
      'dry-run stops after verification without polling confirmation',
      () async {
        final calls = <List<String>>[];
        final responses = [
          _ok('100,200,3'),
          _ok('DRY_RUN_READY:check-action-button-Run tests now'),
          _ok('CLOSED'),
        ];
        final out = StringBuffer();
        const config = RunConfig(
          repo: 'packages',
          pr: '12',
          checkRunId: '345',
          windowUrlMatch: 'github.com',
          dryRun: true,
        );

        await runGoogleTesting(
          config,
          osaRunner: _fakeRunner(calls, responses),
          pollInterval: Duration.zero,
          out: out,
        );

        expect(calls, hasLength(3));
        expect(calls[0][1], openTabByUrlMatchScript);
        expect(calls[0][4], 'github.com');
        expect(calls[1][9], isNot(contains('.click()')));
        expect(calls[2][1], closeTabScript);
        expect(out.toString(), contains('DRY_RUN_READY:'));
      },
    );
  });
}

void _workflowErrorTests() {
  group('runGoogleTesting error handling and cleanup', () {
    const config = RunConfig(
      repo: 'flutter',
      pr: '198637',
      checkRunId: '151978678564',
    );

    test(
      'maps NO_WORK_WINDOW to exitNoWindow without closing any tab',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _err(1, 'execution error: NO_WORK_WINDOW'),
            ]),
            pollInterval: Duration.zero,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitNoWindow, 'No Google Chrome window')),
        );
        expect(calls, hasLength(1));
      },
    );

    test(
      'stops immediately on WRONG_USER and closes tab with exitWrongUser',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _ok('100,200,3'),
              _ok('WRONG_USER:otheruser'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            pollCount: 5,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitWrongUser, 'signed in as "otheruser"')),
        );
        expect(calls, hasLength(3), reason: 'must not retry after WRONG_USER');
        expect(calls.last[1], closeTabScript);
      },
    );

    test('reports signed-out tab cleanly with exitWrongUser', () async {
      final calls = <List<String>>[];
      await expectLater(
        runGoogleTesting(
          config,
          osaRunner: _fakeRunner(calls, [
            _ok('100,200,3'),
            _ok('WRONG_USER:'),
            _ok('CLOSED'),
          ]),
          pollInterval: Duration.zero,
          out: StringBuffer(),
        ),
        throwsA(_hasExit(exitWrongUser, 'signed out')),
      );
    });

    test(
      'maps NOT_WAITING and DISABLED to exitNotReady and closes tab',
      () async {
        final notWaitingCalls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(notWaitingCalls, [
              _ok('100,200,3'),
              _ok('NOT_WAITING'),
              _ok('NOT_WAITING'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            pollCount: 2,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitNotReady, 'last state: NOT_WAITING')),
        );
        expect(notWaitingCalls.last[1], closeTabScript);

        final disabledCalls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(disabledCalls, [
              _ok('100,200,3'),
              _ok('DISABLED'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            pollCount: 5,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitNotReady, 'disabled')),
        );
        expect(
          disabledCalls,
          hasLength(3),
          reason: 'must not retry after DISABLED',
        );
      },
    );

    test(
      'maps unconfirmed post-click timeout to exitUnconfirmed and closes tab',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _ok('100,200,3'),
              _ok('CLICKED:check-action-button-Run tests now'),
              _ok('NAVIGATING'),
              _ok('BANNER_NOT_FOUND'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            pollCount: 2,
            confirmPollCount: 2,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitUnconfirmed, 'Check gh api before retrying')),
        );
        expect(calls.last[1], closeTabScript);
      },
    );

    test(
      'closes tab even when osascript fails mid-run and adds hints',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _ok('100,200,3'),
              _err(1, 'Executing JavaScript through AppleScript is turned off'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            out: StringBuffer(),
          ),
          throwsA(
            _hasExit(exitChromeError, 'Allow JavaScript from Apple Events'),
          ),
        );
        expect(calls.last[1], closeTabScript);

        final authCalls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(authCalls, [
              _err(1, 'Not authorized to send Apple events (-1743)'),
            ]),
            pollInterval: Duration.zero,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitChromeError, 'Privacy & Security > Automation')),
        );
      },
    );

    test('stops immediately on URL_MISMATCH and closes tab', () async {
      final calls = <List<String>>[];
      await expectLater(
        runGoogleTesting(
          config,
          osaRunner: _fakeRunner(calls, [
            _ok('100,200,3'),
            _ok(
              'URL_MISMATCH:https://github.com/flutter/flutter/pull/1/checks',
            ),
            _ok('CLOSED'),
          ]),
          pollInterval: Duration.zero,
          pollCount: 5,
          out: StringBuffer(),
        ),
        throwsA(_hasExit(exitChromeError, 'URL_MISMATCH:')),
      );
      expect(calls, hasLength(3), reason: 'must not retry after URL_MISMATCH');
      expect(calls.last[1], closeTabScript);
    });

    test('logs cleanup failure without masking primary exception', () async {
      final calls = <List<String>>[];
      final out = StringBuffer();
      await expectLater(
        runGoogleTesting(
          config,
          osaRunner: _fakeRunner(calls, [
            _ok('100,200,3'),
            _ok('DISABLED'),
            _err(1, 'Chrome window gone during cleanup'),
          ]),
          pollInterval: Duration.zero,
          out: out,
        ),
        throwsA(_hasExit(exitNotReady, 'disabled')),
      );
      expect(calls.last[1], closeTabScript);
      expect(out.toString(), contains('Cleanup tab: FAILED ('));
    });

    test('maps malformed open output to exitChromeError', () async {
      await expectLater(
        runGoogleTesting(
          config,
          osaRunner: _fakeRunner(<List<String>>[], [_ok('bad-output')]),
          pollInterval: Duration.zero,
          out: StringBuffer(),
        ),
        throwsA(_hasExit(exitChromeError, 'Unexpected osascript output')),
      );
    });
  });
}

void _postClickConfirmationTests() {
  group('runGoogleTesting post-click confirmation resilience', () {
    const config = RunConfig(
      repo: 'flutter',
      pr: '198637',
      checkRunId: '151978678564',
    );

    test(
      'retries transient osascript error during redirect and confirms',
      () async {
        final calls = <List<String>>[];
        final out = StringBuffer();
        await runGoogleTesting(
          config,
          osaRunner: _fakeRunner(calls, [
            _ok('100,200,3'),
            _ok('CLICKED:check-action-button-Run tests now'),
            _err(1, 'URL guard failed: transient redirect'),
            _ok('CONFIRMED'),
            _ok('CLOSED'),
          ]),
          pollInterval: Duration.zero,
          confirmPollCount: 3,
          out: out,
        );
        expect(calls, hasLength(5));
        expect(out.toString(), contains('Confirmation result: CONFIRMED'));
        expect(out.toString(), contains('Cleanup tab: CLOSED'));
      },
    );

    test(
      'maps exhausted post-click osascript errors to exitUnconfirmed',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _ok('100,200,3'),
              _ok('CLICKED:check-action-button-Run tests now'),
              _err(1, 'transient redirect 1'),
              _err(1, 'transient redirect 2'),
              _ok('CLOSED'),
            ]),
            pollInterval: Duration.zero,
            confirmPollCount: 2,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitUnconfirmed, 'last state: CHROME_ERROR:')),
        );
        expect(calls, hasLength(5));
        expect(calls.last[1], closeTabScript);
      },
    );

    test(
      'maps post-click TAB_GONE to exitUnconfirmed and stops polling',
      () async {
        final calls = <List<String>>[];
        await expectLater(
          runGoogleTesting(
            config,
            osaRunner: _fakeRunner(calls, [
              _ok('100,200,3'),
              _ok('CLICKED:btn'),
              _ok('TAB_GONE'),
              _ok('NOT_FOUND'),
            ]),
            pollInterval: Duration.zero,
            confirmPollCount: 5,
            out: StringBuffer(),
          ),
          throwsA(_hasExit(exitUnconfirmed, 'tab closed before confirmation')),
        );
        expect(calls, hasLength(4), reason: 'must stop polling on TAB_GONE');
        expect(calls.last[1], closeTabScript);
      },
    );
  });
}

OsaRunner _fakeRunner(
  List<List<String>> recordedCalls,
  List<ProcessResult> responses,
) {
  var index = 0;
  return (List<String> args) async {
    recordedCalls.add(List<String>.of(args));
    if (index >= responses.length) {
      fail('Unexpected osascript call #${index + 1}: ${args.take(4).toList()}');
    }
    return responses[index++];
  };
}

ProcessResult _ok(String stdout) => ProcessResult(0, 0, '$stdout\n', '');

ProcessResult _err(int code, String stderr) =>
    ProcessResult(0, code, '', '$stderr\n');

Matcher _hasExit(int code, String messageSubstring) =>
    isA<RunGoogleTestingException>()
        .having((e) => e.exitCode, 'exitCode', code)
        .having((e) => e.message, 'message', contains(messageSubstring));
