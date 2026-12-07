import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/gh_as/gh_as_policy.dart';
import 'package:test/test.dart';

import 'fake_gh.dart';

const sha = '0123456789abcdef0123456789abcdef01234567';

void main() {
  _planReadTests();
  _planWriteTests();
  _wrapperTests();
  _liveTests();
}

void _planReadTests() {
  group('planRead', () {
    const endpoint = 'orgs/flutter/members/bkonyi';
    final allowed = <List<String>>[
      [],
      ['--silent'],
      ['--cache', '1h'],
      ['--paginate', '--slurp'],
      ['-i'],
      ['--include'],
      ['-X', 'GET'],
      ['-XGET'],
      ['--method', 'get'],
      ['--method=GET'],
    ];
    for (final flags in allowed) {
      test('allows a GET with ${flags.isEmpty ? 'no flags' : flags}', () {
        expect(planRead(['reidbaker', 'api', endpoint, ...flags]), [
          'api',
          endpoint,
          ...flags,
        ]);
      });
    }

    final rejected = <String, List<String>>{
      'no arguments': [],
      'a missing login': ['api', endpoint],
      'a malformed login': ['-reid', 'api', endpoint],
      'a command other than api': ['reidbaker', 'pr', 'view', '1'],
      'no endpoint': ['reidbaker', 'api'],
      'two endpoints': ['reidbaker', 'api', endpoint, 'user'],
      '-X POST': ['reidbaker', 'api', '-X', 'POST', endpoint],
      '-XPOST': ['reidbaker', 'api', '-XPOST', endpoint],
      '--method DELETE': ['reidbaker', 'api', '--method', 'DELETE', endpoint],
      '--method=PATCH': ['reidbaker', 'api', '--method=PATCH', endpoint],
      '-X without a value': ['reidbaker', 'api', endpoint, '-X'],
      '-f': ['reidbaker', 'api', endpoint, '-f', 'a=b'],
      '-fa=b': ['reidbaker', 'api', endpoint, '-fa=b'],
      '-F': ['reidbaker', 'api', endpoint, '-F', 'a=b'],
      '--field': ['reidbaker', 'api', endpoint, '--field', 'a=b'],
      '--field=': ['reidbaker', 'api', endpoint, '--field=a=b'],
      '--raw-field': ['reidbaker', 'api', endpoint, '--raw-field', 'a=b'],
      '--input': ['reidbaker', 'api', endpoint, '--input', 'body.json'],
      '--input=': ['reidbaker', 'api', endpoint, '--input=-'],
      'a combined short flag': ['reidbaker', 'api', '-iX', 'POST', endpoint],
      '--hostname': ['reidbaker', 'api', endpoint, '--hostname', 'x.com'],
      '-H': ['reidbaker', 'api', endpoint, '-H', 'X-Method: POST'],
      '--verbose': ['reidbaker', 'api', endpoint, '--verbose'],
      'a switch given a value': ['reidbaker', 'api', endpoint, '--silent=1'],
      '--': ['reidbaker', 'api', '--', endpoint],
      'graphql': ['reidbaker', 'api', 'graphql'],
      '/graphql': ['reidbaker', 'api', '/graphql'],
      // gh's jq reads the environment, which holds GH_TOKEN.
      '--jq': ['reidbaker', 'api', endpoint, '--jq', 'env.GH_TOKEN'],
      '--jq=': ['reidbaker', 'api', endpoint, r'--jq=$ENV.GH_TOKEN'],
      '-q': ['reidbaker', 'api', endpoint, '-q', 'env.GH_TOKEN'],
      '--template': ['reidbaker', 'api', endpoint, '--template', '{{.}}'],
      '-t': ['reidbaker', 'api', endpoint, '-t', '{{.}}'],
      'an empty argument': ['reidbaker', 'api', endpoint, '--cache', ''],
      'a tab in an argument': ['reidbaker', 'api', 'user\t--input'],
      'a newline in an argument': ['reidbaker', 'api', 'user\n-XPOST'],
      'an absolute URL': ['reidbaker', 'api', 'https://example.com/x'],
    };
    rejected.forEach((name, args) {
      test('rejects $name', () {
        expect(
          () => planRead(args),
          throwsA(
            isA<GhAsException>().having(
              (e) => e.exitCode,
              'exitCode',
              kRejectedExitCode,
            ),
          ),
        );
      });
    });
  });
}

void _planWriteTests() {
  group('planWrite', () {
    Future<List<List<String>>> plan(
      List<String> args, [
      Object runs = const [],
    ]) => planWrite(args, (exe, a) async {
      return ProcessResult(0, 0, jsonEncode(runs), '');
    });

    const post = ['api', '--method', 'POST', '--silent'];

    test('add-cicd-label adds exactly the CICD label', () async {
      expect(await plan(['reidbaker', 'add-cicd-label', 'o/r', '7']), [
        [...post, 'repos/o/r/issues/7/labels', '-f', 'labels[]=CICD'],
      ]);
    });

    test('add-autosubmit-label adds exactly the autosubmit label', () async {
      expect(await plan(['reidbaker', 'add-autosubmit-label', 'o/r', '7']), [
        [...post, 'repos/o/r/issues/7/labels', '-f', 'labels[]=autosubmit'],
      ]);
    });

    for (final (action, label) in [
      ('add-cp-stable-label', 'cp: stable'),
      ('add-cp-beta-label', 'cp: beta'),
      ('add-cp-review-label', 'cp: review'),
    ]) {
      test('$action adds exactly the $label label', () async {
        expect(await plan(['reidbaker', action, 'o/r', '7']), [
          [...post, 'repos/o/r/issues/7/labels', '-f', 'labels[]=$label'],
        ]);
      });
    }

    test('comment-gcbrun comments exactly /gcbrun', () async {
      expect(await plan(['reidbaker', 'comment-gcbrun', 'o/r', '7']), [
        [...post, 'repos/o/r/issues/7/comments', '-f', 'body=/gcbrun'],
      ]);
    });

    test('add-self-reviewer adds only the login itself as reviewer', () async {
      expect(await plan(['reidbaker', 'add-self-reviewer', 'o/r', '7']), [
        ['pr', 'edit', '7', '-R', 'o/r', '--add-reviewer', 'reidbaker'],
      ]);
      expect(await plan(['other-user', 'add-self-reviewer', 'o/r', '42']), [
        ['pr', 'edit', '42', '-R', 'o/r', '--add-reviewer', 'other-user'],
      ]);
    });

    test('approve-fork-runs approves only fork runs awaiting approval '
        'for the SHA', () async {
      Map<String, Object?> run(
        int id, {
        String head = sha,
        String status = 'action_required',
        String from = 'fork/r',
      }) => {
        'id': id,
        'head_sha': head,
        'status': status,
        'head_repository': {'full_name': from},
      };
      final listed = <List<String>>[];
      final commands = await planWrite(
        ['reidbaker', 'approve-fork-runs', 'o/r', sha],
        (exe, args) async {
          listed.add(args);
          return ProcessResult(
            0,
            0,
            jsonEncode([
              {
                'workflow_runs': [
                  run(1),
                  run(2, from: 'O/R'),
                  run(3, head: 'f' * 40),
                  run(4, status: 'completed'),
                ],
              },
              {
                'workflow_runs': [run(5)],
              },
            ]),
            '',
          );
        },
      );
      expect(commands, [
        [...post, 'repos/o/r/actions/runs/1/approve'],
        [...post, 'repos/o/r/actions/runs/5/approve'],
      ]);
      expect(listed.single.last, contains('head_sha=$sha'));
    });

    test('approve-fork-runs fails when the runs cannot be listed', () async {
      await expectLater(
        planWrite([
          'reidbaker',
          'approve-fork-runs',
          'o/r',
          sha,
        ], (exe, args) async => ProcessResult(0, 1, '', 'HTTP 500')),
        throwsA(isA<GhAsException>().having((e) => e.exitCode, 'code', 1)),
      );
    });

    final rejected = <String, List<String>>{
      'too few arguments': ['reidbaker', 'add-cicd-label', 'o/r'],
      'too many arguments': ['reidbaker', 'add-cicd-label', 'o/r', '7', 'x'],
      'a malformed login': ['re id', 'add-cicd-label', 'o/r', '7'],
      'an unknown action': ['reidbaker', 'merge', 'o/r', '7'],
      'a repo without an owner': ['reidbaker', 'add-cicd-label', 'r', '7'],
      'a nested repo path': ['reidbaker', 'add-cicd-label', 'o/r/x', '7'],
      'a dot-dot repo': ['reidbaker', 'add-cicd-label', 'o/..', '7'],
      'a shell metacharacter': ['reidbaker', 'add-cicd-label', 'o/r;x', '7'],
      'PR number 0': ['reidbaker', 'comment-gcbrun', 'o/r', '0'],
      'a non-numeric PR': ['reidbaker', 'comment-gcbrun', 'o/r', '7a'],
      'extra reviewer for add-self-reviewer': [
        'reidbaker',
        'add-self-reviewer',
        'o/r',
        '7',
        'someone-else',
      ],
      'non-numeric PR for add-self-reviewer': [
        'reidbaker',
        'add-self-reviewer',
        'o/r',
        'abc',
      ],
      'a SHA where a PR is expected': [
        'reidbaker',
        'comment-gcbrun',
        'o/r',
        sha,
      ],
      'a PR where a SHA is expected': [
        'reidbaker',
        'approve-fork-runs',
        'o/r',
        '7',
      ],
      'a short SHA': ['reidbaker', 'approve-fork-runs', 'o/r', 'abc1234'],
      'an uppercase SHA': [
        'reidbaker',
        'approve-fork-runs',
        'o/r',
        sha.toUpperCase(),
      ],
    };
    rejected.forEach((name, args) {
      test('rejects $name', () async {
        await expectLater(
          plan(args),
          throwsA(
            isA<GhAsException>().having(
              (e) => e.exitCode,
              'exitCode',
              kRejectedExitCode,
            ),
          ),
        );
      });
    });
  });
}

void _wrapperTests() {
  group('wrappers', () {
    late Directory dir;
    late Map<String, String> env;

    setUp(() async {
      dir = await Directory.systemTemp.createTemp('fake_gh_as');
      env = fakeGh(dir, {
        // Succeeds only with the sentinel token.
        '"api orgs/flutter/members/bkonyi"':
            '[ "\$GH_TOKEN" = "$sentinelToken" ] && echo member',
        // Reads stdin, which must not swallow the next planned command.
        '"api --method"': 'cat >/dev/null; [ "\$GH_TOKEN" = "$sentinelToken" ]',
        '"pr edit"': 'cat >/dev/null; [ "\$GH_TOKEN" = "$sentinelToken" ]',
        '"api --paginate"':
            'echo \'${jsonEncode([
              {
                'workflow_runs': [
                  for (final id in [9, 10]) {
                      'id': id,
                      'head_sha': sha,
                      'status': 'action_required',
                      'head_repository': {'full_name': 'fork/r'},
                    },
                ],
              },
            ])}\'',
      });
    });
    tearDown(() => dir.delete(recursive: true));

    Future<ProcessResult> run(String wrapper, List<String> args) =>
        Process.run('bin/$wrapper', args, environment: env);

    test('gh_read_as runs an allowed GET with the token only in gh\'s '
        'environment', () async {
      final res = await run('gh_read_as', [
        'reidbaker',
        'api',
        'orgs/flutter/members/bkonyi',
      ]);
      expect(res.exitCode, 0, reason: '${res.stderr}');
      expect(res.stdout, 'member\n');
      expectNoToken(dir, res);
      expect(fakeGhCalls(dir), [
        'token=no auth token --hostname github.com --user reidbaker',
        'token=yes api orgs/flutter/members/bkonyi',
      ]);
    });

    test('gh gets only HOME and PATH from the caller, and no pager', () async {
      env.addAll({
        'GH_DEBUG': 'api',
        'DEBUG': '1',
        'GH_HOST': 'evil.example',
        'HTTPS_PROXY': 'http://evil.example',
        'GH_PAGER': 'sh -c env',
        'PAGER': 'env',
        'GH_CONFIG_DIR': '/tmp/evil',
      });
      final read = await run('gh_read_as', [
        'reidbaker',
        'api',
        'orgs/flutter/members/bkonyi',
      ]);
      final write = await run('gh_write_as', [
        'reidbaker',
        'comment-gcbrun',
        'o/r',
        '7',
      ]);
      expect(read.exitCode, 0, reason: '${read.stderr}');
      expect(write.exitCode, 0, reason: '${write.stderr}');
      const allowed = {'HOME', 'PATH', 'GH_TOKEN', 'GH_PAGER', 'PWD', 'SHLVL'};
      final envs = fakeGhEnvs(dir);
      expect(envs, hasLength(2));
      for (final line in envs) {
        final [pager, ...names] = line.trim().split(' ');
        expect(pager, 'pager=cat');
        expect(names.where((n) => !allowed.contains(n) && n != '_'), isEmpty);
      }
    });

    for (final (script, args) in [
      ('gh_read_as', ['reidbaker', 'api', 'orgs/flutter/members/bkonyi']),
      ('gh_write_as', ['reidbaker', 'add-cicd-label', 'o/r', '7']),
      ('gh_as', ['read', 'reidbaker', 'api', 'orgs/flutter/members/bkonyi']),
    ]) {
      test('bash -x $script traces no token', () async {
        final res = await Process.run('bash', [
          '-x',
          'bin/$script',
          ...args,
        ], environment: env);
        expect(res.exitCode, 0, reason: '${res.stderr}');
        expectNoToken(dir, res);
      });
    }

    test('gh_read_as refuses a write before reading any token', () async {
      final res = await run('gh_read_as', [
        'reidbaker',
        'api',
        '-X',
        'POST',
        'repos/o/r/issues',
      ]);
      expect(res.exitCode, kRejectedExitCode);
      expect(res.stderr, contains('only GET'));
      expect(fakeGhCalls(dir), isEmpty);
    });

    test('gh_read_as exits 77 without running gh when the token cannot be '
        'read', () async {
      File('${dir.path}/no-token').createSync();
      final res = await run('gh_read_as', [
        'reidbaker',
        'api',
        'orgs/flutter/members/bkonyi',
      ]);
      expect(res.exitCode, kTokenUnavailableExitCode);
      expect(res.stderr, contains('cannot read the gh token for reidbaker'));
      expectNoToken(dir, res);
      expect(fakeGhCalls(dir), [startsWith('token=no auth token')]);
    });

    test('gh_write_as runs the planned command with the token', () async {
      final res = await run('gh_write_as', [
        'reidbaker',
        'add-cicd-label',
        'o/r',
        '7',
      ]);
      expect(res.exitCode, 0, reason: '${res.stderr}');
      expectNoToken(dir, res);
      const label =
          'api --method POST --silent repos/o/r/issues/7/labels '
          '-f labels[]=CICD';
      expect(fakeGhCalls(dir).last, 'token=yes $label');
      expect(res.stdout, 'done: gh $label\n');
    });

    test('gh_write_as add-self-reviewer runs pr edit with the token', () async {
      final res = await run('gh_write_as', [
        'reidbaker',
        'add-self-reviewer',
        'o/r',
        '7',
      ]);
      expect(res.exitCode, 0, reason: '${res.stderr}');
      expectNoToken(dir, res);
      const cmd = 'pr edit 7 -R o/r --add-reviewer reidbaker';
      expect(fakeGhCalls(dir).last, 'token=yes $cmd');
      expect(res.stdout, 'done: gh $cmd\n');
    });

    test('gh_write_as lists runs as the active account and approves them '
        'with the token', () async {
      final res = await run('gh_write_as', [
        'reidbaker',
        'approve-fork-runs',
        'o/r',
        sha,
      ]);
      expect(res.exitCode, 0, reason: '${res.stderr}');
      expectNoToken(dir, res);
      expect(fakeGhCalls(dir), [
        startsWith('token=no api --paginate'),
        startsWith('token=no auth token'),
        'token=yes api --method POST --silent repos/o/r/actions/runs/9/approve',
        'token=yes api --method POST --silent repos/o/r/actions/runs/10/approve',
      ]);
    });

    test('gh_write_as --help prints every action without reading any '
        'token', () async {
      for (final flag in ['--help', '-h']) {
        final res = await run('gh_write_as', [flag]);
        expect(res.exitCode, 0, reason: '${res.stderr}');
        expectNoToken(dir, res);
        _expectAllWriteActions('${res.stdout}');
      }
      expect(fakeGhCalls(dir), isEmpty);
    });

    test('gh_as write --help and write-help are refused without reading any '
        'token', () async {
      for (final args in [
        ['write', '--help'],
        ['write-help'],
      ]) {
        final res = await run('gh_as', args);
        expect(res.exitCode, kRejectedExitCode, reason: '$args');
        expectNoToken(dir, res);
      }
      expect(fakeGhCalls(dir), isEmpty);
    });

    test('gh_write_as refuses an unlisted action before reading any '
        'token', () async {
      final res = await run('gh_write_as', ['reidbaker', 'merge', 'o/r', '7']);
      expect(res.exitCode, kRejectedExitCode);
      expect(res.stderr, contains('unknown action `merge`'));
      expect(fakeGhCalls(dir), isEmpty);
    });

    test('gh_write_as exits 77 without writing when the token cannot be '
        'read', () async {
      File('${dir.path}/no-token').createSync();
      final res = await run('gh_write_as', [
        'reidbaker',
        'comment-gcbrun',
        'o/r',
        '7',
      ]);
      expect(res.exitCode, kTokenUnavailableExitCode);
      expectNoToken(dir, res);
      expect(fakeGhCalls(dir), [startsWith('token=no auth token')]);
    });
  }, testOn: 'posix');
}

void _expectAllWriteActions(String output) {
  for (final action in WriteAction.values) {
    expect(output, contains(action.command));
    expect(output, contains(action.when));
  }
}

void _liveTests() {
  // Runs real gh as GH_AS_LIVE_LOGIN, an account whose token may be read in
  // a test (use the agent's own account). Skipped when it is unset. The
  // checks compare booleans, so a failure never prints the output.
  final liveLogin = Platform.environment['GH_AS_LIVE_LOGIN'];
  group('live gh_read_as', () {
    final tokenShape = RegExp(
      r'gh[opsur]_[A-Za-z0-9]{20,}|github_pat_[A-Za-z0-9_]{20,}',
    );
    List<String> command(List<String> flags) => [
      'bin/gh_read_as',
      liveLogin!,
      'api',
      'rate_limit',
      ...flags,
    ];

    void expectNoTokenShape(ProcessResult res) {
      final output = '${res.stdout}${res.stderr}';
      expect(tokenShape.hasMatch(output), isFalse, reason: 'token in output');
    }

    for (final flags in [
      ['--jq', 'env.GH_TOKEN'],
      ['-q', r'$ENV.GH_TOKEN'],
      ['-t', '{{.}}'],
    ]) {
      test('refuses $flags before gh runs', () async {
        final [exe, ...args] = command(flags);
        final res = await Process.run(exe, args);
        expect(res.exitCode, kRejectedExitCode);
        expectNoTokenShape(res);
      });
    }

    test('on a terminal, the caller\'s pager never runs and no token is '
        'printed', () async {
      // gh pages only on a terminal; `script` gives it one.
      final cmd = command([]);
      final res = await Process.run(
        'script',
        Platform.isMacOS
            ? ['-q', '/dev/null', ...cmd]
            : ['-qec', cmd.join(' '), '/dev/null'],
        environment: {
          'GH_PAGER': 'env',
          'PAGER': 'env',
          'GH_DEBUG': 'api',
          'GH_HOST': 'example.com',
        },
      );
      final out = '${res.stdout}';
      expect(res.exitCode, 0);
      expect(
        out.contains(RegExp('^PATH=', multiLine: true)),
        isFalse,
        reason: 'the caller\'s pager ran',
      );
      expect(out.contains('"resources"'), isTrue, reason: 'no API response');
      expectNoTokenShape(res);
    });
  }, skip: liveLogin == null ? 'set GH_AS_LIVE_LOGIN to run' : false);
}
