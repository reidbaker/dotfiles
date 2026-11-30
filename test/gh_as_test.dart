import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/gh_as/gh_as_policy.dart';
import 'package:test/test.dart';

import 'fake_gh.dart';

const sha = '0123456789abcdef0123456789abcdef01234567';

void main() {
  group('checkReadArgs', () {
    const endpoint = 'orgs/flutter/members/bkonyi';
    final allowed = <List<String>>[
      [],
      ['--silent'],
      ['--jq', '.state'],
      ['--jq=.state'],
      ['-q', '.state'],
      ['-t', '{{.login}}'],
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
        expect(
          () => checkReadArgs(['reidbaker', 'api', endpoint, ...flags]),
          returnsNormally,
        );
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
      'an absolute URL': ['reidbaker', 'api', 'https://example.com/x'],
    };
    rejected.forEach((name, args) {
      test('rejects $name', () {
        expect(
          () => checkReadArgs(args),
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

    test('comment-gcbrun comments exactly /gcbrun', () async {
      expect(await plan(['reidbaker', 'comment-gcbrun', 'o/r', '7']), [
        [...post, 'repos/o/r/issues/7/comments', '-f', 'body=/gcbrun'],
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

  group('wrappers', () {
    late Directory dir;
    late Map<String, String> env;

    setUp(() async {
      dir = await Directory.systemTemp.createTemp('fake_gh_as');
      env = fakeGh(dir, {
        // Succeeds only with the sentinel token.
        '"api orgs/flutter/members/bkonyi"':
            '[ "\$GH_TOKEN" = "$sentinelToken" ]',
        '"api --method"': '[ "\$GH_TOKEN" = "$sentinelToken" ]',
        '"api --paginate"':
            'echo \'${jsonEncode([
              {
                'workflow_runs': [
                  {
                    'id': 9,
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
      expectNoToken(dir, res);
      expect(fakeGhCalls(dir), [
        'token=no auth token --hostname github.com --user reidbaker',
        'token=yes api orgs/flutter/members/bkonyi',
      ]);
    });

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
      ]);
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
