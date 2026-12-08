import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/pr_triage/cli.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:test/test.dart';

import 'fake_gh.dart';

typedef _CliResult = ({int exitCode, String stdout, String stderr});

Future<_CliResult> _runThreadsCli(
  List<String> args, {
  ProcessRunner? runner,
}) async {
  final out = StringBuffer();
  final err = StringBuffer();
  final code = await runPrTriageCli(args, runner: runner, out: out, err: err);
  return (exitCode: code, stdout: out.toString(), stderr: err.toString());
}

Future<ProcessResult> _mergedFollowUpFailingRunner(
  String mergedJson,
  String pageJson,
  String exe,
  List<String> args,
) async {
  final joined = args.join(' ');
  if (joined.contains('--state open')) return ProcessResult(0, 0, '[]', '');
  if (joined.contains('pullRequests')) {
    return ProcessResult(0, 0, mergedJson, '');
  }
  if (joined.contains('graphql')) return ProcessResult(0, 0, pageJson, '');
  if (joined.contains('--paginate')) return ProcessResult(0, 0, '[[]]', '');
  return ProcessResult(0, 1, '', 'HTTP 502');
}

/// Checks `--threads` CLI exit codes, stderr reporting, and subprocess wiring.
void main() {
  test('--threads exits non-zero when gh fails', () async {
    final res = await _runThreadsCli([
      '--threads',
      '--repo',
      'o/r',
    ], runner: (exe, args) async => ProcessResult(0, 1, '', 'HTTP 502'));
    expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stderr, contains('fetch failed'));
  });

  test('--threads exits non-zero when a follow-up lookup fails', () async {
    final now = DateTime.now().toUtc();
    final mergedAt = now.subtract(const Duration(hours: 1)).toIso8601String();
    final repliedAt = now.toIso8601String();
    final page = jsonEncode({
      'data': {
        'repository': {
          'pullRequest': {
            'reviewThreads': {
              'pageInfo': {'hasNextPage': false},
              'nodes': [
                {
                  'isResolved': false,
                  'path': 'a.md',
                  'line': 1,
                  'comments': {
                    'nodes': [
                      {
                        'databaseId': 1,
                        'author': {'login': 'bot'},
                        'createdAt': repliedAt,
                        'body': 'see #9',
                      },
                    ],
                  },
                },
              ],
            },
          },
        },
      },
    });
    final merged = jsonEncode({
      'data': {
        'repository': {
          'pullRequests': {
            'pageInfo': {'hasNextPage': false},
            'nodes': [
              {
                'number': 1,
                'title': 't',
                'url': 'u',
                'mergedAt': mergedAt,
                'updatedAt': mergedAt,
              },
            ],
          },
        },
      },
    });

    final res = await _runThreadsCli(
      ['--threads', '--repo', 'o/r', '--agent', 'bot'],
      runner: (exe, args) =>
          _mergedFollowUpFailingRunner(merged, page, exe, args),
    );
    expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stderr, contains('repos/o/r/issues/9'));
  });

  test('--threads without --repo is a usage error', () async {
    final res = await _runThreadsCli(['--threads']);
    expect(res.exitCode, 64);
  });

  test('--threads rejects non-positive --pr as a usage error', () async {
    final res = await _runThreadsCli([
      '--threads',
      '--repo',
      'o/r',
      '--pr',
      '-1',
    ]);
    expect(res.exitCode, 64);
  });

  test(
    'subprocess smoke test: bin/pr_triage.dart --threads exits 1 on gh error',
    () async {
      final dir = await Directory.systemTemp.createTemp('fake_gh_threads');
      addTearDown(() => dir.delete(recursive: true));
      final env = fakeGh(dir, {'"pr list"': 'echo "HTTP 502" >&2; exit 1'});
      final res = await Process.run(Platform.resolvedExecutable, [
        'run',
        'bin/pr_triage.dart',
        '--threads',
        '--repo',
        'o/r',
      ], environment: env);
      expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
      expect(res.stderr, contains('fetch failed'));
    },
    testOn: 'posix',
  );
}
