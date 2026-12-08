@TestOn('posix')
library;

import 'dart:convert';
import 'dart:io';

import 'package:test/test.dart';

/// End-to-end checks of `--ready` exit codes and output. A fake `gh` on PATH
/// answers from fixture files, so no network is touched.
void main() {
  final head = 'c' * 40;
  final commits = jsonEncode([
    [
      {
        'sha': head,
        'parents': [
          {'sha': 'e' * 40},
        ],
      },
    ],
  ]);
  final threads = jsonEncode({
    'data': {
      'repository': {
        'pullRequest': {
          'author': {'login': 'agent'},
          'headRefOid': head,
          'reviewThreads': {
            'pageInfo': {'hasNextPage': false},
            'nodes': <Object>[],
          },
        },
      },
    },
  });

  late Directory dir;
  late Map<String, String> env;

  setUp(() async {
    dir = await Directory.systemTemp.createTemp('fake_gh_ready');
    File('${dir.path}/commits.json').writeAsStringSync(commits);
    File('${dir.path}/threads.json').writeAsStringSync(threads);
    final gh = File('${dir.path}/gh')
      ..writeAsStringSync(
        '#!/bin/sh\n'
        'case "\$2" in\n'
        '  graphql) cat "${dir.path}/threads.json" ;;\n'
        '  *) cat "${dir.path}/commits.json" ;;\n'
        'esac\n',
      );
    await Process.run('chmod', ['+x', gh.path]);
    env = {'PATH': '${dir.path}:${Platform.environment['PATH']}'};
  });
  tearDown(() => dir.delete(recursive: true));

  /// Runs `--ready` with [args], passing `--agent` [agent] unless it is null.
  Future<ProcessResult> run(List<String> args, {String? agent = 'agent'}) =>
      Process.run(Platform.resolvedExecutable, [
        'run',
        'bin/pr_triage.dart',
        '--ready',
        if (agent != null) ...['--agent', agent],
        ...args,
      ], environment: env);

  String writeLog(String sha) {
    final path = '${dir.path}/review-log.jsonl';
    File(path).writeAsStringSync(
      '${jsonEncode({'event': 'review', 'skill': 'adversarial-review', 'repo': 'o/r', 'reviewed_sha': sha})}\n',
    );
    return path;
  }

  test('prints READY and exits 0 when the head is reviewed', () async {
    final res = await run(['--pr', 'o/r#7', '--review-log', writeLog(head)]);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stdout, 'READY o/r#7\n');
  });

  test('prints one line per PR and exits 1 when any is not ready', () async {
    final res = await run([
      '--pr',
      'o/r#7,x/y#8',
      '--review-log',
      writeLog(head),
    ]);
    expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
    expect(const LineSplitter().convert(res.stdout as String), [
      'READY o/r#7',
      startsWith('NOT READY x/y#8: no adversarial-review entry'),
    ]);
  });

  test('warns and is NOT READY when the log is missing', () async {
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      '${dir.path}/missing.jsonl',
    ]);
    expect(res.exitCode, 1);
    expect(res.stderr, contains('no review log at'));
    expect(res.stdout, startsWith('NOT READY o/r#7'));
  });

  /// Writes one unresolved thread on a PR by [author], with one comment for
  /// each (login, body) pair of [comments], in order.
  void writeThread(String author, List<(String, String)> comments) {
    File('${dir.path}/threads.json').writeAsStringSync(
      jsonEncode({
        'data': {
          'repository': {
            'pullRequest': {
              'author': {'login': author},
              'headRefOid': head,
              'reviewThreads': {
                'pageInfo': {'hasNextPage': false},
                'nodes': [
                  {
                    'isResolved': false,
                    'comments': {
                      'nodes': [
                        for (final (login, body) in comments)
                          {
                            'author': {'login': login, '__typename': 'User'},
                            'body': body,
                            'createdAt': '2026-11-02T00:00:00Z',
                            'url': 'u-$login',
                          },
                      ],
                    },
                  },
                ],
              },
            },
          },
        },
      }),
    );
  }

  test('--agent decides whose reply answers a thread', () async {
    writeThread('reidbaker', [
      ('matt561', 'Rename this.'),
      ('helper-agent', 'Done.'),
    ]);
    final log = writeLog(head);
    final other = await run(['--pr', 'o/r#7', '--review-log', log]);
    expect(other.exitCode, 1, reason: '${other.stdout}');
    expect(other.stdout, contains('u-helper-agent'));
    final helper = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      log,
    ], agent: 'helper-agent');
    expect(helper.exitCode, 0, reason: '${helper.stdout}');
  });

  test('exits 64 without --agent', () async {
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      writeLog(head),
    ], agent: null);
    expect(res.exitCode, 64);
    expect(res.stderr, contains('--ready requires --agent'));
  });

  test("on the user's own PR, the user's request still waits", () async {
    // Without --agent, the PR author would be the answerer.
    writeThread('reidbaker', [
      ('matt561', 'Rename this.'),
      ('reidbaker', '+1 please fix'),
    ]);
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      writeLog(head),
    ], agent: 'reidbaker-agent');
    expect(res.exitCode, 1, reason: '${res.stdout}');
    expect(res.stdout, contains('u-reidbaker'));
  });

  test('a reidbaker request waits for the agent and is quoted', () async {
    writeThread('agent', [
      ('matt561', 'Rename this.'),
      ('reidbaker', '+1 please fix'),
    ]);
    final res = await run(['--pr', 'o/r#7', '--review-log', writeLog(head)]);
    expect(res.exitCode, 1, reason: '${res.stdout}');
    expect(res.stdout, contains('reidbaker at u-reidbaker: "+1 please fix"'));
  });

  test('a reidbaker settling reply still waits for the agent', () async {
    writeThread('agent', [
      ('matt561', 'Rename this?'),
      ('reidbaker', 'Fine as is.'),
    ]);
    final res = await run(['--pr', 'o/r#7', '--review-log', writeLog(head)]);
    expect(res.exitCode, 1, reason: '${res.stdout}');
    expect(res.stdout, contains('reidbaker at u-reidbaker: "Fine as is."'));
  });

  test('an agent reply after reidbaker answers the thread', () async {
    writeThread('agent', [
      ('matt561', 'Rename this?'),
      ('reidbaker', 'Fine as is.'),
      ('agent', 'Keeping the name; no change needed.'),
    ]);
    final res = await run(['--pr', 'o/r#7', '--review-log', writeLog(head)]);
    expect(res.exitCode, 0, reason: '${res.stdout}');
    expect(res.stdout, 'READY o/r#7\n');
  });

  test('exits 64 without --pr', () async {
    final res = await run([]);
    expect(res.exitCode, 64);
    expect(res.stderr, contains('--ready requires --pr'));
  });

  test('accepts bare --pr number when --repo is provided', () async {
    final res = await run([
      '--repo',
      'o/r',
      '--pr',
      '7',
      '--review-log',
      writeLog(head),
    ]);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stdout, 'READY o/r#7\n');
  });

  test('exits 64 on invalid --top, --limit, or --threads --ready', () async {
    await _expectUsageErrors(env, const [
      ['--top', 'abc'],
      ['--top', '-1'],
      ['--limit', '0'],
      ['--threads', '--ready', '--repo', 'o/r'],
    ]);
  });

  test('accepts --top 0 and returns empty highlight lists', () async {
    final configPath = '${dir.path}/config.yaml';
    File(configPath).writeAsStringSync('accounts: [agent]\n');
    File('${dir.path}/threads.json').writeAsStringSync(
      jsonEncode({
        'data': {
          'search': {
            'issueCount': 2,
            'nodes': [
              {
                'number': 1,
                'title': 'Authored PR',
                'url': 'https://github.com/o/r/pull/1',
                'repository': {'nameWithOwner': 'o/r'},
                'author': {'login': 'agent'},
                'mergeable': 'MERGEABLE',
              },
              {
                'number': 2,
                'title': 'Review PR',
                'url': 'https://github.com/o/r/pull/2',
                'repository': {'nameWithOwner': 'o/r'},
                'author': {'login': 'teammate'},
                'mergeable': 'MERGEABLE',
              },
            ],
          },
        },
      }),
    );
    final res = await Process.run(Platform.resolvedExecutable, [
      'run',
      'bin/pr_triage.dart',
      '--config',
      configPath,
      '--top',
      '0',
      '--pr',
      'o/r#1',
      '--pr',
      'o/r#2',
    ], environment: env);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    final payload = jsonDecode(res.stdout as String) as Map<String, dynamic>;
    expect(payload['my_work'], hasLength(1));
    expect(payload['review_queue'], hasLength(1));
    expect(payload['top_my_work'], isEmpty);
    expect(payload['top_review_queue'], isEmpty);
  });
}

Future<void> _expectUsageErrors(
  Map<String, String> env,
  List<List<String>> cases,
) async {
  for (final args in cases) {
    final res = await Process.run(Platform.resolvedExecutable, [
      'run',
      'bin/pr_triage.dart',
      ...args,
    ], environment: env);
    expect(res.exitCode, 64, reason: '$args -> ${res.stdout}\n${res.stderr}');
  }
}
