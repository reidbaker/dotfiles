import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/pr_triage/cli.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

import 'fake_gh.dart';

final _head = 'c' * 40;

final _commitsJson = jsonEncode([
  [
    {
      'sha': _head,
      'parents': [
        {'sha': 'e' * 40},
      ],
    },
  ],
]);

String _threadsPayload({
  String author = 'agent',
  List<(String, String)> comments = const [],
  String? baseRefName,
  String? baseRefOid,
}) => jsonEncode({
  'data': {
    'repository': {
      'pullRequest': {
        'author': {'login': author},
        'headRefOid': _head,
        'baseRefName': ?baseRefName,
        'baseRefOid': ?baseRefOid,
        'reviewThreads': {
          'pageInfo': {'hasNextPage': false},
          'nodes': [
            if (comments.isNotEmpty)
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
});

typedef _CliResult = ({int exitCode, String stdout, String stderr});

/// Runs `runPrTriageCli` in-process against [fs] and an in-memory `gh` runner.
Future<_CliResult> _runInProcess(
  List<String> args, {
  required MemoryFileSystem fs,
  required String threadsJson,
  String? baseCommitJson,
  DateTime Function()? clock,
  String? agent = 'agent',
  bool readyFlag = true,
}) async {
  final out = StringBuffer();
  final err = StringBuffer();
  final code = await runPrTriageCli(
    [
      if (readyFlag) '--ready',
      if (readyFlag && agent != null) ...['--agent', agent],
      ...args,
    ],
    fs: fs,
    runner: (exe, a) async {
      if (a.length > 1 && a[1] == 'graphql') {
        final isBaseLookup = a.any((arg) => arg.contains('object(oid:'));
        return ProcessResult(
          0,
          0,
          isBaseLookup ? (baseCommitJson ?? '{}') : threadsJson,
          '',
        );
      }
      return ProcessResult(0, 0, _commitsJson, '');
    },
    out: out,
    err: err,
    homeDir: '/home/agent',
    clock: clock,
  );
  return (exitCode: code, stdout: out.toString(), stderr: err.toString());
}

String _writeLog(MemoryFileSystem fs, String sha, {String repo = 'o/r'}) {
  const path = '/logs/review-log.jsonl';
  fs.file(path)
    ..createSync(recursive: true)
    ..writeAsStringSync(
      '${jsonEncode({'event': 'review', 'skill': 'adversarial-review', 'repo': repo, 'reviewed_sha': sha})}\n',
    );
  return path;
}

void main() {
  late MemoryFileSystem fs;
  late String threadsJson;

  setUp(() {
    fs = MemoryFileSystem();
    threadsJson = _threadsPayload();
  });

  Future<_CliResult> run(List<String> args, {String? agent = 'agent'}) =>
      _runInProcess(args, fs: fs, threadsJson: threadsJson, agent: agent);

  test('prints READY and exits 0 when the head is reviewed', () async {
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stdout, 'READY o/r#7\n');
  });

  test('prints one line per PR and exits 1 when any is not ready', () async {
    final res = await run([
      '--pr',
      'o/r#7,x/y#8',
      '--review-log',
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
    expect(const LineSplitter().convert(res.stdout), [
      'READY o/r#7',
      startsWith('NOT READY x/y#8: no adversarial-review entry'),
    ]);
  });

  test('warns and is NOT READY when the log is missing', () async {
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      '/logs/missing.jsonl',
    ]);
    expect(res.exitCode, 1);
    expect(res.stderr, contains('no review log at'));
    expect(res.stdout, startsWith('NOT READY o/r#7'));
  });

  test('--agent decides whose reply answers a thread', () async {
    threadsJson = _threadsPayload(
      author: 'reidbaker',
      comments: [('matt561', 'Rename this.'), ('helper-agent', 'Done.')],
    );
    final log = _writeLog(fs, _head);
    final other = await run(['--pr', 'o/r#7', '--review-log', log]);
    expect(other.exitCode, 1, reason: other.stdout);
    expect(other.stdout, contains('u-helper-agent'));
    final helper = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      log,
    ], agent: 'helper-agent');
    expect(helper.exitCode, 0, reason: helper.stdout);
  });

  test('exits 64 without --agent', () async {
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ], agent: null);
    expect(res.exitCode, 64);
    expect(res.stderr, contains('--ready requires --agent'));
  });

  test("on the user's own PR, the user's request still waits", () async {
    threadsJson = _threadsPayload(
      author: 'reidbaker',
      comments: [('matt561', 'Rename this.'), ('reidbaker', '+1 please fix')],
    );
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ], agent: 'reidbaker-agent');
    expect(res.exitCode, 1, reason: res.stdout);
    expect(res.stdout, contains('u-reidbaker'));
  });

  test('a reidbaker request waits for the agent and is quoted', () async {
    threadsJson = _threadsPayload(
      comments: [('matt561', 'Rename this.'), ('reidbaker', '+1 please fix')],
    );
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 1, reason: res.stdout);
    expect(res.stdout, contains('reidbaker at u-reidbaker: "+1 please fix"'));
  });

  test('a reidbaker settling reply still waits for the agent', () async {
    threadsJson = _threadsPayload(
      comments: [('matt561', 'Rename this?'), ('reidbaker', 'Fine as is.')],
    );
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 1, reason: res.stdout);
    expect(res.stdout, contains('reidbaker at u-reidbaker: "Fine as is."'));
  });

  test('an agent reply after reidbaker answers the thread', () async {
    threadsJson = _threadsPayload(
      comments: [
        ('matt561', 'Rename this?'),
        ('reidbaker', 'Fine as is.'),
        ('agent', 'Keeping the name; no change needed.'),
      ],
    );
    final res = await run([
      '--pr',
      'o/r#7',
      '--review-log',
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 0, reason: res.stdout);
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
      _writeLog(fs, _head),
    ]);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stdout, 'READY o/r#7\n');
  });

  test('exits 64 on invalid --top, --limit, or --threads --ready', () async {
    await _expectUsageErrors(fs, threadsJson, const [
      ['--top', 'abc'],
      ['--top', '-1'],
      ['--limit', '0'],
      ['--threads', '--ready', '--repo', 'o/r'],
    ]);
  });

  test('accepts --top 0 and returns empty highlight lists', () async {
    const configPath = '/config.yaml';
    fs.file(configPath)
      ..createSync(recursive: true)
      ..writeAsStringSync('accounts: [agent]\n');
    final searchJson = jsonEncode({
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
    });
    final res = await _runInProcess(
      ['--config', configPath, '--top', '0', '--pr', 'o/r#1', '--pr', 'o/r#2'],
      fs: fs,
      threadsJson: searchJson,
      readyFlag: false,
    );
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    final payload = jsonDecode(res.stdout) as Map<String, dynamic>;
    expect(payload['my_work'], hasLength(1));
    expect(payload['review_queue'], hasLength(1));
    expect(payload['top_my_work'], isEmpty);
    expect(payload['top_review_queue'], isEmpty);
  });

  test('warns on stale base commit in --ready without changing exit code and honours --config', () async {
    final now = DateTime.utc(2026, 1, 15, 10);
    final staleThreads = _threadsPayload(
      baseRefName: 'master',
      baseRefOid: 'e' * 40,
    );
    final staleBase = jsonEncode({
      'data': {
        'repository': {
          'object': {'authoredDate': '2026-01-03T10:00:00Z'},
        },
      },
    });
    final log = _writeLog(fs, _head, repo: 'flutter/flutter');

    final warned = await _runInProcess(
      ['--pr', 'flutter/flutter#196738', '--review-log', log],
      fs: fs,
      threadsJson: staleThreads,
      baseCommitJson: staleBase,
      clock: () => now,
    );
    expect(warned.exitCode, 0, reason: warned.stderr);
    expect(warned.stdout, contains('READY flutter/flutter#196738\n'));
    expect(warned.stdout, contains('  WARNING: base commit is 12 days old'));

    fs.file('/disabled.yaml')
      ..createSync(recursive: true)
      ..writeAsStringSync('accounts: [agent]\nmax_base_commit_age_days: {}\n');
    final silenced = await _runInProcess(
      [
        '--pr',
        'flutter/flutter#196738',
        '--review-log',
        log,
        '--config',
        '/disabled.yaml',
      ],
      fs: fs,
      threadsJson: staleThreads,
      baseCommitJson: staleBase,
      clock: () => now,
    );
    expect(silenced.exitCode, 0);
    expect(silenced.stdout, 'READY flutter/flutter#196738\n');

    fs.file('/bad.yaml')
      ..createSync(recursive: true)
      ..writeAsStringSync('max_base_commit_age_days: nope\n');
    final badConfig = await _runInProcess(
      [
        '--pr',
        'flutter/flutter#196738',
        '--review-log',
        log,
        '--config',
        '/bad.yaml',
      ],
      fs: fs,
      threadsJson: staleThreads,
      clock: () => now,
    );
    expect(badConfig.exitCode, 64);
    expect(badConfig.stderr, contains('Invalid --config'));
  });

  test('--ready auto-discovers config.yaml and ignores invalid auto-discovered config', () async {
    final now = DateTime.utc(2026, 1, 15, 10);
    final staleThreads = _threadsPayload(
      baseRefName: 'master',
      baseRefOid: 'e' * 40,
    );
    final staleBase = jsonEncode({
      'data': {
        'repository': {
          'object': {'authoredDate': '2026-01-03T10:00:00Z'},
        },
      },
    });
    final log = _writeLog(fs, _head, repo: 'flutter/flutter');
    const autoPath =
        '/home/agent/.agents/skills/pr-triage/resources/config.yaml';

    fs.file(autoPath)
      ..createSync(recursive: true)
      ..writeAsStringSync('accounts: [agent]\nmax_base_commit_age_days: {}\n');
    final autoDisabled = await _runInProcess(
      ['--pr', 'flutter/flutter#196738', '--review-log', log],
      fs: fs,
      threadsJson: staleThreads,
      baseCommitJson: staleBase,
      clock: () => now,
    );
    expect(autoDisabled.exitCode, 0, reason: autoDisabled.stderr);
    expect(autoDisabled.stdout, 'READY flutter/flutter#196738\n');

    // An invalid auto-discovered config warns and falls back to defaults
    // instead of failing --ready.
    fs.file(autoPath).writeAsStringSync('max_base_commit_age_days: nope\n');
    final autoInvalid = await _runInProcess(
      ['--pr', 'flutter/flutter#196738', '--review-log', log],
      fs: fs,
      threadsJson: staleThreads,
      baseCommitJson: staleBase,
      clock: () => now,
    );
    expect(autoInvalid.exitCode, 0, reason: autoInvalid.stderr);
    expect(autoInvalid.stderr, contains('ignoring invalid config'));
    expect(autoInvalid.stdout, contains('READY flutter/flutter#196738\n'));
    expect(
      autoInvalid.stdout,
      contains('  WARNING: base commit is 12 days old'),
    );
  });

  test('subprocess smoke test: bin/pr_triage.dart --ready prints READY and exits 0', () async {
    final dir = await Directory.systemTemp.createTemp('fake_gh_ready');
    addTearDown(() => dir.delete(recursive: true));
    File('${dir.path}/commits.json').writeAsStringSync(_commitsJson);
    File('${dir.path}/threads.json').writeAsStringSync(_threadsPayload());
    final logPath = '${dir.path}/review-log.jsonl';
    File(logPath).writeAsStringSync(
      '${jsonEncode({'event': 'review', 'skill': 'adversarial-review', 'repo': 'o/r', 'reviewed_sha': _head})}\n',
    );
    final env = fakeGh(dir, {
      '"api graphql"': 'cat "${dir.path}/threads.json"',
      '"api repos/o/r/pulls/7/commits"': 'cat "${dir.path}/commits.json"',
    });
    final res = await Process.run(Platform.resolvedExecutable, [
      'run',
      'bin/pr_triage.dart',
      '--ready',
      '--agent',
      'agent',
      '--pr',
      'o/r#7',
      '--review-log',
      logPath,
    ], environment: env);
    expect(res.exitCode, 0, reason: '${res.stdout}\n${res.stderr}');
    expect(res.stdout, 'READY o/r#7\n');
  }, testOn: 'posix');
}

Future<void> _expectUsageErrors(
  MemoryFileSystem fs,
  String threadsJson,
  List<List<String>> cases,
) async {
  for (final args in cases) {
    final res = await _runInProcess(
      args,
      fs: fs,
      threadsJson: threadsJson,
      readyFlag: false,
    );
    expect(res.exitCode, 64, reason: '$args -> ${res.stdout}\n${res.stderr}');
  }
}
