import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/pr_triage/github_fetcher.dart' show CommandRunner;
import 'package:dotfiles/src/repo_health/repo_health_collector.dart';
import 'package:dotfiles/src/repo_health/repo_health_stats.dart';
import 'package:test/test.dart';

final _now = DateTime.utc(2026, 12, 1);

Map<String, Object?> _pr(
  String author,
  String created, {
  int number = 1,
  String? merged,
  List<String> reviewers = const [],
}) => {
  'number': number,
  'author': {'login': author},
  'createdAt': created,
  'mergedAt': merged,
  'reviews': [
    for (final r in reviewers)
      {
        'author': {'login': r},
      },
  ],
};

void main() {
  _statsTests();
  _collectorTests();
}

void _statsTests() {
  group('percentile', () {
    test('median of odd and even lists (even takes the upper middle)', () {
      expect(median([3, 1, 2]), 2);
      expect(median([4, 1, 3, 2]), 3);
      expect(median(<num>[]), isNull);
    });

    test('p90 picks the nearest rank', () {
      expect(percentile(List.generate(11, (i) => i), 0.9), 9);
    });
  });

  group('ReleaseStats', () {
    test('reports gaps, age and how long unreleased work has waited', () {
      final stats = ReleaseStats.from(
        [
          (name: 'v0.2', date: DateTime.utc(2026, 10, 11)),
          (name: 'v0.1', date: DateTime.utc(2026, 10, 1)),
          (name: 'v0.3', date: DateTime.utc(2026, 11, 1)),
        ],
        now: _now,
        baseTag: 'v0.3',
        unreleasedCommits: 4,
        oldestUnreleased: DateTime.utc(2026, 11, 11),
      );

      expect(stats.lastTag, 'v0.3');
      expect(stats.daysSinceLast, 30);
      expect(stats.medianGapDays, 21);
      expect(stats.unreleasedCommits, 4);
      expect(stats.oldestUnreleasedDays, 20);
    });

    test('handles a repo with no tags', () {
      final stats = ReleaseStats.from(
        [],
        now: _now,
        baseTag: null,
        unreleasedCommits: 0,
      );

      expect(stats.lastTag, isNull);
      expect(stats.daysSinceLast, isNull);
      expect(stats.oldestUnreleasedDays, isNull);
    });
  });

  group('PrStats', () {
    final since = DateTime.utc(2026, 11, 1);

    test('counts authors and reviewers, ignoring self-reviews', () {
      final stats = PrStats.from([
        _pr(
          'agent',
          '2026-11-02T00:00:00Z',
          merged: '2026-11-03T00:00:00Z',
          reviewers: ['reid', 'agent'],
        ),
        _pr(
          'agent',
          '2026-11-04T00:00:00Z',
          merged: '2026-11-05T00:00:00Z',
          reviewers: ['reid', 'reid'],
        ),
        _pr(
          'pat',
          '2026-11-06T00:00:00Z',
          merged: '2026-11-07T00:00:00Z',
          reviewers: ['pat'],
        ),
        _pr('pat', '2026-11-08T00:00:00Z'),
      ], since: since);

      expect(stats.opened, 4);
      expect(stats.merged, 3);
      expect(stats.mergedWithoutReview, 1);
      expect(stats.authors, {'agent': 2, 'pat': 2});
      expect(stats.reviewers, {'reid': 2});
      expect(stats.topReviewerShare, closeTo(2 / 3, 1e-9));
    });

    test('drops PRs created before the window', () {
      final stats = PrStats.from([
        _pr('old', '2026-10-01T00:00:00Z', merged: '2026-10-02T00:00:00Z'),
      ], since: since);

      expect(stats.opened, 0);
      expect(stats.topReviewerShare, isNull);
    });

    test('keeps bots out of reviewers, human authors and review shares', () {
      final stats = PrStats.from([
        _pr(
          'app/dependabot',
          '2026-11-02T00:00:00Z',
          number: 1,
          merged: '2026-11-03T00:00:00Z',
          reviewers: ['gemini-code-assist', 'fluttergithubbot'],
        ),
        _pr(
          'engine-flutter-autoroll',
          '2026-11-03T00:00:00Z',
          number: 2,
          merged: '2026-11-03T01:00:00Z',
          reviewers: ['fluttergithubbot'],
        ),
        _pr(
          'flutteractionsbot',
          '2026-11-03T02:00:00Z',
          number: 3,
          merged: '2026-11-03T03:00:00Z',
        ),
        _pr(
          'reid',
          '2026-11-04T00:00:00Z',
          number: 4,
          merged: '2026-11-05T00:00:00Z',
          reviewers: ['github-actions[bot]', 'pat'],
        ),
        _pr(
          'talbot',
          '2026-11-05T00:00:00Z',
          number: 5,
          merged: '2026-11-06T00:00:00Z',
        ),
      ], since: since);

      expect(stats.botAuthored, 3);
      expect(stats.authors, {'reid': 1, 'talbot': 1});
      expect(stats.reviewers, {'pat': 1});
      expect(stats.mergedWithoutReview, 1);
      expect(stats.topReviewerShare, 0.5);
    });
  });

  group('IssueStats', () {
    test('reports intake, backlog age and time to close', () {
      final stats = IssueStats.from(
        [
          {
            'author': {'login': 'reid'},
            'createdAt': '2026-11-01T00:00:00Z',
            'closedAt': '2026-11-03T00:00:00Z',
          },
          {
            'author': {'login': 'user'},
            'createdAt': '2026-11-10T00:00:00Z',
            'closedAt': null,
          },
          {
            'author': {'login': 'reid'},
            'createdAt': '2026-09-10T00:00:00Z',
            'closedAt': null,
          },
        ],
        openIssues: [
          {'createdAt': '2026-11-10T00:00:00Z'},
          {'createdAt': '2026-09-10T00:00:00Z'},
        ],
        openNow: 7,
        since: DateTime.utc(2026, 10, 1),
      );

      expect(stats.opened, 2);
      expect(stats.openNow, 7);
      expect(stats.openByMonth, {'2026-09': 1, '2026-11': 1});
      expect(stats.medianDaysToClose, 2);
      expect(stats.authors, {'reid': 1, 'user': 1});
    });
  });

  group('CiStats', () {
    Map<String, Object?> run(String conclusion, int minutes) => {
      'conclusion': conclusion,
      'createdAt': '2026-11-02T00:00:00Z',
      'updatedAt': DateTime.utc(2026, 11, 2, 0, minutes).toIso8601String(),
    };

    test('counts only passes and failures, ignoring skipped or pending', () {
      final stats = CiStats.from([
        run('success', 10),
        run('failure', 20),
        run('timed_out', 30),
        run('cancelled', 1),
        run('skipped', 0),
        run('action_required', 0),
        run('stale', 0),
        {'conclusion': '', 'createdAt': '2026-11-03T00:00:00Z'},
      ]);

      expect(stats.runs, 3);
      expect(stats.failures, 2);
      expect(stats.failureRate, closeTo(2 / 3, 1e-9));
      expect(stats.medianMinutes, 20);
    });
  });

  test('coverageGatePattern finds common threshold spellings', () {
    expect(coverageGatePattern.hasMatch('  min_coverage: 73'), isTrue);
    expect(coverageGatePattern.hasMatch('run: x --fail-under=80'), isTrue);
    expect(coverageGatePattern.hasMatch('run: dart test --coverage'), isFalse);
  });
}

void _collectorTests() {
  group('RepoHealthCollector', () {
    late Directory clone;
    late List<List<String>> calls;

    setUp(() {
      clone = Directory.systemTemp.createTempSync('repo_health_test');
      calls = [];
    });

    tearDown(() => clone.deleteSync(recursive: true));

    CommandRunner fakeWith({int listSize = 1}) =>
        _fakeRunner(calls, listSize: listSize);

    test('collects every section with read-only calls', () async {
      final report = await RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: fakeWith(),
        now: _now,
      ).collect(windowDays: 90, workflow: 'ci.yaml');

      expect(report.releases.lastTag, 'v0.2');
      expect(report.releases.daysSinceLast, 30);
      expect(report.releases.unreleasedCommits, 2);
      expect(report.releases.oldestUnreleasedDays, 20);
      expect(report.prs.reviewers, {'reid': 1});
      expect(report.issues.openNow, 12);
      expect(report.truncated, isEmpty);
      expect(report.coverageGates, [
        '.github/workflows/ci.yaml:4: min_coverage: 73',
      ]);

      final gh = calls.where((c) => c.first == 'gh').toList();
      _expectReadOnlyGh(gh);
      expect(
        gh.firstWhere((c) => c[1] == 'pr'),
        containsAllInOrder(['--search', 'created:2026-09-02..2026-09-08']),
      );
      expect(
        gh.firstWhere((c) => c[1] == 'run'),
        containsAllInOrder(['--workflow', 'ci.yaml']),
      );
      final gitSubcommands = calls
          .where((c) => c.first == 'git')
          .map((c) => c[c[3] == '-c' ? 5 : 3])
          .toSet();
      expect(gitSubcommands, {
        'for-each-ref',
        'describe',
        'log',
        'ls-tree',
        'show',
      });
      expect(
        calls.firstWhere((c) => c.contains('log')),
        containsAllInOrder(['--first-parent', 'v0.2..HEAD']),
      );
      expect(
        calls.firstWhere(
          (c) => c.contains('--first-parent') && c.contains('--name-only'),
        ),
        contains('--no-renames'),
      );
      final lastTouchedStar = calls.firstWhere(
        (c) => c.contains('-1') && c.contains(':(glob)*'),
      );
      expect(
        lastTouchedStar,
        containsAllInOrder(['--first-parent', '--format=%cI']),
      );
      expect(lastTouchedStar, contains(':!sub'));
    });

    test(
      'includes _now when windowDays is a multiple of 7 and dedups slices',
      () async {
        final sliceCalls = <String>[];
        final report = await RepoHealthCollector(
          repo: 'o/r',
          clonePath: clone.path,
          now: DateTime.utc(2026, 12, 7, 18),
          runner: _sliceDedupRunner(sliceCalls),
        ).collect(windowDays: 7);

        expect(sliceCalls, [
          'created:2026-11-30..2026-12-06',
          'created:2026-12-07..2026-12-07',
        ]);
        expect(report.prs.opened, 3);
      },
    );

    // Month-over-month diffs compare metrics.json field by field, so a
    // renamed or removed field must fail here rather than read as "no
    // change". Update the skill's diff guidance when this changes.
    test('metrics.json schema is stable', () async {
      final report = await RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: fakeWith(),
        now: _now,
      ).collect();

      final json = report.toJson();
      expect(json.keys.toList(), [
        'repo',
        'generated_at',
        'window_days',
        'truncated',
        'releases',
        'prs',
        'issues',
        'ci',
        'coverage_gates',
        'ownership',
      ]);
      expect((json['ownership']! as List).map((o) => (o as Map)['piece']), [
        '*',
        'lib',
        'sub',
      ]);
      expect((json['ownership']! as List)[1], {
        'piece': 'lib',
        'commits': 0,
        'bot_commits': 0,
        'authors': <String, int>{},
        'reviewers': <String, int>{},
        'top_reviewer_share': null,
        'last_touched_days': 20,
        'codeowners': null,
      });
      expect((json['releases']! as Map).keys.toList(), [
        'tag_count',
        'last_tag',
        'days_since_last',
        'median_gap_days',
        'unreleased_commits',
        'oldest_unreleased_days',
      ]);
      expect((json['prs']! as Map).keys.toList(), [
        'opened',
        'merged',
        'merged_without_review',
        'bot_authored',
        'authors',
        'reviewers',
        'top_reviewer_share',
      ]);
      expect((json['issues']! as Map).keys.toList(), [
        'opened',
        'open_now',
        'open_by_month',
        'median_days_to_close',
        'p90_days_to_close',
        'authors',
      ]);
      expect((json['ci']! as Map).keys.toList(), [
        'runs',
        'failures',
        'failure_rate',
        'median_minutes',
        'oldest_run',
      ]);
    });

    test('flags lists that hit the fetch limit', () async {
      final report = await RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: fakeWith(listSize: kListLimit),
        now: _now,
      ).collect();

      expect(report.truncated, ['prs']);
    });

    test('surfaces a failing command as RepoHealthException', () async {
      final collector = RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: (exe, args) async => ProcessResult(0, 1, '', 'boom'),
        now: _now,
      );

      expect(collector.collect(), throwsA(isA<RepoHealthException>()));
    });

    test('wraps a missing executable as RepoHealthException', () async {
      final collector = RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: (exe, args) async => throw ProcessException(exe, args, 'nope'),
        now: _now,
      );

      expect(collector.collect(), throwsA(isA<RepoHealthException>()));
    });
  });
}

const _workflow = 'jobs:\n  cov:\n    with:\n      min_coverage: 73\n';

/// `(exitCode, stdout)` for a fake `git` call against a tree holding
/// `lib/`, `README.md` and `.github/workflows/ci.yaml`.
(int, String) _gitResult(List<String> args) {
  if (args.contains('show')) {
    return args.last == 'HEAD:.github/workflows/ci.yaml'
        ? (0, _workflow)
        : (128, '');
  }
  if (args.contains('ls-tree')) {
    if (args.last == '.github/workflows/') {
      return (0, '.github/workflows/ci.yaml\n');
    }
    return (
      0,
      '040000 tree aaa\t.github\x00040000 tree bbb\tlib\x00'
          '100644 blob ccc\tREADME.md\x00160000 commit ddd\tsub\x00',
    );
  }
  return (0, _gitOut(args));
}

String _gitOut(List<String> args) {
  if (args.contains('for-each-ref')) {
    return 'v0.1 2026-10-01T00:00:00Z\nv0.2 2026-11-01T00:00:00Z\n'
        'v9-branch 2026-11-25T00:00:00Z\n';
  }
  if (args.contains('describe')) return 'v0.2\n';
  if (args.contains('-1')) return '2026-11-11T00:00:00Z\n';
  return '2026-11-20T00:00:00Z\n2026-11-11T00:00:00Z\n';
}

String _ghOut(List<String> args, {required int listSize}) {
  if (args.first == 'api') return '{"total_count": 12}';
  if (args.first == 'pr') {
    return jsonEncode([
      for (var i = 0; i < listSize; i++)
        _pr(
          'agent',
          '2026-11-02T00:00:00Z',
          number: i + 1,
          merged: '2026-11-03T00:00:00Z',
          reviewers: ['reid'],
        ),
    ]);
  }
  return '[]';
}

CommandRunner _fakeRunner(List<List<String>> calls, {required int listSize}) =>
    (exe, args) async {
      calls.add([exe, ...args]);
      final (code, out) = exe == 'git'
          ? _gitResult(args)
          : (0, _ghOut(args, listSize: listSize));
      return ProcessResult(0, code, out, '');
    };

void _expectReadOnlyGh(List<List<String>> gh) {
  for (final c in gh) {
    final verb = c[1] == 'api' ? c.sublist(2, 4).join(' ') : c[2];
    expect(verb, anyOf('list', '-X GET'), reason: c.join(' '));
  }
}

CommandRunner _sliceDedupRunner(List<String> sliceCalls) => (exe, args) async {
  if (exe == 'git') {
    final (code, out) = _gitResult(args);
    return ProcessResult(0, code, out, '');
  }
  if (args.first == 'api') return ProcessResult(0, 0, '{"total_count": 0}', '');
  if (args.first == 'pr') {
    final search = args[args.indexOf('--search') + 1];
    sliceCalls.add(search);
    final body = search.startsWith('created:2026-11-30')
        ? [
            _pr('a', '2026-12-01T00:00:00Z', number: 10),
            _pr('b', '2026-12-06T00:00:00Z', number: 11),
          ]
        : [
            _pr('b', '2026-12-06T00:00:00Z', number: 11),
            _pr('c', '2026-12-07T12:00:00Z', number: 12),
          ];
    return ProcessResult(0, 0, jsonEncode(body), '');
  }
  return ProcessResult(0, 0, '[]', '');
};
