import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/repo_health/repo_health_collector.dart';
import 'package:dotfiles/src/repo_health/repo_health_stats.dart';
import 'package:test/test.dart';

final _now = DateTime.utc(2026, 12, 1);

Map<String, Object?> _pr(
  String author,
  String created, {
  String? merged,
  List<String> reviewers = const [],
}) => {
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
  group('percentile', () {
    test('median of odd and even lists', () {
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
      final stats = ReleaseStats.from([], now: _now, unreleasedCommits: 0);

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
  });

  group('IssueStats', () {
    test('reports intake, backlog age and time to close', () {
      final stats = IssueStats.from([
        {
          'author': {'login': 'reid'},
          'createdAt': '2026-11-01T00:00:00Z',
          'closedAt': '2026-11-03T00:00:00Z',
          'state': 'CLOSED',
        },
        {
          'author': {'login': 'user'},
          'createdAt': '2026-11-10T00:00:00Z',
          'closedAt': null,
          'state': 'OPEN',
        },
        {
          'author': {'login': 'reid'},
          'createdAt': '2026-09-10T00:00:00Z',
          'closedAt': null,
          'state': 'OPEN',
        },
      ], since: DateTime.utc(2026, 10, 1));

      expect(stats.opened, 2);
      expect(stats.openNow, 2);
      expect(stats.openByMonth, {'2026-09': 1, '2026-11': 1});
      expect(stats.medianDaysToClose, 2);
      expect(stats.authors, {'reid': 1, 'user': 1});
    });
  });

  group('CiStats', () {
    test('ignores unfinished runs and measures failures and duration', () {
      final stats = CiStats.from([
        {
          'conclusion': 'success',
          'createdAt': '2026-11-02T00:00:00Z',
          'updatedAt': '2026-11-02T00:10:00Z',
        },
        {
          'conclusion': 'failure',
          'createdAt': '2026-11-01T00:00:00Z',
          'updatedAt': '2026-11-01T00:20:00Z',
        },
        {'conclusion': '', 'createdAt': '2026-11-03T00:00:00Z'},
      ]);

      expect(stats.runs, 2);
      expect(stats.failures, 1);
      expect(stats.failureRate, 0.5);
      expect(stats.medianMinutes, 20);
    });
  });

  test('coverageGatePattern finds common threshold spellings', () {
    expect(coverageGatePattern.hasMatch('  min_coverage: 73'), isTrue);
    expect(coverageGatePattern.hasMatch('run: x --fail-under=80'), isTrue);
    expect(coverageGatePattern.hasMatch('run: dart test --coverage'), isFalse);
  });

  group('RepoHealthCollector', () {
    late Directory clone;
    late List<List<String>> calls;

    setUp(() {
      clone = Directory.systemTemp.createTempSync('repo_health_test');
      File('${clone.path}/.github/workflows/ci.yaml')
        ..createSync(recursive: true)
        ..writeAsStringSync(
          'jobs:\n  cov:\n    with:\n      min_coverage: 73\n',
        );
      calls = [];
    });

    tearDown(() => clone.deleteSync(recursive: true));

    Future<ProcessResult> fake(String exe, List<String> args) async {
      calls.add([exe, ...args]);
      String out;
      if (exe == 'git' && args.contains('for-each-ref')) {
        out = 'v0.1 2026-10-01T00:00:00Z\nv0.2 2026-11-01T00:00:00Z\n';
      } else if (exe == 'git') {
        out = '2026-11-11T00:00:00Z\n2026-11-20T00:00:00Z\n';
      } else if (args.first == 'pr') {
        out = jsonEncode([
          _pr(
            'agent',
            '2026-11-02T00:00:00Z',
            merged: '2026-11-03T00:00:00Z',
            reviewers: ['reid'],
          ),
        ]);
      } else {
        out = '[]';
      }
      return ProcessResult(0, 0, out, '');
    }

    test('collects every section with read-only list calls', () async {
      final report = await RepoHealthCollector(
        repo: 'o/r',
        clonePath: clone.path,
        runner: fake,
        now: _now,
      ).collect(windowDays: 90, workflow: 'ci.yaml');

      expect(report.releases.unreleasedCommits, 2);
      expect(report.releases.oldestUnreleasedDays, 20);
      expect(report.prs.reviewers, {'reid': 1});
      expect(report.coverageGates, [
        '.github/workflows/ci.yaml:4: min_coverage: 73',
      ]);
      final ghCalls = calls.where((c) => c.first == 'gh');
      expect(ghCalls.map((c) => c[2]), everyElement('list'));
      expect(
        ghCalls.firstWhere((c) => c[1] == 'run'),
        containsAllInOrder(['--workflow', 'ci.yaml']),
      );
      expect(
        jsonDecode(jsonEncode(report.toJson())),
        containsPair('repo', 'o/r'),
      );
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
  });
}
