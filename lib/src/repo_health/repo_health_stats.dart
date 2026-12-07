/// Pure calculations behind `bin/repo_health.dart`.
///
/// Every function here takes already-fetched data (git tags, `gh --json`
/// output) and returns plain numbers, so the judgment in the
/// `repo-health-audit` skill starts from facts that tests pin down.
library;

/// A git tag and the date it was created.
typedef DatedTag = ({String name, DateTime date});

/// Median of [values], or null when empty. Values need not be sorted.
num? median(Iterable<num> values) => percentile(values, 0.5);

/// The [p]th percentile (0..1) of [values] by nearest rank, or null when
/// empty.
num? percentile(Iterable<num> values, double p) {
  final sorted = values.toList()..sort();
  if (sorted.isEmpty) return null;
  final index = (p * (sorted.length - 1)).round();
  return sorted[index];
}

/// Counts of [keys], largest first, ties broken by key.
Map<String, int> countBy(Iterable<String> keys) {
  final counts = <String, int>{};
  for (final k in keys) {
    counts[k] = (counts[k] ?? 0) + 1;
  }
  final entries = counts.entries.toList()
    ..sort((a, b) {
      final byCount = b.value.compareTo(a.value);
      return byCount != 0 ? byCount : a.key.compareTo(b.key);
    });
  return {for (final e in entries) e.key: e.value};
}

/// Whole days between [from] and [to].
int daysBetween(DateTime from, DateTime to) => to.difference(from).inDays;

DateTime? _date(Object? raw) =>
    raw is String && raw.isNotEmpty ? DateTime.tryParse(raw) : null;

String _login(Object? author) =>
    author is Map ? (author['login'] as String? ?? 'ghost') : 'ghost';

/// Release state from git tags: how long merged work waits to reach users.
///
/// Deliberately not a cadence target. A repo can release per PR, on demand,
/// or rarely; what matters is whether fixes sit unreleased.
final class ReleaseStats {
  /// Computes release state from [tags] (any order) as of [now].
  ///
  /// [oldestUnreleased] is the commit date of the first commit after the
  /// latest tag, or null when nothing is unreleased.
  factory ReleaseStats.from(
    List<DatedTag> tags, {
    required DateTime now,
    required int unreleasedCommits,
    DateTime? oldestUnreleased,
  }) {
    final sorted = [...tags]..sort((a, b) => a.date.compareTo(b.date));
    final gaps = [
      for (var i = 1; i < sorted.length; i++)
        daysBetween(sorted[i - 1].date, sorted[i].date),
    ];
    return ReleaseStats._(
      tagCount: sorted.length,
      lastTag: sorted.isEmpty ? null : sorted.last.name,
      daysSinceLast: sorted.isEmpty ? null : daysBetween(sorted.last.date, now),
      medianGapDays: median(gaps),
      unreleasedCommits: unreleasedCommits,
      oldestUnreleasedDays: oldestUnreleased == null
          ? null
          : daysBetween(oldestUnreleased, now),
    );
  }

  const ReleaseStats._({
    required this.tagCount,
    required this.lastTag,
    required this.daysSinceLast,
    required this.medianGapDays,
    required this.unreleasedCommits,
    required this.oldestUnreleasedDays,
  });

  /// Number of tags.
  final int tagCount;

  /// The most recent tag, or null when there are none.
  final String? lastTag;

  /// Days since [lastTag] was created.
  final int? daysSinceLast;

  /// Median days between consecutive tags. Context only, not a target.
  final num? medianGapDays;

  /// Commits on the default branch since [lastTag].
  final int unreleasedCommits;

  /// Days the oldest unreleased commit has waited to reach users.
  final int? oldestUnreleasedDays;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'tag_count': tagCount,
    'last_tag': lastTag,
    'days_since_last': daysSinceLast,
    'median_gap_days': medianGapDays,
    'unreleased_commits': unreleasedCommits,
    'oldest_unreleased_days': oldestUnreleasedDays,
  };
}

/// Who writes and who reviews pull requests.
final class PrStats {
  /// Computes authorship and review spread for PRs created on or after
  /// [since], from `gh pr list --json number,author,createdAt,mergedAt,reviews`.
  factory PrStats.from(
    List<Map<String, Object?>> prs, {
    required DateTime since,
  }) {
    final inWindow = [
      for (final pr in prs)
        if (!(_date(pr['createdAt'])?.isBefore(since) ?? true)) pr,
    ];
    final merged = [
      for (final pr in inWindow)
        if (_date(pr['mergedAt']) != null) pr,
    ];
    final reviewers = <String>[];
    var unreviewed = 0;
    for (final pr in merged) {
      final names = _reviewersOf(pr);
      if (names.isEmpty) unreviewed++;
      reviewers.addAll(names);
    }
    final reviewerCounts = countBy(reviewers);
    return PrStats._(
      opened: inWindow.length,
      merged: merged.length,
      mergedWithoutReview: unreviewed,
      authors: countBy(inWindow.map((pr) => _login(pr['author']))),
      reviewers: reviewerCounts,
      topReviewerShare: merged.isEmpty || reviewerCounts.isEmpty
          ? null
          : reviewerCounts.values.first / merged.length,
    );
  }

  const PrStats._({
    required this.opened,
    required this.merged,
    required this.mergedWithoutReview,
    required this.authors,
    required this.reviewers,
    required this.topReviewerShare,
  });

  /// PRs created in the window.
  final int opened;

  /// Of those, how many merged.
  final int merged;

  /// Merged PRs with no review from anyone but their author.
  final int mergedWithoutReview;

  /// PR count per author login.
  final Map<String, int> authors;

  /// Merged-PR count per reviewer login (each reviewer once per PR).
  final Map<String, int> reviewers;

  /// Share of merged PRs the busiest reviewer reviewed: a bus-factor signal.
  final double? topReviewerShare;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'opened': opened,
    'merged': merged,
    'merged_without_review': mergedWithoutReview,
    'authors': authors,
    'reviewers': reviewers,
    'top_reviewer_share': topReviewerShare,
  };
}

Set<String> _reviewersOf(Map<String, Object?> pr) {
  final author = _login(pr['author']);
  final reviews = pr['reviews'];
  if (reviews is! List) return const {};
  return {
    for (final r in reviews)
      if (r is Map) _login(r['author']),
  }..remove(author);
}

/// Issue intake and response.
final class IssueStats {
  /// Computes intake for issues created on or after [since] and the current
  /// open backlog, from
  /// `gh issue list --json number,author,createdAt,closedAt,state`.
  factory IssueStats.from(
    List<Map<String, Object?>> issues, {
    required DateTime since,
  }) {
    final inWindow = [
      for (final i in issues)
        if (!(_date(i['createdAt'])?.isBefore(since) ?? true)) i,
    ];
    final open = [
      for (final i in issues)
        if (i['state'] == 'OPEN') i,
    ];
    final closeDays = [
      for (final i in inWindow)
        if (_date(i['closedAt']) case final closed?)
          daysBetween(_date(i['createdAt'])!, closed),
    ];
    return IssueStats._(
      opened: inWindow.length,
      openNow: open.length,
      openByMonth: countBy(
        open.map(
          (i) => (i['createdAt'] as String? ?? '?').padRight(7).substring(0, 7),
        ),
      ),
      medianDaysToClose: median(closeDays),
      p90DaysToClose: percentile(closeDays, 0.9),
      authors: countBy(inWindow.map((i) => _login(i['author']))),
    );
  }

  const IssueStats._({
    required this.opened,
    required this.openNow,
    required this.openByMonth,
    required this.medianDaysToClose,
    required this.p90DaysToClose,
    required this.authors,
  });

  /// Issues created in the window.
  final int opened;

  /// Issues open today, of any age.
  final int openNow;

  /// Open issues per creation month (`YYYY-MM`).
  final Map<String, int> openByMonth;

  /// Median days from creation to close, for issues created in the window.
  final num? medianDaysToClose;

  /// 90th-percentile days to close.
  final num? p90DaysToClose;

  /// Issue count per author login: who files issues, maintainers or users.
  final Map<String, int> authors;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'opened': opened,
    'open_now': openNow,
    'open_by_month': openByMonth,
    'median_days_to_close': medianDaysToClose,
    'p90_days_to_close': p90DaysToClose,
    'authors': authors,
  };
}

/// CI reliability and speed.
final class CiStats {
  /// Computes failure rate and duration from
  /// `gh run list --json conclusion,createdAt,updatedAt`.
  factory CiStats.from(List<Map<String, Object?>> runs) {
    final finished = [
      for (final r in runs)
        if (r['conclusion'] case final String c when c.isNotEmpty) r,
    ];
    final failures = finished.where((r) => r['conclusion'] == 'failure').length;
    final minutes = [
      for (final r in finished)
        if ((_date(r['createdAt']), _date(r['updatedAt'])) case (
          final start?,
          final end?,
        ))
          end.difference(start).inMinutes,
    ];
    return CiStats._(
      runs: finished.length,
      failures: failures,
      failureRate: finished.isEmpty ? null : failures / finished.length,
      medianMinutes: median(minutes),
      oldestRun: runs.isEmpty ? null : runs.last['createdAt'] as String?,
    );
  }

  const CiStats._({
    required this.runs,
    required this.failures,
    required this.failureRate,
    required this.medianMinutes,
    required this.oldestRun,
  });

  /// Finished runs sampled.
  final int runs;

  /// Runs that concluded `failure`.
  final int failures;

  /// [failures] / [runs].
  final double? failureRate;

  /// Median wall-clock minutes per run.
  final num? medianMinutes;

  /// Creation time of the oldest sampled run, so readers know the window
  /// (`gh run list` caps how far back it reaches).
  final String? oldestRun;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'runs': runs,
    'failures': failures,
    'failure_rate': failureRate,
    'median_minutes': medianMinutes,
    'oldest_run': oldestRun,
  };
}

/// Matches workflow lines that set a coverage threshold, such as
/// `min_coverage: 73` or `--fail-under=80`.
final RegExp coverageGatePattern = RegExp(
  r'(min_coverage|fail[-_]under|coverage[-_]threshold|minimum[-_]coverage)'
  r'\W*[:=]?\s*\d+',
  caseSensitive: false,
);
