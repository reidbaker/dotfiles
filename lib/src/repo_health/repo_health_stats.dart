/// Pure calculations behind `bin/repo_health.dart`.
///
/// Every function here takes already-fetched data (git tags, `gh --json`
/// output) and returns plain numbers, so the judgment in the
/// `repo-health-audit` skill starts from facts that tests pin down.
library;

import '../pr_triage/models/pr_item.dart' show kBotReviewerLogins;

/// A git tag and the date it was created. Annotated tags carry the tagging
/// date; lightweight tags carry their commit's date.
typedef DatedTag = ({String name, DateTime date});

/// Median of [values], or null when empty. For an even count this returns
/// the upper of the two middle values, so results stay whole numbers.
num? median(Iterable<num> values) => percentile(values, 0.5);

/// The value at index `round(p * (n - 1))` of the sorted [values], or null
/// when empty. [p] is in 0..1.
num? percentile(Iterable<num> values, double p) {
  final sorted = values.toList()..sort();
  if (sorted.isEmpty) return null;
  return sorted[(p * (sorted.length - 1)).round()];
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

const Set<String> _extraBotLogins = {'flutteractionsbot'};

/// Whether [login] is an automated account: a `[bot]` suffix, a GitHub App
/// (`app/...` in `gh --json` output), an autoroller or `-bot` account, or a
/// known bot login shared with `pr_triage`.
bool isBotLogin(String login) {
  final lower = login.toLowerCase();
  return lower.endsWith('[bot]') ||
      lower.startsWith('app/') ||
      lower.contains('autoroll') ||
      lower.endsWith('-bot') ||
      kBotReviewerLogins.contains(lower) ||
      _extraBotLogins.contains(lower);
}

DateTime? _date(Object? raw) =>
    raw is String && raw.isNotEmpty ? DateTime.tryParse(raw) : null;

String _login(Object? author) =>
    author is Map ? (author['login'] as String? ?? 'ghost') : 'ghost';

/// Whether a `gh --json` author object is a bot.
bool isBotAuthor(Object? author) =>
    (author is Map && author['is_bot'] == true) || isBotLogin(_login(author));

bool _createdSince(Map<String, Object?> item, DateTime since) {
  final created = _date(item['createdAt']);
  return created != null && !created.isBefore(since);
}

/// Release state from git tags: how long merged work waits to reach users.
///
/// Deliberately not a cadence target. A repo can release per PR, on demand,
/// or rarely; what matters is whether fixes sit unreleased.
final class ReleaseStats {
  /// Computes release state as of [now].
  ///
  /// [baseTag] is the latest tag reachable from HEAD; its date comes from
  /// [tags]. [oldestUnreleased] is the earliest commit date on the
  /// first-parent history since [baseTag], or null when nothing is
  /// unreleased.
  factory ReleaseStats.from(
    List<DatedTag> tags, {
    required DateTime now,
    required String? baseTag,
    required int unreleasedCommits,
    DateTime? oldestUnreleased,
  }) {
    final sorted = [...tags]..sort((a, b) => a.date.compareTo(b.date));
    final gaps = [
      for (var i = 1; i < sorted.length; i++)
        daysBetween(sorted[i - 1].date, sorted[i].date),
    ];
    final baseDate = [
      for (final t in tags)
        if (t.name == baseTag) t.date,
    ].firstOrNull;
    return ReleaseStats._(
      tagCount: sorted.length,
      lastTag: baseTag,
      daysSinceLast: baseDate == null ? null : daysBetween(baseDate, now),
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

  /// The latest tag reachable from HEAD, or null when there is none.
  final String? lastTag;

  /// Days since [lastTag]'s date.
  final int? daysSinceLast;

  /// Median days between consecutive tags. Context only, not a target.
  final num? medianGapDays;

  /// First-parent commits on the default branch since [lastTag]: merged
  /// changes not yet released.
  final int unreleasedCommits;

  /// Days the oldest unreleased change has waited to reach users.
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

/// Who writes and who reviews pull requests. Bots are kept out of human
/// author, reviewer, and review-share counts so auto-merged autorollers
/// neither inflate `merged_without_review` nor dilute `top_reviewer_share`.
final class PrStats {
  /// Computes authorship and review spread for PRs created on or after
  /// [since], from `gh pr list --json number,author,createdAt,mergedAt,reviews`.
  factory PrStats.from(
    List<Map<String, Object?>> prs, {
    required DateTime since,
  }) {
    final inWindow = [
      for (final pr in prs)
        if (_createdSince(pr, since)) pr,
    ];
    final merged = [
      for (final pr in inWindow)
        if (_date(pr['mergedAt']) != null) pr,
    ];
    final humanMerged = [
      for (final pr in merged)
        if (!isBotAuthor(pr['author'])) pr,
    ];
    final reviewers = [for (final pr in humanMerged) ...humanReviewersOf(pr)];
    final reviewerCounts = countBy(reviewers);
    return PrStats._(
      opened: inWindow.length,
      merged: merged.length,
      mergedWithoutReview: humanMerged
          .where((pr) => humanReviewersOf(pr).isEmpty)
          .length,
      botAuthored: inWindow.where((pr) => isBotAuthor(pr['author'])).length,
      authors: countBy([
        for (final pr in inWindow)
          if (!isBotAuthor(pr['author'])) _login(pr['author']),
      ]),
      reviewers: reviewerCounts,
      topReviewerShare: humanMerged.isEmpty || reviewerCounts.isEmpty
          ? null
          : reviewerCounts.values.first / humanMerged.length,
    );
  }

  const PrStats._({
    required this.opened,
    required this.merged,
    required this.mergedWithoutReview,
    required this.botAuthored,
    required this.authors,
    required this.reviewers,
    required this.topReviewerShare,
  });

  /// PRs created in the window.
  final int opened;

  /// Of those, how many merged.
  final int merged;

  /// Human-authored merged PRs with no human review other than their author's.
  final int mergedWithoutReview;

  /// PRs in the window opened by bots (dependency bumps and the like).
  final int botAuthored;

  /// PR count per human author login.
  final Map<String, int> authors;

  /// Human-authored merged-PR count per human reviewer login (each once per PR).
  final Map<String, int> reviewers;

  /// Share of human-authored merged PRs the busiest human reviewer reviewed:
  /// a bus-factor signal.
  final double? topReviewerShare;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'opened': opened,
    'merged': merged,
    'merged_without_review': mergedWithoutReview,
    'bot_authored': botAuthored,
    'authors': authors,
    'reviewers': reviewers,
    'top_reviewer_share': topReviewerShare,
  };
}

/// Logins of [pr]'s reviewers other than its author, without bots.
Set<String> humanReviewersOf(Map<String, Object?> pr) {
  final author = _login(pr['author']);
  final reviews = pr['reviews'];
  if (reviews is! List) return const {};
  return {
    for (final r in reviews)
      if (r is Map && !isBotLogin(_login(r['author']))) _login(r['author']),
  }..remove(author);
}

/// Issue intake and response.
final class IssueStats {
  /// Computes intake from [windowIssues] (issues created on or after
  /// [since], from `gh issue list --json author,createdAt,closedAt`) and the
  /// backlog from [openIssues] (`--state open --json createdAt`) and
  /// [openNow], the server-side open count.
  factory IssueStats.from(
    List<Map<String, Object?>> windowIssues, {
    required List<Map<String, Object?>> openIssues,
    required int openNow,
    required DateTime since,
  }) {
    final inWindow = [
      for (final i in windowIssues)
        if (_createdSince(i, since)) i,
    ];
    final closeDays = [
      for (final i in inWindow)
        if (_date(i['closedAt']) case final closed?)
          daysBetween(_date(i['createdAt'])!, closed),
    ];
    return IssueStats._(
      opened: inWindow.length,
      openNow: openNow,
      openByMonth: countBy([
        for (final i in openIssues)
          if (i['createdAt'] case final String c when c.length >= 7)
            c.substring(0, 7),
      ]),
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

  /// Issues open today, of any age, counted by GitHub search.
  final int openNow;

  /// Fetched open issues per creation month (`YYYY-MM`).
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

/// Run conclusions that count as failures.
const Set<String> kFailedConclusions = {
  'failure',
  'timed_out',
  'startup_failure',
};

/// Run conclusions that represent a completed pass or failure. Everything
/// else (`cancelled`, `skipped`, `neutral`, `action_required`, `stale`, or
/// empty) is left out so unapproved fork runs and skipped jobs don't skew
/// failure rates or durations.
bool _isScoredConclusion(String c) =>
    c == 'success' || kFailedConclusions.contains(c);

/// CI reliability and speed.
final class CiStats {
  /// Computes failure rate and duration from
  /// `gh run list --json conclusion,createdAt,updatedAt`. Only runs that
  /// passed or failed (including timeouts and startup failures) are counted.
  factory CiStats.from(List<Map<String, Object?>> runs) {
    final finished = [
      for (final r in runs)
        if (r['conclusion'] case final String c when _isScoredConclusion(c)) r,
    ];
    final failures = finished
        .where((r) => kFailedConclusions.contains(r['conclusion']))
        .length;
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

  /// Runs that failed, timed out or failed to start.
  final int failures;

  /// [failures] / [runs].
  final double? failureRate;

  /// Median wall-clock minutes per run, queue time included.
  final num? medianMinutes;

  /// Creation time of the oldest sampled run, so readers know the window.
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
