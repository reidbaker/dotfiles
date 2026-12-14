import 'dart:convert';
import 'dart:io';

import '../github_cli.dart'
    show flattenSlurpedPages, ghGraphql, ghJson, nextPageCursor;
import '../github_names.dart' show isBotAccount, isFullSha, loginOf;
import '../process_runner.dart';
import 'github_fetcher.dart' show PrSpec;
import 'models/triage_config.dart'
    show
        kDefaultMaxBaseCommitAgeDays,
        maxBaseCommitAgeDaysForRef,
        staleBaseCommitWarning;

/// A commit that an `adversarial-review` pass covered, as logged in the
/// review log.
class ReviewedSha {
  const ReviewedSha(this.repo, this.sha);

  /// `owner/name`, lowercase.
  final String repo;

  /// Lowercase hex commit SHA, 7 to 40 characters.
  final String sha;
}

final RegExp _shaPattern = RegExp(r'^[0-9a-f]{7,40}$');

/// Reads `adversarial-review` entries from the text of `review-log.jsonl`.
///
/// Each line is one JSON object. Lines that are blank, not JSON, not a
/// `review` event, from another skill, or without a valid SHA are skipped.
/// The SHA comes from `reviewed_sha`, or from `sha` in older entries.
List<ReviewedSha> parseReviewLog(String text) {
  final out = <ReviewedSha>[];
  for (final line in const LineSplitter().convert(text)) {
    final entry = _decodeLine(line);
    if (entry == null) continue;
    if (entry['event'] != 'review') continue;
    if (entry['skill'] != 'adversarial-review') continue;
    final repo = entry['repo'];
    final sha = entry['reviewed_sha'] ?? entry['sha'];
    if (repo is! String || sha is! String) continue;
    final lowerSha = sha.trim().toLowerCase();
    if (!_shaPattern.hasMatch(lowerSha)) continue;
    out.add(ReviewedSha(repo.trim().toLowerCase(), lowerSha));
  }
  return out;
}

Map<String, dynamic>? _decodeLine(String line) {
  if (line.trim().isEmpty) return null;
  try {
    final value = jsonDecode(line);
    return value is Map<String, dynamic> ? value : null;
  } on FormatException {
    return null;
  }
}

/// One commit on a pull request.
class PrCommit {
  const PrCommit({required this.sha, required this.parents});

  final String sha;
  final List<String> parents;

  /// A merge commit brings in another branch, usually the base branch. It is
  /// not counted as code that needs review. This also skips conflict fixes
  /// made in a merge; review those by hand.
  bool get isMerge => parents.length > 1;
}

/// One comment in a review thread.
class ThreadComment {
  const ThreadComment({
    required this.author,
    required this.isBot,
    required this.url,
    this.body = '',
  });

  final String author;
  final bool isBot;
  final String url;

  /// The comment text, as written in Markdown.
  final String body;

  /// The start of [body] on one line, so a reader can judge the comment
  /// without opening it. Lines quoted with `>` outside code fences are
  /// dropped when the comment has text of its own.
  String get excerpt {
    final own = _withoutQuotes(body).trim();
    final text = (own.isEmpty ? body : own).replaceAll(_whitespace, ' ').trim();
    if (text.length <= _excerptLength) return text;
    var end = _excerptLength - 1;
    // Don't split a surrogate pair, such as an emoji.
    if (_isHighSurrogate(text.codeUnitAt(end - 1))) end--;
    return '${text.substring(0, end)}…';
  }
}

const int _excerptLength = 100;
final RegExp _whitespace = RegExp(r'\s+');
final RegExp _fence = RegExp(r'^ {0,3}(`{3,}|~{3,})');
// Four or more spaces make an indented code block, not a quote.
final RegExp _quote = RegExp(r'^ {0,3}>');

bool _isHighSurrogate(int codeUnit) => codeUnit >= 0xD800 && codeUnit <= 0xDBFF;

/// [markdown] without its `>` quoted lines, keeping lines in code fences.
String _withoutQuotes(String markdown) {
  String? openFence;
  final kept = <String>[];
  for (final line in const LineSplitter().convert(markdown)) {
    final fence = _fence.firstMatch(line)?.group(1);
    if (openFence == null) {
      openFence = fence;
    } else if (fence != null && _closes(fence, openFence)) {
      openFence = null;
      kept.add(line);
      continue;
    }
    if (openFence != null || !_quote.hasMatch(line)) kept.add(line);
  }
  return kept.join('\n');
}

/// Whether [fence] closes a code block opened with [open]: the same
/// character, at least as many times.
bool _closes(String fence, String open) =>
    fence[0] == open[0] && fence.length >= open.length;

/// One inline review thread.
class ReviewThread {
  const ReviewThread({required this.resolved, required this.comments});

  final bool resolved;
  final List<ThreadComment> comments;
}

/// The latest approving or change-requesting review of one reviewer, from
/// GitHub's `latestOpinionatedReviews`. A later plain comment does not
/// replace it, unlike in `latestReviews`.
class ReviewState {
  const ReviewState({
    required this.author,
    required this.isBot,
    required this.state,
  });

  final String author;
  final bool isBot;
  final String state;
}

/// What `--ready` needs to know about one pull request.
class PrSnapshot {
  const PrSnapshot({
    required this.author,
    required this.headSha,
    required this.commits,
    required this.threads,
    this.opinionatedReviews = const [],
    this.baseRefName,
    this.baseCommitDate,
  });

  final String author;
  final String headSha;

  /// Every commit on the PR, as listed by GitHub.
  final List<PrCommit> commits;
  final List<ReviewThread> threads;
  final List<ReviewState> opinionatedReviews;

  /// Target branch name (e.g. `master`), used to match staleness thresholds.
  final String? baseRefName;

  /// Author date of the PR's base commit (`baseRefOid` / REST `base.sha`).
  final DateTime? baseCommitDate;
}

/// The GitHub REST API lists at most this many commits for a pull request.
const int maxListedCommits = 250;

/// The non-merge commits on [pr] that no logged review covers.
///
/// A review of commit R covers R and every ancestor of R on the PR. Ancestry
/// comes from the parent links GitHub returns for the PR's commits, so no
/// local clone is needed. Returns null when no logged SHA matches any commit
/// on the PR. A logged SHA may be a prefix of the full SHA.
List<PrCommit>? unreviewedCommits(PrSnapshot pr, Iterable<String> loggedShas) {
  final bySha = {for (final c in pr.commits) c.sha.toLowerCase(): c};
  final reviewed = [
    for (final sha in bySha.keys)
      if (loggedShas.any(sha.startsWith)) sha,
  ];
  if (reviewed.isEmpty) return null;
  final covered = <String>{};
  final pending = [...reviewed];
  while (pending.isNotEmpty) {
    final sha = pending.removeLast();
    final commit = bySha[sha];
    if (commit == null || !covered.add(sha)) continue;
    pending.addAll(commit.parents.map((p) => p.toLowerCase()));
  }
  return [
    for (final c in pr.commits)
      if (!c.isMerge && !covered.contains(c.sha.toLowerCase())) c,
  ];
}

/// The logins whose replies answer a thread: [answerers] when given,
/// otherwise the PR author. Lowercase.
Set<String> _answering(PrSnapshot pr, Set<String> answerers) => {
  for (final a in answerers.isEmpty ? {pr.author} : answerers) a.toLowerCase(),
};

/// The last human comment of each unresolved thread that still waits for an
/// answer.
///
/// A thread waits when its last non-bot comment is by someone other than the
/// answerers (see [_answering]). Only an answerer's reply or resolving the
/// thread settles it. Whether a human's comment leaves work, and whether a
/// push addressed it, is for the calling agent to judge, so a comment from
/// anyone else, including the human the agents work for, waits. Threads with
/// only bot comments are skipped.
List<ThreadComment> unansweredThreads(PrSnapshot pr, Set<String> answerers) {
  final answering = _answering(pr, answerers);
  final out = <ThreadComment>[];
  for (final thread in pr.threads) {
    if (thread.resolved) continue;
    final humans = thread.comments.where((c) => !c.isBot);
    if (humans.isEmpty) continue;
    if (answering.contains(humans.last.author.toLowerCase())) continue;
    out.add(humans.last);
  }
  return out;
}

/// The human reviewers, other than the answerers, whose latest review
/// requests changes.
List<String> _changesRequestedBy(PrSnapshot pr, Set<String> answerers) {
  final answering = _answering(pr, answerers);
  return [
    for (final r in pr.opinionatedReviews)
      if (r.state == 'CHANGES_REQUESTED' &&
          !r.isBot &&
          !answering.contains(r.author.toLowerCase()))
        r.author,
  ];
}

/// The result of `--ready` for one pull request.
class ReadyVerdict {
  const ReadyVerdict(
    this.spec,
    this.reasons, {
    this.waiting = const [],
    this.warnings = const [],
  });

  final PrSpec spec;

  /// Why the PR is not ready. Empty when it is ready.
  final List<String> reasons;

  /// The last comment of each thread that waits for an answer.
  final List<ThreadComment> waiting;

  /// Non-blocking warnings (such as a stale base commit that auto-submit will
  /// reject) printed under the verdict line without changing [ready].
  final List<String> warnings;

  bool get ready => reasons.isEmpty;

  /// `READY <pr>` or `NOT READY <pr>: <reasons>`.
  String get line =>
      ready ? 'READY $spec' : 'NOT READY $spec: ${reasons.join('; ')}';

  /// [line], then one line per waiting thread with who spoke last and what
  /// they said, then what the agent does about those threads, then any
  /// non-blocking warnings.
  String get report => [
    line,
    for (final c in waiting) '  - ${c.author} at ${c.url}: "${c.excerpt}"',
    if (waiting.isNotEmpty) '  $_waitingAdvice',
    for (final w in warnings) '  WARNING: $w',
  ].join('\n');
}

/// Tells the agent how to answer a waiting thread, within the PR comment
/// reply rules.
const String _waitingAdvice =
    'Judge each thread and push any fix it needs. Then, when the user you '
    'work for spoke last, reply in the thread with the fix SHA, or say that '
    'no change is needed. When another human spoke last, draft the reply for '
    'the user to post; that thread waits until it is resolved.';

/// Decides whether [pr] is ready, given every review in the log.
ReadyVerdict judgeReadiness(
  PrSpec spec,
  PrSnapshot pr,
  List<ReviewedSha> log, {
  Set<String> answerers = const {},
  Map<String, int> maxBaseCommitAgeDays = kDefaultMaxBaseCommitAgeDays,
  DateTime? now,
}) {
  final reasons = <String>[];
  final reviewReason = _reviewReason(spec, pr, log);
  if (reviewReason != null) reasons.add(reviewReason);
  final waiting = unansweredThreads(pr, answerers);
  if (waiting.isNotEmpty) {
    final noun = waiting.length == 1 ? 'thread ends' : 'threads end';
    reasons.add(
      '${waiting.length} open review $noun with a comment from someone '
      'other than the answerers',
    );
  }
  final blockers = _changesRequestedBy(pr, answerers);
  if (blockers.isNotEmpty) {
    reasons.add('changes requested by ${_listSome(blockers)}');
  }
  final staleWarning = staleBaseCommitWarning(
    repo: spec.repo,
    baseRefName: pr.baseRefName,
    baseCommitDate: pr.baseCommitDate,
    limits: maxBaseCommitAgeDays,
    now: now ?? DateTime.now(),
  );
  return ReadyVerdict(
    spec,
    reasons,
    waiting: waiting,
    warnings: [?staleWarning],
  );
}

String? _reviewReason(PrSpec spec, PrSnapshot pr, List<ReviewedSha> log) {
  if (pr.commits.length >= maxListedCommits) {
    return 'PR has $maxListedCommits or more commits, more than GitHub '
        'lists; check the review log by hand';
  }
  final head = pr.headSha.toLowerCase();
  if (head.isEmpty || !pr.commits.any((c) => c.sha.toLowerCase() == head)) {
    return 'head ${_short(pr.headSha)} is not in the commit list GitHub '
        'returned; run again';
  }
  final repo = spec.repo.toLowerCase();
  final shas = [
    for (final entry in log)
      if (entry.repo == repo) entry.sha,
  ];
  final missing = unreviewedCommits(pr, shas);
  if (missing == null) {
    return 'no adversarial-review entry in the review log for any commit '
        'on this PR (head ${_short(pr.headSha)})';
  }
  if (missing.isEmpty) return null;
  return 'commits no adversarial-review entry covers: '
      '${_listSome([for (final c in missing) _short(c.sha)])}';
}

String _short(String sha) => sha.length > 10 ? sha.substring(0, 10) : sha;

String _listSome(List<String> items, {int max = 5}) {
  if (items.length <= max) return items.join(', ');
  return '${items.take(max).join(', ')} and ${items.length - max} more';
}

/// Fetches pull request data for `--ready` with the `gh` CLI.
class ReadyChecker {
  ReadyChecker({ProcessRunner? runner, this.clock})
    : _runner = runner ?? Process.run;

  final ProcessRunner _runner;
  final DateTime Function()? clock;

  /// Fetches [spec] and judges it. A fetch failure is a not-ready verdict.
  Future<ReadyVerdict> check(
    PrSpec spec,
    List<ReviewedSha> log, {
    Set<String> answerers = const {},
    Map<String, int> maxBaseCommitAgeDays = kDefaultMaxBaseCommitAgeDays,
  }) async {
    final PrSnapshot pr;
    try {
      pr = await fetch(spec, maxBaseCommitAgeDays: maxBaseCommitAgeDays);
    } on Object catch (e) {
      return ReadyVerdict(spec, ['fetch or parse failed: $e']);
    }
    return judgeReadiness(
      spec,
      pr,
      log,
      answerers: answerers,
      maxBaseCommitAgeDays: maxBaseCommitAgeDays,
      now: clock?.call(),
    );
  }

  /// Reads the commits (REST) and review threads (GraphQL) of [spec], plus the
  /// base commit's author date when [maxBaseCommitAgeDays] configures a limit
  /// for `(spec.repo, baseRefName)`.
  Future<PrSnapshot> fetch(
    PrSpec spec, {
    Map<String, int> maxBaseCommitAgeDays = kDefaultMaxBaseCommitAgeDays,
  }) async {
    final commitPages = await ghJson(_runner, [
      'api',
      'repos/${spec.repo}/pulls/${spec.number}/commits',
      '--paginate',
      '--slurp',
    ]);
    final commits = _parseCommitPages(commitPages);
    final first = parseThreadPage(await _threadPage(spec, null));
    final threads = [...first.threads];
    var cursor = first.nextCursor;
    while (cursor != null) {
      final page = parseThreadPage(await _threadPage(spec, cursor));
      threads.addAll(page.threads);
      cursor = page.nextCursor;
    }
    final baseCommitDate = await _maybeFetchBaseCommitDate(
      spec,
      first.baseRefName,
      first.baseRefOid,
      maxBaseCommitAgeDays,
    );
    return PrSnapshot(
      author: first.author ?? '',
      headSha: first.headSha ?? '',
      commits: commits,
      threads: threads,
      opinionatedReviews: first.opinionatedReviews,
      baseRefName: first.baseRefName,
      baseCommitDate: baseCommitDate,
    );
  }

  Future<DateTime?> _maybeFetchBaseCommitDate(
    PrSpec spec,
    String? baseRefName,
    String? baseRefOid,
    Map<String, int> maxBaseCommitAgeDays,
  ) async {
    final oid = baseRefOid?.toLowerCase();
    if (oid == null || !isFullSha(oid)) return null;
    if (maxBaseCommitAgeDaysForRef(
          maxBaseCommitAgeDays,
          spec.repo,
          baseRefName,
        ) ==
        null) {
      return null;
    }
    final [owner, name] = spec.repo.split('/');
    try {
      final data = await ghGraphql(
        _runner,
        _baseCommitDateQuery,
        variables: {'owner': owner, 'name': name, 'oid': oid},
      );
      final payload = data['data'];
      final repo = payload is Map ? payload['repository'] : null;
      final object = repo is Map ? repo['object'] : null;
      final raw = object is Map ? object['authoredDate']?.toString() : null;
      return raw != null ? DateTime.tryParse(raw) : null;
    } on Exception catch (_) {
      return null;
    }
  }

  Future<Object?> _threadPage(PrSpec spec, String? cursor) {
    final [owner, name] = spec.repo.split('/');
    return ghGraphql(
      _runner,
      _threadsQuery,
      variables: {
        'owner': owner,
        'name': name,
        'number': spec.number,
        'cursor': ?cursor,
      },
    );
  }

  static const String _threadsQuery = r'''
query($owner: String!, $name: String!, $number: Int!, $cursor: String) {
  repository(owner: $owner, name: $name) {
    pullRequest(number: $number) {
      author { login }
      headRefOid
      baseRefName
      baseRefOid
      latestOpinionatedReviews(first: 100) {
        nodes { state author { login __typename } }
      }
      reviewThreads(first: 100, after: $cursor) {
        pageInfo { hasNextPage endCursor }
        nodes {
          isResolved
          comments(last: 100) {
            nodes { author { login __typename } body url }
          }
        }
      }
    }
  }
}''';

  static const String _baseCommitDateQuery = r'''
query($owner: String!, $name: String!, $oid: GitObjectID!) {
  repository(owner: $owner, name: $name) {
    object(oid: $oid) {
      ... on Commit { authoredDate }
    }
  }
}''';
}

/// Parses `gh api repos/<o>/<r>/pulls/<n>/commits --paginate --slurp`
/// output, which wraps each page in an outer array.
List<PrCommit> _parseCommitPages(Object? pages) => [
  for (final row in flattenSlurpedPages(pages))
    PrCommit(
      sha: row['sha'] as String,
      parents: [for (final p in row['parents'] as List) p['sha'] as String],
    ),
];

/// One page of the review-thread GraphQL query.
typedef ThreadPage = ({
  String? author,
  String? headSha,
  String? baseRefName,
  String? baseRefOid,
  List<ReviewState> opinionatedReviews,
  List<ReviewThread> threads,
  String? nextCursor,
});

/// Parses one page of the review-thread GraphQL query.
ThreadPage parseThreadPage(Object? data) {
  if (data case {'errors': final List errors} when errors.isNotEmpty) {
    throw FormatException('GraphQL errors: $errors');
  }
  final pr = (data as Map)['data']?['repository']?['pullRequest'];
  if (pr is! Map) throw const FormatException('missing pullRequest');
  final conn = pr['reviewThreads'] as Map;
  return (
    author: pr['author']?['login'] as String?,
    headSha: pr['headRefOid'] as String?,
    baseRefName: pr['baseRefName'] as String?,
    baseRefOid: pr['baseRefOid'] as String?,
    opinionatedReviews: [
      for (final r
          in (pr['latestOpinionatedReviews']?['nodes'] as List?) ?? const [])
        _parseReview(r as Map),
    ],
    threads: [for (final t in conn['nodes'] as List) _parseThread(t as Map)],
    nextCursor: nextPageCursor(conn['pageInfo']),
  );
}

ReviewThread _parseThread(Map t) => ReviewThread(
  resolved: t['isResolved'] == true,
  comments: [
    for (final c in (t['comments']?['nodes'] as List?) ?? const [])
      _parseComment(c as Map),
  ],
);

ThreadComment _parseComment(Map c) {
  final (login, isBot) = _parseAuthor(c['author']);
  return ThreadComment(
    author: login,
    isBot: isBot,
    url: c['url'] as String? ?? '',
    body: c['body'] as String? ?? '',
  );
}

ReviewState _parseReview(Map r) {
  final (login, isBot) = _parseAuthor(r['author']);
  return ReviewState(author: login, isBot: isBot, state: r['state'] as String);
}

(String, bool) _parseAuthor(Object? user) {
  final login = loginOf(user);
  final typeName = user is Map ? user['__typename'] as String? : null;
  return (login, isBotAccount(login, typeName));
}
