import 'dart:convert';
import 'dart:io';

import '../github_cli.dart' show ghGraphql;
import '../github_names.dart' show isFullSha, isPrNumber, isRepoName;
import '../process_runner.dart';
import 'models/pr_item.dart';
import 'models/triage_config.dart';

/// Identifies a single pull request by repository (`owner/name`) and number.
class PrSpec {
  const PrSpec(this.repo, this.number);

  static final RegExp _pattern = RegExp(
    r'^(?:https?://github\.com/)?([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)(?:#|/pull/)(\d+)(?:[/?#].*)?$',
  );

  /// Parses `owner/name#123` or `https://github.com/owner/name/pull/123`.
  factory PrSpec.parse(String raw) {
    final spec = _tryParse(raw.trim());
    if (spec == null) {
      throw FormatException(
        'Expected owner/name#number or a GitHub PR URL, got "$raw".',
      );
    }
    return spec;
  }

  static PrSpec? _tryParse(String trimmed) {
    final match = _pattern.firstMatch(trimmed);
    if (match == null) return null;
    final repo = match.group(1)!;
    final number = match.group(2)!;
    if (!isRepoName(repo) || !isPrNumber(number)) return null;
    return PrSpec(repo, int.parse(number));
  }

  final String repo;
  final int number;

  @override
  String toString() => '$repo#$number';
}

/// Result of a PR search, including whether GitHub had more results than the
/// configured page size allowed us to read.
class PrSearchResult {
  const PrSearchResult({required this.items, this.truncated = false});

  final List<PrItem> items;

  /// True when GitHub reported more matches than were returned, so the caller
  /// can say "showing 50 of 137" instead of silently dropping the remainder.
  final bool truncated;
}

class GitHubPrFetcher {
  GitHubPrFetcher({ProcessRunner? runner}) : _runner = runner ?? Process.run;

  final ProcessRunner _runner;

  /// Fetches the authenticated GitHub username.
  Future<String?> getCurrentUser() async {
    try {
      final res = await _runner('gh', ['api', 'user', '--jq', '.login']);
      if (res.exitCode == 0) {
        return (res.stdout as String).trim();
      }
    } catch (_) {
      // Ignore and fallback
    }
    return null;
  }

  /// Fetches open PRs authored by any of the accounts in [authors].
  ///
  /// GitHub's search syntax treats whitespace between qualifiers as `AND` and
  /// supports no grouping, so `author:a author:b` matches nothing. Each
  /// account therefore gets its own query and the results are merged here.
  Future<PrSearchResult> fetchAuthored({
    required List<String> authors,
    int limit = 50,
  }) async {
    if (authors.isEmpty) return const PrSearchResult(items: []);
    final results = await Future.wait([
      for (final author in authors)
        _searchPrsViaGraphQL('is:pr is:open author:$author', limit: limit),
    ]);
    return _merge(results);
  }

  /// Fetches open PRs requesting review from any of the accounts in
  /// [reviewers], optionally including PRs assigned to them.
  Future<PrSearchResult> fetchReviewQueue({
    required List<String> reviewers,
    int limit = 50,
    bool includeAssignee = false,
  }) async {
    if (reviewers.isEmpty) return const PrSearchResult(items: []);
    final queries = <String>[
      for (final reviewer in reviewers)
        'is:pr is:open review-requested:$reviewer',
      if (includeAssignee)
        for (final reviewer in reviewers) 'is:pr is:open assignee:$reviewer',
    ];
    final results = await Future.wait([
      for (final query in queries) _searchPrsViaGraphQL(query, limit: limit),
    ]);
    return _merge(results);
  }

  /// Fetches the specific pull requests in [specs].
  Future<List<PrItem>> fetchSpecificPrs(List<PrSpec> specs) async {
    if (specs.isEmpty) return const [];
    final results = await Future.wait([
      for (final spec in specs) _fetchSinglePr(spec),
    ]);
    return [for (final item in results) ?item];
  }

  Future<PrItem?> _fetchSinglePr(PrSpec spec) async {
    final result = await _searchPrsViaGraphQL(
      'repo:${spec.repo} is:pr ${spec.number}',
      limit: 10,
    );
    for (final item in result.items) {
      if (item.number == spec.number &&
          item.repo.toLowerCase() == spec.repo.toLowerCase()) {
        return item;
      }
    }
    return null;
  }

  /// Re-reads `mergeable` for PRs whose first read returned `UNKNOWN`.
  ///
  /// GitHub computes mergeability lazily: the first request enqueues a
  /// background job and returns `UNKNOWN`. Roughly a third of a typical run
  /// comes back unknown, which previously disqualified those PRs from the
  /// "ready to merge" and "draft ready for review" tiers entirely.
  Future<List<PrItem>> refreshUnknownMergeable(
    List<PrItem> items, {
    Duration delay = const Duration(seconds: 2),
  }) async {
    final pending = items.where((i) => i.mergeable == 'UNKNOWN').toList();
    if (pending.isEmpty) return items;

    await Future<void>.delayed(delay);

    final resolved = <String, String>{};
    // Batch in groups to stay well inside GraphQL node limits.
    for (var start = 0; start < pending.length; start += 25) {
      final batch = pending.skip(start).take(25).toList();
      resolved.addAll(await _queryMergeable(batch));
    }
    if (resolved.isEmpty) return items;

    return [
      for (final item in items)
        if (resolved['${item.repo}#${item.number}'] case final String state)
          item.withMergeable(state)
        else
          item,
    ];
  }

  Future<Map<String, String>> _queryMergeable(List<PrItem> batch) async {
    final fields = <String>[];
    for (var i = 0; i < batch.length; i++) {
      final pr = batch[i];
      final parts = pr.repo.split('/');
      if (parts.length != 2) continue;
      fields.add(
        'p$i: repository(owner: "${parts[0]}", name: "${parts[1]}") '
        '{ pullRequest(number: ${pr.number}) { mergeable } }',
      );
    }
    if (fields.isEmpty) return const {};

    try {
      final data = await ghGraphql(_runner, '{${fields.join(' ')}}');
      final payload = data['data'];
      if (payload is! Map) return const {};

      final out = <String, String>{};
      for (var i = 0; i < batch.length; i++) {
        final state = payload['p$i']?['pullRequest']?['mergeable']?.toString();
        if (state != null && state != 'UNKNOWN') {
          out['${batch[i].repo}#${batch[i].number}'] = state.toUpperCase();
        }
      }
      return out;
    } catch (_) {
      return const {};
    }
  }

  /// Resolves [PrItem.baseCommitDate] (the base commit's author date) for PRs
  /// whose `(repo, baseRefName)` matches [maxBaseCommitAgeDays].
  ///
  /// GitHub's GraphQL `PullRequest` type exposes `baseRefOid` (identical to
  /// REST `base.sha`, which `flutter/cocoon`'s `BaseCommitDateAllowed` checks),
  /// but does not expose the base commit object directly (`baseRef.target` is
  /// the current branch tip, not the PR's base commit). Lookups are
  /// deduplicated and batched in groups of 25; errors degrade gracefully so a
  /// secondary lookup failure never breaks triage.
  Future<List<PrItem>> resolveBaseCommitDates(
    List<PrItem> items, {
    required Map<String, int> maxBaseCommitAgeDays,
  }) async {
    final targets = _collectBaseCommitTargets(items, maxBaseCommitAgeDays);
    if (targets.isEmpty) return items;

    final resolved = <String, DateTime>{};
    for (var start = 0; start < targets.length; start += 25) {
      final batch = targets.skip(start).take(25).toList();
      resolved.addAll(await _queryBaseCommitDates(batch));
    }
    if (resolved.isEmpty) return items;

    return [
      for (final item in items)
        if (_baseCommitKey(item) case final String key
            when resolved[key] != null)
          item.withBaseCommitDate(resolved[key]!)
        else
          item,
    ];
  }

  static List<({String repo, String oid, String key})>
  _collectBaseCommitTargets(
    List<PrItem> items,
    Map<String, int> maxBaseCommitAgeDays,
  ) {
    final seen = <String>{};
    final targets = <({String repo, String oid, String key})>[];
    for (final item in items) {
      if (item.baseCommitDate != null) continue;
      if (maxBaseCommitAgeDaysForRef(
            maxBaseCommitAgeDays,
            item.repo,
            item.baseRefName,
          ) ==
          null) {
        continue;
      }
      final key = _baseCommitKey(item);
      if (key == null || !seen.add(key)) continue;
      targets.add((
        repo: item.repo,
        oid: item.baseRefOid!.toLowerCase(),
        key: key,
      ));
    }
    return targets;
  }

  static String? _baseCommitKey(PrItem item) {
    final oid = item.baseRefOid?.toLowerCase();
    if (oid == null || !isFullSha(oid) || !isRepoName(item.repo)) return null;
    return '${item.repo.toLowerCase()}#$oid';
  }

  Future<Map<String, DateTime>> _queryBaseCommitDates(
    List<({String repo, String oid, String key})> batch,
  ) async {
    final byRepo = <String, List<({String repo, String oid, String key})>>{};
    for (final target in batch) {
      byRepo.putIfAbsent(target.repo.toLowerCase(), () => []).add(target);
    }
    final repoGroups = byRepo.values.toList();
    final query = _buildBaseCommitBatchQuery(repoGroups);
    try {
      final data = await ghGraphql(_runner, query);
      return _parseBaseCommitBatch(data['data'], repoGroups);
    } on Exception catch (_) {
      return const {};
    }
  }

  static String _buildBaseCommitBatchQuery(
    List<List<({String repo, String oid, String key})>> repoGroups,
  ) {
    final repoFields = <String>[];
    for (var r = 0; r < repoGroups.length; r++) {
      final group = repoGroups[r];
      final parts = group.first.repo.split('/');
      final commitFields = [
        for (var c = 0; c < group.length; c++)
          'c$c: object(oid: "${group[c].oid}") { ... on Commit { authoredDate } }',
      ].join(' ');
      repoFields.add(
        'r$r: repository(owner: "${parts[0]}", name: "${parts[1]}") '
        '{ $commitFields }',
      );
    }
    return '{${repoFields.join(' ')}}';
  }

  static Map<String, DateTime> _parseBaseCommitBatch(
    Object? payload,
    List<List<({String repo, String oid, String key})>> repoGroups,
  ) {
    if (payload is! Map) return const {};
    final out = <String, DateTime>{};
    for (var r = 0; r < repoGroups.length; r++) {
      final repoData = payload['r$r'];
      if (repoData is! Map) continue;
      final group = repoGroups[r];
      for (var c = 0; c < group.length; c++) {
        final parsed = _authoredDateOf(repoData['c$c']);
        if (parsed != null) out[group[c].key] = parsed;
      }
    }
    return out;
  }

  static DateTime? _authoredDateOf(Object? commit) {
    if (commit is! Map) return null;
    final raw = commit['authoredDate']?.toString();
    return raw != null ? DateTime.tryParse(raw) : null;
  }

  static PrSearchResult _merge(List<PrSearchResult> results) {
    final all = <PrItem>[];
    final seen = <String>{};
    var truncated = false;
    for (final result in results) {
      truncated = truncated || result.truncated;
      for (final pr in result.items) {
        if (seen.add('${pr.repo}#${pr.number}')) all.add(pr);
      }
    }
    return PrSearchResult(items: all, truncated: truncated);
  }

  Future<PrSearchResult> _searchPrsViaGraphQL(
    String searchQuery, {
    int limit = 50,
  }) async {
    final effectiveLimit = limit.clamp(1, kMaxSearchPageSize);
    final data = await _querySearchGraphQL(searchQuery, effectiveLimit);

    final search = data['data']?['search'];
    if (search is! Map) {
      throw FormatException(
        'Unexpected GraphQL response shape for "$searchQuery". '
        'Expected data.search, got: ${_preview(jsonEncode(data))}',
      );
    }
    final nodes = search['nodes'];
    if (nodes is! List) {
      throw FormatException(
        'Unexpected GraphQL response shape for "$searchQuery". '
        'Expected data.search.nodes to be a list, got: '
        '${_preview(jsonEncode(data))}',
      );
    }

    final prs = <PrItem>[];
    for (final node in nodes) {
      if (node is Map<String, dynamic> && node['number'] != null) {
        prs.add(PrItem.fromJson(_enrichGraphQLPrNode(node)));
      }
    }

    final issueCount = (search['issueCount'] as int?) ?? prs.length;
    return PrSearchResult(items: prs, truncated: issueCount > nodes.length);
  }

  Future<Map<String, dynamic>> _querySearchGraphQL(
    String searchQuery,
    int limit,
  ) async {
    try {
      return await ghGraphql(
        _runner,
        _searchQueryDocument,
        variables: {'searchQuery': searchQuery, 'limit': limit},
      );
    } on FormatException catch (e) {
      throw FormatException('${e.message} (query: "$searchQuery")');
    }
  }

  static String _preview(String raw) =>
      raw.length <= 200 ? raw : '${raw.substring(0, 200)}...';

  /// Flattens the nested review-thread and commit shapes into the flat keys
  /// [PrItem.fromJson] expects.
  static Map<String, dynamic> _enrichGraphQLPrNode(Map<String, dynamic> node) {
    final enriched = Map<String, dynamic>.from(node);

    final threads = _summarizeThreads(node['reviewThreads']);
    enriched['unresolvedReviewThreads'] = threads.unresolved;
    enriched['totalReviewThreads'] = threads.total;
    enriched['unresolvedThreadsExact'] = threads.exact;
    enriched['unresolvedThreadParticipants'] = threads.participants;

    enriched['headCommitDate'] = _firstMap(
      node['commits'],
    )?['commit']?['committedDate'];
    enriched['lastReviewRequestedAt'] = _lastMap(
      node['timelineItems'],
    )?['createdAt'];

    // `reviews` is selected for the full history; PrItem reads it as
    // allReviews. Without this, reviews hidden from latestReviews were lost.
    enriched['allReviews'] = node['reviews'];

    return enriched;
  }

  /// Counts unresolved review threads and reports whether the count is exact.
  ///
  /// When GitHub has more threads than the page we read, `unresolved` is only
  /// a lower bound, so `== 0` must not be read as "everything is resolved".
  ///
  /// `participants` holds the distinct comment authors of each unresolved
  /// thread. A thread with more comments than were read gets an empty list,
  /// so it is never mistaken for a thread involving only known accounts.
  static ({
    int unresolved,
    int total,
    bool exact,
    List<List<String>> participants,
  })
  _summarizeThreads(dynamic threads) {
    const none = <List<String>>[];
    if (threads is! Map) {
      return (unresolved: 0, total: 0, exact: true, participants: none);
    }

    final total = (threads['totalCount'] ?? 0) as int;
    final nodes = threads['nodes'];
    if (nodes is! List) {
      return (unresolved: 0, total: total, exact: true, participants: none);
    }

    var unresolved = 0;
    final participants = <List<String>>[];
    for (final thread in nodes) {
      if (thread is! Map || thread['isResolved'] != false) continue;
      unresolved++;
      participants.add(_threadAuthors(thread['comments']));
    }

    var exact = total <= nodes.length;
    if (threads['pageInfo'] case final Map pageInfo) {
      exact = exact && pageInfo['hasNextPage'] != true;
    }
    return (
      unresolved: unresolved,
      total: total,
      exact: exact,
      participants: participants,
    );
  }

  /// Distinct comment authors of one thread, or an empty list when the
  /// comments were not selected or were truncated.
  static List<String> _threadAuthors(dynamic comments) {
    if (comments is! Map) return const [];
    final nodes = comments['nodes'];
    if (nodes is! List || nodes.isEmpty) return const [];
    final count = comments['totalCount'];
    if (count is int && count > nodes.length) return const [];
    final authors = <String>{};
    for (final node in nodes) {
      final author = node is Map ? node['author'] : null;
      final login = author is Map ? author['login'] : null;
      // A deleted account has no author; treat the thread as unknown.
      if (login == null || login.toString().isEmpty) return const [];
      authors.add(login.toString());
    }
    return authors.toList();
  }

  static Map<dynamic, dynamic>? _firstMap(dynamic connection) {
    final nodes = connection is Map ? connection['nodes'] : null;
    if (nodes is! List || nodes.isEmpty) return null;
    return nodes.first is Map ? nodes.first as Map : null;
  }

  static Map<dynamic, dynamic>? _lastMap(dynamic connection) {
    final nodes = connection is Map ? connection['nodes'] : null;
    if (nodes is! List || nodes.isEmpty) return null;
    return nodes.last is Map ? nodes.last as Map : null;
  }

  /// Search document.
  ///
  /// Notable selections:
  /// - `reviews(last: 30)` because `latestReviews` omits a reviewer once a
  ///   re-review is requested from them, which is exactly the state we need
  ///   to detect.
  /// - `commits.committedDate` as the only trustworthy "new work exists"
  ///   signal; `updatedAt` moves on label edits and bot comments.
  /// - `timelineItems(REVIEW_REQUESTED_EVENT)` so "days waiting for review"
  ///   measures time since the request rather than time since any activity.
  /// - `contexts.totalCount` so "zero checks ran" is distinguishable from
  ///   "we failed to read the rollup".
  /// - Review bodies are deliberately not selected; nothing consumes them and
  ///   they dominated the output size.
  /// - `comments(last: 15)` bodies are selected so an explicit "@you, please
  ///   review" is visible. Only the parsed mentions and a short excerpt are
  ///   kept, so output size stays bounded.
  /// - Review-thread comment authors so a thread that only your own accounts
  ///   took part in is not reported as reviewer feedback to address.
  static const String _searchQueryDocument = r'''
query($searchQuery: String!, $limit: Int!) {
  search(query: $searchQuery, type: ISSUE, first: $limit) {
    issueCount
    nodes {
      ... on PullRequest {
        number
        title
        url
        isDraft
        mergeable
        reviewDecision
        baseRefName
        baseRefOid
        updatedAt
        createdAt
        repository { nameWithOwner }
        author { login }
        labels(first: 30) { nodes { name } }
        latestReviews(first: 20) {
          nodes { author { login } state submittedAt }
        }
        reviews(last: 30) {
          nodes { author { login } state submittedAt }
        }
        comments(last: 15) {
          nodes { author { login } body createdAt }
        }
        reviewRequests(first: 20) {
          nodes {
            requestedReviewer {
              __typename
              ... on User { login }
              ... on Team { slug }
            }
          }
        }
        assignees(first: 10) { nodes { login } }
        timelineItems(last: 1, itemTypes: [REVIEW_REQUESTED_EVENT]) {
          nodes { ... on ReviewRequestedEvent { createdAt } }
        }
        reviewThreads(first: 100) {
          totalCount
          pageInfo { hasNextPage }
          nodes {
            isResolved
            comments(first: 20) { totalCount nodes { author { login } } }
          }
        }
        commits(last: 1) {
          nodes {
            commit {
              committedDate
              statusCheckRollup {
                state
                contexts(first: 100) {
                  totalCount
                  nodes {
                    ... on CheckRun { name conclusion status }
                    ... on StatusContext { context state }
                  }
                }
              }
            }
          }
        }
      }
    }
  }
}
''';
}
