import 'package:file/file.dart';
import 'package:yaml/yaml.dart';

import '../../github_names.dart' show isRepoName;

/// Default labels that mean "CI cannot proceed until something external
/// resolves". Sourced from the actual label registries of `flutter/flutter`
/// and `flutter/packages`.
const List<String> _kDefaultCicdBlockedLabels = [
  'waiting for tree to go green',
  'waiting for code freeze',
  'waiting for tree status',
];

/// Default labels that mean "the ball is in the author's court".
const List<String> kDefaultWaitingLabels = [
  'waiting for author',
  'waiting for pr author',
  'waiting for response',
  'work in progress (do not review)',
];

/// Default labels that mean "the author has not signed the CLA".
///
/// Kept separate from [kDefaultWaitingLabels] because an unsigned CLA blocks
/// every downstream action, which is a stronger signal than a generic
/// "waiting on author" state.
const List<String> kDefaultClaMissingLabels = [
  'cla: no',
  'needs cla',
  'cla missing',
];

/// Default check-name substrings treated as infrastructure flakes.
const List<String> _kDefaultFlakyKeywords = [
  'flaky',
  'tree-status',
  'tree status',
  'mac_android',
  'flakiness',
];

/// Default check names that report the state of the repository or release
/// process rather than the pull request.
///
/// In `flutter/flutter` and `flutter/packages`, `tree-status` goes red when
/// master is broken and `Check Code Freeze` goes red during a freeze. Neither
/// says anything about the PR's own code, so neither counts as a PR CI
/// failure.
const List<String> kDefaultNonPrChecks = ['tree-status', 'Check Code Freeze'];

/// Repositories that gate presubmit CI behind an explicit trigger label,
/// mapped to the label that starts the run.
///
/// Scoped per repository on purpose: applying a global rule caused every
/// `dart-lang` PR to be told to add a `CICD` label that does not exist there.
const Map<String, String> _kDefaultPresubmitTriggers = {
  'flutter/flutter': 'CICD',
  'flutter/packages': 'CICD',
};

/// Default maximum base-commit age in calendar days before auto-submit rejects
/// a PR, keyed by `owner/repo/branch` (or `owner/repo` for all branches).
///
/// Mirrors `stale_pr_protection_in_days_for_base_refs` in
/// `flutter/.github/autosubmit/autosubmit.yml`.
const Map<String, int> kDefaultMaxBaseCommitAgeDays = {
  'flutter/flutter/main': 7,
  'flutter/flutter/master': 7,
  'flutter/cocoon/main': 30,
  'flutter/cocoon/master': 30,
};

/// Splits a `max_base_commit_age_days` key into lowercase `owner/repo` and an
/// optional exact branch name. Returns null for malformed keys.
(String repo, String? branch)? _splitBaseRefKey(String rawKey) {
  final key = rawKey.trim();
  final firstSlash = key.indexOf('/');
  if (firstSlash <= 0) return null;
  final secondSlash = key.indexOf('/', firstSlash + 1);
  if (secondSlash == -1) {
    return isRepoName(key) ? (key.toLowerCase(), null) : null;
  }
  final repo = key.substring(0, secondSlash);
  final branch = key.substring(secondSlash + 1);
  if (!isRepoName(repo) || branch.isEmpty) return null;
  return (repo.toLowerCase(), branch);
}

/// Returns the maximum allowed base-commit age in calendar days for [repo]
/// targeting [baseRef], or null when [limits] configures no threshold for it.
///
/// Matches an exact `owner/repo/branch` entry first ([repo] case-insensitively,
/// [baseRef] exactly), then falls back to a repo-wide `owner/repo` entry.
int? maxBaseCommitAgeDaysForRef(
  Map<String, int> limits,
  String repo,
  String? baseRef,
) {
  final repoLower = repo.trim().toLowerCase();
  final branch = (baseRef != null && baseRef.isNotEmpty) ? baseRef : null;
  int? repoFallback;
  for (final entry in limits.entries) {
    final parsed = _splitBaseRefKey(entry.key);
    if (parsed == null || parsed.$1 != repoLower) continue;
    if (branch != null && parsed.$2 == branch) return entry.value;
    if (parsed.$2 == null) repoFallback ??= entry.value;
  }
  return repoFallback;
}

/// Returns a human-readable warning when a PR's base commit has reached or
/// exceeded the configured age limit for [repo] and [baseRefName], or null when
/// fresh, unconfigured, or [baseCommitDate] is unknown.
///
/// Mirrors `flutter/cocoon`'s `BaseCommitDateAllowed`, which uses calendar days
/// (`Duration(days: maxDays)`) against the base commit's author date and
/// rejects commits at or beyond the boundary (`!date.isAfter(now - limit)`).
String? staleBaseCommitWarning({
  required String repo,
  required String? baseRefName,
  required DateTime? baseCommitDate,
  required Map<String, int> limits,
  required DateTime now,
}) {
  if (baseCommitDate == null) return null;
  final maxDays = maxBaseCommitAgeDaysForRef(limits, repo, baseRefName);
  if (maxDays == null || maxDays <= 0) return null;
  final age = now.toUtc().difference(baseCommitDate.toUtc());
  if (age < Duration(days: maxDays)) return null;
  final hasBranch = baseRefName != null && baseRefName.isNotEmpty;
  final target = hasBranch ? '$repo/$baseRefName' : repo;
  final mergeAdvice = hasBranch
      ? 'merge latest $baseRefName before auto-submit'
      : 'merge the latest base branch before auto-submit';
  return 'base commit is ${_daysLabel(age.inDays)} old '
      '(limit: ${_daysLabel(maxDays)} for $target); $mergeAdvice';
}

String _daysLabel(int days) => days == 1 ? '1 day' : '$days days';

/// GitHub's hard cap on the `search` connection's `first` argument.
/// Exceeding it returns `EXCESSIVE_PAGINATION` and fails the whole query.
const int kMaxSearchPageSize = 100;

/// Maximum size of [TriageConfig.teamMembers] serialized inline in
/// [TriageConfig.toJson] before omitting the raw list in favour of
/// `team_members_count` (org resolution can expand `team_orgs` to hundreds of
/// logins).
const int _kMaxInlineTeamMembers = 25;

/// A per-PR annotation that adjusts how a specific pull request is triaged.
class PrOverride {
  const PrOverride({this.demote = false, this.tier, this.action, this.note});

  /// Parses an override entry.
  ///
  /// A bare string is treated as a note only. Burying a PR requires an
  /// explicit `demote: true`, so a passing comment cannot silently drop a
  /// pull request to the bottom of the queue.
  factory PrOverride.fromYaml(dynamic value) {
    if (value is String) {
      return PrOverride(note: value);
    }
    if (value is Map) {
      final demote = value['demote'];
      if (demote != null && demote is! bool) {
        throw FormatException(
          'pr_overrides: "demote" must be true or false, got "$demote".',
        );
      }
      return PrOverride(
        demote: (demote as bool?) ?? false,
        tier: value['tier']?.toString(),
        action: value['action']?.toString(),
        note: (value['note'] ?? value['reason'])?.toString(),
      );
    }
    return const PrOverride();
  }

  /// Forces the PR to the lowest tier of its queue.
  final bool demote;

  /// Pins the PR to a named tier, e.g. `readyToMerge`. Takes precedence over
  /// [demote]. Must match a `MyWorkTier` or `ReviewQueueTier` enum name.
  final String? tier;

  /// Replaces the tier's default action prompt.
  final String? action;

  /// Free-form annotation surfaced as the classification reason.
  final String? note;

  /// True when this override changes placement rather than only annotating.
  bool get changesPlacement => demote || tier != null;

  Map<String, dynamic> toJson() => {
    'demote': demote,
    if (tier != null) 'tier': tier,
    if (action != null) 'action': action,
    if (note != null) 'note': note,
  };
}

/// Configuration for the PR triage skill.
class TriageConfig {
  const TriageConfig({
    required this.accounts,
    this.agentAccounts,
    this.teamMembers = const [],
    this.teamOrgs = const [],
    this.primaryOrgs = const ['flutter', 'dart-lang'],
    this.primaryRepos = const [],
    this.staleReviewBusinessDays = 3,
    this.flakyTestKeywords = _kDefaultFlakyKeywords,
    this.cicdBlockedLabels = _kDefaultCicdBlockedLabels,
    this.presubmitTriggers = _kDefaultPresubmitTriggers,
    this.waitingLabels = kDefaultWaitingLabels,
    this.claMissingLabels = kDefaultClaMissingLabels,
    this.holidays = const [],
    this.prOverrides = const {},
    this.queryLimit = 50,
    this.searchAssignee = false,
    this.crowdedReviewThreshold = 4,
    this.staleCoReviewerBusinessDays = 10,
    this.mentionWindowBusinessDays = 10,
    this.nonPrChecks = kDefaultNonPrChecks,
    this.maxBaseCommitAgeDays = kDefaultMaxBaseCommitAgeDays,
  });

  static List<String> _mergeAgentAccounts(
    List<String> accounts,
    List<String>? agentAccounts,
  ) {
    if (agentAccounts == null || agentAccounts.isEmpty) return accounts;
    final seen = {for (final a in accounts) a.toLowerCase()};
    final extra = [
      for (final a in agentAccounts)
        if (seen.add(a.toLowerCase())) a,
    ];
    return extra.isEmpty ? accounts : [...accounts, ...extra];
  }

  /// Factory that builds a default config around the current GitHub user.
  factory TriageConfig.defaultForUser(String username) {
    return TriageConfig(accounts: [username]);
  }

  /// Parses configuration from a YAML string.
  factory TriageConfig.fromYamlString(String content) {
    final doc = loadYaml(content);
    if (doc is! YamlMap) {
      throw const FormatException('Expected YAML map at root of config');
    }
    return TriageConfig.fromYamlMap(doc);
  }

  /// Parses configuration from a [YamlMap].
  factory TriageConfig.fromYamlMap(YamlMap map) {
    final accounts = _stringList(map, ['accounts']);
    final primaryOrgs = _stringList(map, ['primary_orgs', 'primaryOrgs']);
    final flaky = _stringList(map, [
      'flaky_test_keywords',
      'flakyTestKeywords',
    ]);
    final blocked = _stringList(map, [
      'cicd_blocked_labels',
      'cicdBlockedLabels',
      'cicd_action_labels',
    ]);
    final waiting = _stringList(map, ['waiting_labels', 'waitingLabels']);
    final cla = _stringList(map, ['cla_missing_labels', 'claMissingLabels']);
    final limit = _int(map, ['query_limit', 'queryLimit'], 50);

    final explicitAgents = _optionalStringList(map, [
      'agent_accounts',
      'agentAccounts',
    ]);
    return TriageConfig(
      accounts: _mergeAgentAccounts(accounts, explicitAgents),
      agentAccounts: explicitAgents,
      teamMembers: _stringList(map, ['team_members', 'teamMembers']),
      teamOrgs: _stringList(map, ['team_orgs', 'teamOrgs']),
      primaryOrgs: primaryOrgs.isEmpty
          ? const ['flutter', 'dart-lang']
          : primaryOrgs,
      primaryRepos: _stringList(map, ['primary_repos', 'primaryRepos']),
      staleReviewBusinessDays: _int(map, [
        'stale_review_business_days',
        'staleReviewBusinessDays',
      ], 3),
      flakyTestKeywords: flaky.isEmpty ? _kDefaultFlakyKeywords : flaky,
      cicdBlockedLabels: blocked.isEmpty ? _kDefaultCicdBlockedLabels : blocked,
      presubmitTriggers: _extractPresubmitTriggers(map),
      waitingLabels: waiting.isEmpty ? kDefaultWaitingLabels : waiting,
      claMissingLabels: cla.isEmpty ? kDefaultClaMissingLabels : cla,
      holidays: _extractHolidays(map),
      prOverrides: _extractOverrides(map['pr_overrides'] ?? map['prOverrides']),
      queryLimit: limit.clamp(1, kMaxSearchPageSize),
      searchAssignee: _bool(map, ['search_assignee', 'searchAssignee'], false),
      crowdedReviewThreshold: _int(map, [
        'crowded_review_threshold',
        'crowdedReviewThreshold',
      ], 4),
      staleCoReviewerBusinessDays: _int(map, [
        'stale_co_reviewer_business_days',
        'staleCoReviewerBusinessDays',
      ], 10),
      mentionWindowBusinessDays: _int(map, [
        'mention_window_business_days',
        'mentionWindowBusinessDays',
      ], 10),
      nonPrChecks: _nonPrChecks(map),
      maxBaseCommitAgeDays: _extractMaxBaseCommitAgeDays(map),
    );
  }

  final List<String> accounts;

  /// Subset of [accounts] operated by automated agents (for example
  /// `reidbaker-agent`). When `null` (omitted in config), defaults to any
  /// entry in [accounts] ending in `-agent` when multiple accounts are
  /// configured; an explicit empty list `[]` disables that fallback.
  final List<String>? agentAccounts;

  /// Union of [accounts] and any explicit [agentAccounts] entries.
  List<String> get allAccounts => _mergeAgentAccounts(accounts, agentAccounts);

  /// Effective agent logins after applying the `-agent` multi-account default.
  List<String> get effectiveAgentAccounts {
    final explicit = agentAccounts;
    if (explicit != null) return explicit;
    if (accounts.length <= 1) return const [];
    return [
      for (final a in accounts)
        if (a.toLowerCase().endsWith('-agent')) a,
    ];
  }

  /// Explicit teammate logins. Combined with logins resolved from [teamOrgs].
  final List<String> teamMembers;

  /// GitHub organisations whose members count as teammates. Membership is
  /// resolved at runtime and cached; see `TeamResolver`.
  final List<String> teamOrgs;
  final List<String> primaryOrgs;
  final List<String> primaryRepos;
  final int staleReviewBusinessDays;
  final List<String> flakyTestKeywords;
  final List<String> cicdBlockedLabels;

  /// Repository (or owner) to presubmit trigger label.
  final Map<String, String> presubmitTriggers;
  final List<String> waitingLabels;

  /// Labels indicating the contributor has not signed the CLA, which blocks
  /// all downstream progress until the author acts.
  final List<String> claMissingLabels;

  /// Dates excluded from business-day arithmetic alongside weekends.
  final List<DateTime> holidays;
  final Map<String, PrOverride> prOverrides;
  final int queryLimit;

  /// Whether to also search `assignee:` in addition to `review-requested:`.
  /// Off by default because it doubles query count for typically zero results.
  final bool searchAssignee;

  /// Distinct people (requested reviewers plus human reviewers) at or above
  /// which a review request counts as crowded. Crowded team-only requests
  /// sort last.
  final int crowdedReviewThreshold;

  /// Business days after which another individually requested reviewer who
  /// has not reviewed counts as stalled.
  final int staleCoReviewerBusinessDays;

  /// Business days an @-mention of one of your accounts keeps a PR in the
  /// "Asked for Your Review" tier, if you have not reviewed since.
  final int mentionWindowBusinessDays;

  /// Check names that report repository or release state (a red tree, a code
  /// freeze) rather than the PR. Matched case-insensitively and exactly. A
  /// failure on one of these never counts as the PR's CI failing.
  final List<String> nonPrChecks;

  /// Maximum base-commit age in calendar days before auto-submit rejects a PR,
  /// keyed by `owner/repo/branch` (or `owner/repo` for all branches).
  final Map<String, int> maxBaseCommitAgeDays;

  /// Returns a copy with [logins] merged into [teamMembers].
  TriageConfig withTeamMembers(Iterable<String> logins) {
    final merged = {
      ...teamMembers.map((m) => m.toLowerCase()),
      ...logins.map((m) => m.toLowerCase()),
    }.toList()..sort();
    return TriageConfig(
      accounts: accounts,
      agentAccounts: agentAccounts,
      teamMembers: merged,
      teamOrgs: teamOrgs,
      primaryOrgs: primaryOrgs,
      primaryRepos: primaryRepos,
      staleReviewBusinessDays: staleReviewBusinessDays,
      flakyTestKeywords: flakyTestKeywords,
      cicdBlockedLabels: cicdBlockedLabels,
      presubmitTriggers: presubmitTriggers,
      waitingLabels: waitingLabels,
      claMissingLabels: claMissingLabels,
      holidays: holidays,
      prOverrides: prOverrides,
      queryLimit: queryLimit,
      searchAssignee: searchAssignee,
      crowdedReviewThreshold: crowdedReviewThreshold,
      staleCoReviewerBusinessDays: staleCoReviewerBusinessDays,
      mentionWindowBusinessDays: mentionWindowBusinessDays,
      nonPrChecks: nonPrChecks,
      maxBaseCommitAgeDays: maxBaseCommitAgeDays,
    );
  }

  /// Returns custom override if configured for [repo] and [number].
  PrOverride? getOverrideFor(String repo, int number) {
    final fullKey = '$repo#$number'.toLowerCase();
    final shortKey = '#$number';
    final numKey = '$number';

    for (final entry in prOverrides.entries) {
      final k = entry.key.toLowerCase();
      if (k == fullKey || k == shortKey || k == numKey) {
        return entry.value;
      }
    }
    return null;
  }

  /// Returns true if [username] is one of the configured user accounts.
  bool isMyAccount(String username) {
    final lower = username.toLowerCase();
    return allAccounts.any((a) => a.toLowerCase() == lower);
  }

  /// Returns true if [username] is a configured agent account.
  bool isAgentAccount(String username) {
    final lower = username.toLowerCase();
    return effectiveAgentAccounts.any((a) => a.toLowerCase() == lower);
  }

  /// Returns true if [username] is a known teammate.
  ///
  /// Deliberately does *not* treat the configured accounts as teammates:
  /// authored PRs are filtered out of the review queue upstream, so the only
  /// effect would be to mislabel the cross-account case.
  bool isTeamMember(String username) {
    final lower = username.toLowerCase();
    return teamMembers.any((t) => t.toLowerCase() == lower);
  }

  /// Returns true if [checkName] is listed in [nonPrChecks].
  ///
  /// Exact rather than substring: a PR check that merely contains
  /// "tree-status" in its name is still the PR's own check.
  bool isNonPrCheck(String checkName) {
    final lower = checkName.trim().toLowerCase();
    return nonPrChecks.any((c) => c.trim().toLowerCase() == lower);
  }

  /// Returns the maximum allowed base-commit age in calendar days for [repo]
  /// targeting [baseRef], or null when no limit is configured.
  int? maxBaseCommitAgeDaysFor(String repo, String? baseRef) =>
      maxBaseCommitAgeDaysForRef(maxBaseCommitAgeDays, repo, baseRef);

  /// Returns the presubmit trigger label for [repo], or null when the
  /// repository does not gate CI behind a label.
  String? presubmitTriggerLabelFor(String repo) {
    final lower = repo.toLowerCase();
    for (final entry in presubmitTriggers.entries) {
      if (entry.key.toLowerCase() == lower) return entry.value;
    }
    final owner = _owner(lower);
    if (owner == null) return null;
    for (final entry in presubmitTriggers.entries) {
      if (entry.key.toLowerCase() == owner) return entry.value;
    }
    return null;
  }

  /// True when [repo] is owned by one of the configured accounts, i.e. it is
  /// a personal fork or scratch repository.
  bool isFork(String repo) {
    final owner = _owner(repo.toLowerCase());
    return owner != null && isMyAccount(owner);
  }

  /// True when [repo] is an explicitly configured primary repository or lives
  /// under a configured primary organisation.
  ///
  /// Repositories that are neither forks nor primary are *not* forks; callers
  /// must distinguish the two rather than lumping them together.
  bool isPrimaryRepo(String repo) {
    final lower = repo.toLowerCase();
    if (primaryRepos.any((r) => r.toLowerCase() == lower)) return true;
    final owner = _owner(lower);
    if (owner == null) return false;
    if (isMyAccount(owner)) return false;
    return primaryOrgs.any((org) => org.toLowerCase() == owner);
  }

  /// Returns the owner segment of `owner/name`, or null when [repo] is not a
  /// fully qualified repository reference.
  static String? _owner(String repo) {
    final idx = repo.indexOf('/');
    if (idx <= 0) return null;
    return repo.substring(0, idx);
  }

  static List<String> _stringList(YamlMap map, List<String> keys) {
    final value = _firstNonNull(map, keys);
    return _toStringList(value, keys.first);
  }

  static dynamic _firstNonNull(YamlMap map, List<String> keys) {
    for (final key in keys) {
      final value = map[key];
      if (value != null) return value;
    }
    return null;
  }

  /// Converts a YAML value to a list of strings, refusing to guess.
  ///
  /// An unquoted `- cla: no` parses as a *map*, not a string. Stringifying it
  /// silently produced `"{cla: no}"`, which matched no real label. Failing
  /// loudly is the only safe behaviour.
  static List<String> _toStringList(dynamic value, String key) {
    if (value == null) return const [];
    final items = value is List ? value : [value];
    return items
        .map((e) {
          if (e is! String && e is! num && e is! bool) {
            throw FormatException(
              '$key: expected a list of strings but found ${e.runtimeType} '
              '($e). Values containing ":" must be quoted, e.g. "cla: no".',
            );
          }
          return e.toString().trim();
        })
        .where((s) => s.isNotEmpty)
        .toList();
  }

  static int _int(YamlMap map, List<String> keys, int fallback) {
    final value = _firstNonNull(map, keys);
    if (value == null) return fallback;
    if (value is int) return value;
    throw FormatException(
      '${keys.first}: expected an integer, got "$value" (${value.runtimeType}).',
    );
  }

  static bool _bool(YamlMap map, List<String> keys, bool fallback) {
    final value = _firstNonNull(map, keys);
    if (value == null) return fallback;
    if (value is bool) return value;
    throw FormatException(
      '${keys.first}: expected true or false, got "$value".',
    );
  }

  static List<String>? _optionalStringList(YamlMap map, List<String> keys) {
    final value = _firstNonNull(map, keys);
    if (value == null) return null;
    return _toStringList(value, keys.first);
  }

  /// Unlike the label lists, an explicit empty list is honoured rather than
  /// replaced by the defaults, so `non_pr_checks: []` turns the feature off.
  static List<String> _nonPrChecks(YamlMap map) =>
      _optionalStringList(map, const ['non_pr_checks', 'nonPrChecks']) ??
      kDefaultNonPrChecks;

  /// Parses `max_base_commit_age_days`. An explicit empty map `{}` turns the
  /// feature off instead of falling back to [kDefaultMaxBaseCommitAgeDays].
  static Map<String, int> _extractMaxBaseCommitAgeDays(YamlMap map) {
    final raw = _firstNonNull(map, const [
      'max_base_commit_age_days',
      'maxBaseCommitAgeDays',
    ]);
    if (raw == null) return kDefaultMaxBaseCommitAgeDays;
    if (raw is! Map) {
      throw FormatException(
        'max_base_commit_age_days: expected a map of "owner/repo[/branch]: '
        'days", got "$raw" (${raw.runtimeType}).',
      );
    }
    final result = <String, int>{};
    for (final entry in raw.entries) {
      final key = entry.key.toString().trim();
      final value = entry.value;
      if (_splitBaseRefKey(key) == null) {
        throw FormatException(
          'max_base_commit_age_days: invalid key "$key". Expected '
          '"owner/repo/branch" or "owner/repo".',
        );
      }
      if (value is! int || value <= 0) {
        throw FormatException(
          'max_base_commit_age_days["$key"]: expected a positive integer, '
          'got "$value".',
        );
      }
      result[key] = value;
    }
    return result;
  }

  static Map<String, String> _extractPresubmitTriggers(YamlMap map) {
    final scalar =
        map['presubmit_trigger_label'] ?? map['presubmitTriggerLabel'];
    final mapping = map['presubmit_triggers'] ?? map['presubmitTriggers'];

    if (mapping is Map) {
      final result = <String, String>{};
      for (final entry in mapping.entries) {
        final key = entry.key.toString().trim();
        final label = entry.value?.toString().trim() ?? '';
        if (key.isNotEmpty && label.isNotEmpty) result[key] = label;
      }
      return result;
    }

    // Legacy scalar form: apply the label to the repos known to use it.
    if (scalar is String && scalar.trim().isNotEmpty) {
      return {
        for (final repo in _kDefaultPresubmitTriggers.keys) repo: scalar.trim(),
      };
    }
    if (scalar != null) return const {};
    return _kDefaultPresubmitTriggers;
  }

  static List<DateTime> _extractHolidays(YamlMap map) {
    final raw = _stringList(map, ['holidays']);
    final result = <DateTime>[];
    for (final entry in raw) {
      final parsed = DateTime.tryParse(entry);
      if (parsed == null) {
        throw FormatException(
          'holidays: "$entry" is not a valid YYYY-MM-DD date.',
        );
      }
      result.add(DateTime(parsed.year, parsed.month, parsed.day));
    }
    return result;
  }

  static Map<String, PrOverride> _extractOverrides(dynamic map) {
    if (map is! Map) return const {};
    final result = <String, PrOverride>{};
    for (final entry in map.entries) {
      final key = entry.key.toString().trim();
      if (key.isNotEmpty) {
        result[key] = PrOverride.fromYaml(entry.value);
      }
    }
    return result;
  }

  Map<String, dynamic> toJson() => {
    'accounts': allAccounts,
    if (effectiveAgentAccounts.isNotEmpty)
      'agent_accounts': effectiveAgentAccounts,
    'team_members_count': teamMembers.length,
    if (teamMembers.length <= _kMaxInlineTeamMembers)
      'team_members': teamMembers,
    'team_orgs': teamOrgs,
    'primary_orgs': primaryOrgs,
    'primary_repos': primaryRepos,
    'stale_review_business_days': staleReviewBusinessDays,
    'flaky_test_keywords': flakyTestKeywords,
    'cicd_blocked_labels': cicdBlockedLabels,
    'presubmit_triggers': presubmitTriggers,
    'waiting_labels': waitingLabels,
    'cla_missing_labels': claMissingLabels,
    'holidays': holidays.map((d) => d.toIso8601String()).toList(),
    'pr_overrides': prOverrides.map((k, v) => MapEntry(k, v.toJson())),
    'query_limit': queryLimit,
    'search_assignee': searchAssignee,
    'crowded_review_threshold': crowdedReviewThreshold,
    'stale_co_reviewer_business_days': staleCoReviewerBusinessDays,
    'mention_window_business_days': mentionWindowBusinessDays,
    'non_pr_checks': nonPrChecks,
    'max_base_commit_age_days': maxBaseCommitAgeDays,
  };
}

/// Outcome of loading configuration, including any non-fatal warnings that
/// the caller should surface to the user.
class ConfigLoadResult {
  const ConfigLoadResult({required this.config, this.warnings = const []});

  final TriageConfig config;
  final List<String> warnings;
}

/// Helper that loads [TriageConfig] from disk or queries the default user.
class ConfigLoader {
  const ConfigLoader({required this.fs});

  final FileSystem fs;

  /// Loads config and reports why any fallback was taken.
  ///
  /// A config file that exists but yields no accounts is a likely typo
  /// (`account:` for `accounts:`), so it produces a warning rather than
  /// silently degrading to a single-account run.
  Future<ConfigLoadResult> load({
    String? configPath,
    Future<String?> Function()? getCurrentUser,
  }) async {
    final warnings = <String>[];

    if (configPath != null && fs.file(configPath).existsSync()) {
      final content = fs.file(configPath).readAsStringSync();
      final config = TriageConfig.fromYamlString(content);
      if (config.accounts.isNotEmpty) {
        return ConfigLoadResult(config: config, warnings: warnings);
      }
      warnings.add(
        'Config at $configPath declares no "accounts:"; falling back to the '
        'authenticated gh user. Check for a typo in the accounts key.',
      );
    } else if (configPath != null) {
      warnings.add(
        'No config found at $configPath. Copy config.example.yaml to '
        'config.yaml to configure accounts, team orgs, and overrides.',
      );
    }

    if (getCurrentUser != null) {
      final user = await getCurrentUser();
      if (user != null && user.trim().isNotEmpty) {
        return ConfigLoadResult(
          config: TriageConfig.defaultForUser(user.trim()),
          warnings: warnings,
        );
      }
    }

    return ConfigLoadResult(
      config: const TriageConfig(accounts: []),
      warnings: warnings,
    );
  }
}
