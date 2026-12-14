import 'pr_item.dart';

/// Which of the two triage queues an item belongs to.
enum QueueType { myWork, reviewQueue }

/// Common contract for a priority tier in either queue.
///
/// Implemented by [MyWorkTier] and [ReviewQueueTier] so that shared plumbing
/// can accept a tier without resorting to `dynamic` dispatch.
abstract interface class TriageTier {
  /// Lower is more urgent. Ranks are queue-local and are not comparable
  /// across queues.
  int get rank;

  /// Human readable tier name shown in reports.
  String get displayName;

  /// Action prompt emitted when no per-PR override supplies one.
  String get defaultAction;
}

/// Priority tiers for pull requests authored by the configured accounts.
///
/// Ranks are dense and ordered; [PrClassifier] selects the lowest applicable
/// rank rather than relying on the order of `if` statements, so this list is
/// the single source of truth for priority.
enum MyWorkTier implements TriageTier {
  readyToMerge('Ready to Merge', '[Action: Merge]'),
  waitingOnCicdTask(
    'Waiting on CI/CD Task / Action Required',
    '[Action: Unblock CI/CD task / Trigger CI]',
  ),
  draftReadyForReview(
    'Draft Ready for Review (CI Green)',
    '[Action: Mark ready for review & notify reviewers]',
  ),
  awaitingOwnReview(
    'Agent PR Ready for Your Review',
    '[Action: Review & approve agent PR]',
  ),
  flakyCiFailure(
    'Failing CI (Flaky candidate)',
    '[Action: Investigate/re-run flaky CI]',
  ),
  minorFeedbackWithApproval(
    'Approved with Minor Comments',
    '[Action: Address minor comments & land]',
  ),
  failingCiWorkRelated(
    'Failing CI (Needs Code Fix)',
    '[Action: Fix failing tests/lints]',
  ),
  substantialFeedback(
    'Substantial Review Feedback / Changes Requested',
    '[Action: Address review feedback]',
  ),
  stalledInReview(
    'Stalled in Review (>= threshold business days)',
    '[Action: Ping reviewer(s)]',
  ),
  freshInReview(
    'In Review (within normal window)',
    '[Action: Awaiting review]',
  ),
  draft(
    'Active Draft / WIP (Primary Repo)',
    '[Action: Resume development / Work in progress]',
  ),
  nonPrimaryRepo(
    'Repository Not In primary_orgs',
    '[Action: Low urgency - add repo to primary_orgs to promote]',
  ),
  forkOrPoc('Personal Fork / POC', '[Action: POC / Fork - Low urgency]');

  const MyWorkTier(this.displayName, this.defaultAction);

  @override
  int get rank => index + 1;
  @override
  final String displayName;
  @override
  final String defaultAction;

  /// Looks up a tier by its enum name, for `pr_overrides` that pin a tier.
  static MyWorkTier? byName(String name) => _tierByName(values, name);
}

/// Priority tiers for incoming review requests and assignments.
///
/// Ranks are dense (`index + 1`) and ordered; [PrClassifier] selects the
/// lowest applicable rank, so enum declaration order is the single source of
/// truth for priority.
enum ReviewQueueTier implements TriageTier {
  reReviewReady(
    'Re-Review Ready (Feedback Addressed)',
    '[Action: Re-review and sign off]',
  ),
  explicitlyAsked(
    'Asked for Your Review (@-mention)',
    '[Action: Review - you were asked directly]',
  ),
  teamReviewRequest('Teammate PR Review', '[Action: Review team PR]'),
  cleanExternalPr(
    'Clean External Contributor PR',
    '[Action: Review external PR]',
  ),
  waitingOnAuthor(
    'Waiting on Author Response',
    '[Action: Awaiting author updates]',
  ),
  draftReview(
    'Draft PR in Review Queue',
    '[Action: Deprioritized - Awaiting author to mark ready for review]',
  ),
  coReviewerStalled(
    'Co-Reviewer Stalled',
    '[Action: Ping co-reviewer(s) or reassign]',
  ),
  blockedExternalPr(
    'Blocked External PR (CLA/Blockers)',
    '[Action: Low priority (blocked)]',
  ),
  nonPrimaryRepoReview(
    'Review in Repository Not In primary_orgs',
    '[Action: Low urgency - add repo to primary_orgs to promote]',
  ),
  forkOrPocReview(
    'Personal Fork Review',
    '[Action: Fork Review - Low urgency]',
  ),
  other('Other / Backlog', '[Action: Monitor]'),
  teamOnlyRequest(
    'Team-Only Request (not addressed to you)',
    '[Action: Low priority - team request, not addressed to you]',
  );

  const ReviewQueueTier(this.displayName, this.defaultAction);

  @override
  int get rank => index + 1;
  @override
  final String displayName;
  @override
  final String defaultAction;

  /// Looks up a tier by its enum name, for `pr_overrides` that pin a tier.
  static ReviewQueueTier? byName(String name) => _tierByName(values, name);
}

T? _tierByName<T extends Enum>(List<T> values, String name) {
  final lower = name.toLowerCase();
  for (final tier in values) {
    if (tier.name.toLowerCase() == lower) return tier;
  }
  return null;
}

/// A pull request paired with the tier it was classified into.
class TriagedItem {
  const TriagedItem({
    required this.pr,
    required this.queue,
    required this.tier,
    required this.reason,
    required this.businessDaysElapsed,
    this.actionOverride,
    this.isPrimary = true,
    this.warnings = const [],
  });

  final PrItem pr;
  final QueueType queue;
  final TriageTier tier;
  final String reason;
  final int businessDaysElapsed;

  /// Set when a `pr_overrides` entry supplies a bespoke action string.
  final String? actionOverride;
  final bool isPrimary;

  /// Non-blocking per-PR warnings (for example, a base commit old enough to be
  /// rejected by auto-submit).
  final List<String> warnings;

  String get tierName => tier.displayName;
  int get tierRank => tier.rank;
  String get actionPrompt => actionOverride ?? tier.defaultAction;

  /// Compact `{repo, number, url}` reference, used by the `top_*` arrays so
  /// items are not serialized in full more than once.
  Map<String, dynamic> toRefJson() => {
    'repo': pr.repo,
    'number': pr.number,
    'title': pr.title,
    'url': pr.url,
    'queue': queue.name,
    'tier_name': tierName,
    'tier_rank': tierRank,
    'action_prompt': actionPrompt,
    'reason': reason,
    'business_days_elapsed': businessDaysElapsed,
    if (warnings.isNotEmpty) 'warnings': warnings,
  };

  Map<String, dynamic> toJson() => {
    'pr': pr.toJson(),
    'queue': queue.name,
    'tier': (tier as Enum).name,
    'tier_name': tierName,
    'tier_rank': tierRank,
    'action_prompt': actionPrompt,
    'reason': reason,
    'business_days_elapsed': businessDaysElapsed,
    'is_primary': isPrimary,
    if (warnings.isNotEmpty) 'warnings': warnings,
  };
}
