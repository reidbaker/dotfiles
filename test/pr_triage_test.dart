import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/pr_triage/github_fetcher.dart';
import 'package:dotfiles/src/pr_triage/models/pr_item.dart';
import 'package:dotfiles/src/pr_triage/models/triage_config.dart';
import 'package:dotfiles/src/pr_triage/models/triaged_item.dart';
import 'package:dotfiles/src/pr_triage/pr_classifier.dart';
import 'package:dotfiles/src/pr_triage/team_resolver.dart';
import 'package:dotfiles/src/pr_triage/triage_engine.dart';
import 'package:file/file.dart';
import 'package:file/memory.dart';
import 'package:test/test.dart';

/// Fixed "now" so business-day assertions do not drift.
final DateTime kNow = DateTime(2026, 1, 15, 10);

const TriageConfig kConfig = TriageConfig(
  accounts: ['reidbaker', 'reidbaker-agent'],
  teamMembers: ['gmackall', 'camsim99'],
);

PrClassifier classifier() => PrClassifier(clock: () => kNow);

PrItem pr({
  int number = 1,
  String repo = 'flutter/flutter',
  String author = 'reidbaker',
  bool isDraft = false,
  String mergeable = 'MERGEABLE',
  String reviewDecision = 'NONE',
  CiStatus ciStatus = CiStatus.none,
  int totalCheckCount = 0,
  List<String> failingChecks = const [],
  int unresolvedReviewThreads = 0,
  bool unresolvedThreadsExact = true,
  List<List<String>> unresolvedThreadParticipants = const [],
  List<String> labels = const [],
  DateTime? createdAt,
  DateTime? headCommitDate,
  String? baseRefName,
  String? baseRefOid,
  DateTime? baseCommitDate,
  DateTime? lastReviewRequestedAt,
  List<PrReview> latestReviews = const [],
  List<PrReview> allReviews = const [],
  List<String> requestedReviewers = const [],
  List<String> requestedTeams = const [],
  List<String> assignedReviewers = const [],
  List<PrComment> recentComments = const [],
}) {
  final created = createdAt ?? kNow.subtract(const Duration(days: 1));
  return PrItem(
    number: number,
    title: 'PR $number',
    url: 'https://github.com/$repo/pull/$number',
    repo: repo,
    author: author,
    isDraft: isDraft,
    mergeable: mergeable,
    reviewDecision: reviewDecision,
    ciStatus: ciStatus,
    totalCheckCount: totalCheckCount,
    failingChecks: failingChecks,
    unresolvedReviewThreads: unresolvedReviewThreads,
    unresolvedThreadsExact: unresolvedThreadsExact,
    unresolvedThreadParticipants: unresolvedThreadParticipants,
    labels: labels,
    updatedAt: created,
    createdAt: created,
    headCommitDate: headCommitDate,
    baseRefName: baseRefName,
    baseRefOid: baseRefOid,
    baseCommitDate: baseCommitDate,
    lastReviewRequestedAt: lastReviewRequestedAt,
    latestReviews: latestReviews,
    allReviews: allReviews,
    requestedReviewers: requestedReviewers,
    requestedTeams: requestedTeams,
    assignedReviewers: assignedReviewers,
    recentComments: recentComments,
  );
}

PrReview review(String author, String state, DateTime at) =>
    PrReview(author: author, state: state, submittedAt: at);

PrComment comment(String author, String body, DateTime at) =>
    PrComment.fromJson({
      'author': {'login': author},
      'body': body,
      'createdAt': at.toIso8601String(),
    });

void main() {
  group('TriageConfig parsing', () {
    test('reads the documented schema', () {
      final config = TriageConfig.fromYamlString('''
accounts:
  - reidbaker
  - reidbaker-agent
primary_orgs:
  - flutter
team_orgs:
  - flutter
presubmit_triggers:
  flutter/flutter: CICD
  flutter/packages: CICD
cla_missing_labels:
  - "cla: no"
search_assignee: true
''');

      expect(config.accounts, ['reidbaker', 'reidbaker-agent']);
      expect(config.teamOrgs, ['flutter']);
      expect(config.presubmitTriggers['flutter/packages'], 'CICD');
      expect(config.claMissingLabels, ['cla: no']);
      expect(config.searchAssignee, isTrue);
    });

    test('rejects an unquoted "cla: no" instead of stringifying the map', () {
      // Unquoted, YAML parses this as {cla: null}. Stringifying produced
      // "{cla: null}", which silently matched no label at all.
      expect(
        () => TriageConfig.fromYamlString('''
accounts: [me]
cla_missing_labels:
  - cla: no
'''),
        throwsA(isA<FormatException>()),
      );
    });

    test('rejects a non-integer query_limit', () {
      expect(
        () => TriageConfig.fromYamlString('accounts: [me]\nquery_limit: lots'),
        throwsA(isA<FormatException>()),
      );
    });

    test('clamps query_limit to GitHub\'s search page cap', () {
      final config = TriageConfig.fromYamlString(
        'accounts: [me]\nquery_limit: 500',
      );
      expect(config.queryLimit, kMaxSearchPageSize);
    });

    test('parses holidays and rejects malformed dates', () {
      final config = TriageConfig.fromYamlString(
        'accounts: [me]\nholidays: ["2026-01-07"]',
      );
      expect(config.holidays.single, DateTime(2026, 1, 7));

      expect(
        () => TriageConfig.fromYamlString(
          'accounts: [me]\nholidays: ["next tuesday"]',
        ),
        throwsA(isA<FormatException>()),
      );
    });

    test('CLA labels are no longer duplicated into waiting labels', () {
      expect(kDefaultWaitingLabels, isNot(contains('cla: no')));
      expect(kDefaultClaMissingLabels, contains('cla: no'));
    });

    test('reads the review-queue thresholds, with defaults', () {
      final defaults = TriageConfig.fromYamlString('accounts: [me]');
      expect(defaults.crowdedReviewThreshold, 4);
      expect(defaults.staleCoReviewerBusinessDays, 10);
      expect(defaults.mentionWindowBusinessDays, 10);

      final custom = TriageConfig.fromYamlString(
        'accounts: [me]\n'
        'crowded_review_threshold: 6\n'
        'stale_co_reviewer_business_days: 7\n'
        'mention_window_business_days: 3',
      );
      expect(custom.crowdedReviewThreshold, 6);
      expect(custom.staleCoReviewerBusinessDays, 7);
      expect(custom.mentionWindowBusinessDays, 3);
      expect(custom.withTeamMembers(['x']).staleCoReviewerBusinessDays, 7);
      expect(custom.withTeamMembers(['x']).mentionWindowBusinessDays, 3);
      expect(custom.toJson()['mention_window_business_days'], 3);
    });

    test('reads non_pr_checks, with defaults', () {
      final defaults = TriageConfig.fromYamlString('accounts: [me]');
      expect(defaults.nonPrChecks, ['tree-status', 'Check Code Freeze']);
      expect(defaults.toJson()['non_pr_checks'], kDefaultNonPrChecks);

      final custom = TriageConfig.fromYamlString(
        'accounts: [me]\n'
        'non_pr_checks:\n'
        '  - Dashboard Checks\n',
      );
      expect(custom.nonPrChecks, ['Dashboard Checks']);
      expect(custom.withTeamMembers(['x']).nonPrChecks, ['Dashboard Checks']);
      expect(custom.toJson()['non_pr_checks'], ['Dashboard Checks']);

      final camel = TriageConfig.fromYamlString(
        'accounts: [me]\nnonPrChecks: [merge-gate]',
      );
      expect(camel.nonPrChecks, ['merge-gate']);

      // An explicit empty list turns the feature off instead of silently
      // restoring the defaults.
      final off = TriageConfig.fromYamlString(
        'accounts: [me]\nnon_pr_checks: []',
      );
      expect(off.nonPrChecks, isEmpty);
    });

    test('matches non-PR checks case-insensitively and exactly', () {
      expect(kConfig.isNonPrCheck('tree-status'), isTrue);
      expect(kConfig.isNonPrCheck('Tree-Status'), isTrue);
      expect(kConfig.isNonPrCheck('check code freeze'), isTrue);
      // Not a substring match: these are the PR's own checks.
      expect(kConfig.isNonPrCheck('tree-status-lint'), isFalse);
      expect(kConfig.isNonPrCheck('Linux tree status'), isFalse);
    });

    test('summarizes large team_members lists in toJson', () {
      final smallJson = kConfig.toJson();
      expect(smallJson['team_members_count'], 2);
      expect(smallJson['team_members'], ['gmackall', 'camsim99']);

      final large = kConfig.withTeamMembers([
        for (var i = 0; i < 30; i++) 'member-$i',
      ]);
      final largeJson = large.toJson();
      expect(largeJson['team_members_count'], 32);
      expect(largeJson.containsKey('team_members'), isFalse);
    });

    test('identifies agent accounts by explicit config or -agent suffix', () {
      expect(kConfig.isAgentAccount('reidbaker-agent'), isTrue);
      expect(kConfig.isAgentAccount('ReidBaker-Agent'), isTrue);
      expect(kConfig.isAgentAccount('reidbaker'), isFalse);
      // Unconfigured *-agent logins do not match.
      expect(kConfig.isAgentAccount('stranger-agent'), isFalse);
      expect(kConfig.toJson()['agent_accounts'], ['reidbaker-agent']);

      final explicit = TriageConfig.fromYamlString('''
accounts:
  - reidbaker
agent_accounts:
  - helper-bot
''');
      expect(explicit.isAgentAccount('helper-bot'), isTrue);
      expect(explicit.isMyAccount('helper-bot'), isTrue);
      expect(explicit.allAccounts, ['reidbaker', 'helper-bot']);
      expect(explicit.isAgentAccount('reidbaker'), isFalse);

      // Explicit empty list disables the -agent fallback.
      final disabled = TriageConfig.fromYamlString('''
accounts:
  - reidbaker
  - reidbaker-agent
agent_accounts: []
''');
      expect(disabled.isAgentAccount('reidbaker-agent'), isFalse);
    });
  });

  group('TriageConfig repository scoping', () {
    test('distinguishes a personal fork from a merely untracked repo', () {
      expect(kConfig.isFork('reidbaker/dotfiles'), isTrue);
      expect(kConfig.isFork('google/some-repo'), isFalse);
      expect(kConfig.isPrimaryRepo('google/some-repo'), isFalse);
      expect(kConfig.isPrimaryRepo('flutter/flutter'), isTrue);
    });

    test('scopes the presubmit trigger label per repository', () {
      expect(kConfig.presubmitTriggerLabelFor('flutter/flutter'), 'CICD');
      // dart-lang has no such label; asking for it returns a 404.
      expect(kConfig.presubmitTriggerLabelFor('dart-lang/sdk'), isNull);
    });

    test('withTeamMembers merges and lowercases', () {
      final merged = kConfig.withTeamMembers({'Jesswrd', 'gmackall'});
      expect(merged.teamMembers, containsAll(['gmackall', 'jesswrd']));
      expect(merged.isTeamMember('JESSWRD'), isTrue);
    });
  });

  group('PrOverride', () {
    test('a bare string annotates without changing placement', () {
      final override = PrOverride.fromYaml('just a note');
      expect(override.note, 'just a note');
      expect(override.demote, isFalse);
      expect(override.changesPlacement, isFalse);
    });

    test('rejects a non-boolean demote', () {
      expect(
        () => PrOverride.fromYaml({'demote': 'yes please'}),
        throwsA(isA<FormatException>()),
      );
    });
  });

  group('ConfigLoader', () {
    test('warns when the config file is absent', () async {
      final fs = MemoryFileSystem();
      final result = await ConfigLoader(fs: fs).load(
        configPath: '/nowhere/config.yaml',
        getCurrentUser: () async => 'reidbaker',
      );
      expect(result.config.accounts, ['reidbaker']);
      expect(result.warnings.single, contains('config.example.yaml'));
    });

    test('warns when the file exists but declares no accounts', () async {
      final fs = MemoryFileSystem();
      fs.file('/c.yaml')
        ..createSync(recursive: true)
        ..writeAsStringSync('account: reidbaker\n');

      final result = await ConfigLoader(fs: fs).load(
        configPath: '/c.yaml',
        getCurrentUser: () async => 'fallback-user',
      );
      expect(result.config.accounts, ['fallback-user']);
      expect(result.warnings.single, contains('accounts'));
    });
  });

  group('Business day arithmetic', () {
    test('counts weekdays between two dates', () {
      // Mon 2026-01-05 to Fri 2026-01-09.
      expect(
        classifier().calculateBusinessDays(
          DateTime(2026, 1, 5),
          DateTime(2026, 1, 9),
        ),
        4,
      );
    });

    test('skips weekends', () {
      // Fri to Mon is one business day, not three.
      expect(
        classifier().calculateBusinessDays(
          DateTime(2026, 1, 9),
          DateTime(2026, 1, 12),
        ),
        1,
      );
    });

    test('skips configured holidays', () {
      expect(
        classifier().calculateBusinessDays(
          DateTime(2026, 1, 5),
          DateTime(2026, 1, 9),
          holidays: [DateTime(2026, 1, 7)],
        ),
        3,
      );
    });

    test('is non-zero for an aged PR', () {
      // Regression: every item once reported business_days_elapsed: 0 because
      // the elapsed count was computed but never passed to the item.
      final item = classifier().classifyMyWork(
        pr(createdAt: DateTime(2025, 12, 1)),
        kConfig,
      );
      expect(item.businessDaysElapsed, greaterThan(20));
    });

    test('measures from the last review request, not creation', () {
      final item = classifier().classifyMyWork(
        pr(
          createdAt: DateTime(2025, 1, 1),
          lastReviewRequestedAt: kNow.subtract(const Duration(days: 1)),
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
        ),
        kConfig,
      );
      expect(item.businessDaysElapsed, lessThan(3));
    });
  });

  group('My Work: ready to merge', () {
    test('fires when approved with green CI', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.passing,
          totalCheckCount: 12,
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.readyToMerge);
      expect(item.actionPrompt, '[Action: Merge]');
    });

    test('still fires when mergeable is UNKNOWN', () {
      // GitHub computes mergeability lazily; the first read is UNKNOWN for
      // roughly a third of a run. Treating that as "not mergeable" hid every
      // one of those PRs from the merge tier.
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          mergeable: 'UNKNOWN',
          ciStatus: CiStatus.passing,
          totalCheckCount: 12,
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.readyToMerge);
    });

    test('does not fire when the branch genuinely conflicts', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          mergeable: 'CONFLICTING',
          ciStatus: CiStatus.passing,
          totalCheckCount: 12,
        ),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.readyToMerge));
    });

    test('does not fire when the thread count is only a lower bound', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.passing,
          totalCheckCount: 12,
          unresolvedThreadsExact: false,
        ),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.readyToMerge));
    });

    test('does not fire on an unreadable CI rollup', () {
      // ciStatus none with checks present means we failed to read the rollup,
      // which is not the same as "this repo runs no CI".
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.none,
          totalCheckCount: 7,
        ),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.readyToMerge));
    });
  });

  group('My Work: CI/CD trigger', () {
    test('asks for the trigger label when no checks have run', () {
      final item = classifier().classifyMyWork(
        pr(repo: 'flutter/packages'),
        kConfig,
      );
      expect(item.tier, MyWorkTier.waitingOnCicdTask);
      expect(item.actionPrompt, contains('CICD'));
    });

    test('does not fire once the trigger label is applied', () {
      // flutter/packages#12663 carried CICD and was still reported as needing
      // it, because the rule matched the label instead of its absence.
      final item = classifier().classifyMyWork(
        pr(repo: 'flutter/packages', labels: ['CICD']),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.waitingOnCicdTask));
    });

    test('never asks a dart-lang PR for a label that repo does not define', () {
      final item = classifier().classifyMyWork(
        pr(repo: 'dart-lang/sdk'),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.waitingOnCicdTask));
    });

    test('reports a tree-status block as unactionable waiting', () {
      final item = classifier().classifyMyWork(
        pr(labels: ['waiting for tree to go green']),
        kConfig,
      );
      expect(item.tier, MyWorkTier.waitingOnCicdTask);
      expect(item.actionPrompt, contains('tree to go green'));
    });
  });

  group('My Work: drafts', () {
    test('a clean draft is promoted to draft-ready-for-review', () {
      final item = classifier().classifyMyWork(
        pr(isDraft: true, ciStatus: CiStatus.passing, totalCheckCount: 8),
        kConfig,
      );
      expect(item.tier, MyWorkTier.draftReadyForReview);
    });

    test('a draft with running CI stays a draft and says why', () {
      final item = classifier().classifyMyWork(
        pr(isDraft: true, ciStatus: CiStatus.pending, totalCheckCount: 8),
        kConfig,
      );
      expect(item.tier, MyWorkTier.draft);
      expect(item.reason, contains('CI still running'));
    });

    test('a draft with open threads names them', () {
      final item = classifier().classifyMyWork(
        pr(
          isDraft: true,
          ciStatus: CiStatus.passing,
          totalCheckCount: 8,
          unresolvedReviewThreads: 20,
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.draft);
      expect(item.reason, contains('20 unresolved review threads'));
    });

    test('a draft is never told to trigger CI', () {
      // Drafts have no checks by design; the CI/CD tier used to claim every
      // draft needed a trigger label.
      final item = classifier().classifyMyWork(
        pr(repo: 'flutter/packages', isDraft: true),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.waitingOnCicdTask));
      expect(item.tier, MyWorkTier.draft);
    });
  });

  group('My Work: CI failures and feedback', () {
    test('classifies an all-flaky failure separately', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.failing,
          totalCheckCount: 4,
          failingChecks: ['Mac_android flaky_integration'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.flakyCiFailure);
    });

    test('a mixed failure needs a code fix', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.failing,
          totalCheckCount: 4,
          failingChecks: ['Mac_android flaky', 'analyze'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.failingCiWorkRelated);
    });

    test('approved with open threads is minor feedback', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          unresolvedReviewThreads: 2,
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.minorFeedbackWithApproval);
    });

    group('threads between your own accounts', () {
      final approvedAt = kNow.subtract(const Duration(hours: 4));
      final approval = review('reidbaker', 'APPROVED', approvedAt);
      const selfThreads = [
        ['reidbaker'],
        ['reidbaker', 'reidbaker-agent'],
        ['ReidBaker-Agent', 'reidbaker'],
      ];

      test('stop counting once you approved your agent\'s PR', () {
        // flutter/flutter#193693: authored by reidbaker-agent, approved by
        // reidbaker, waiting on other reviewers. It was ranked as
        // substantial feedback because of 13 threads between the accounts.
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 27,
            unresolvedReviewThreads: 3,
            unresolvedThreadParticipants: selfThreads,
            latestReviews: [approval],
            requestedReviewers: ['camsim99', 'gmackall'],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.freshInReview);
      });

      test('count as work before you approve', () {
        // Agents often are not watching, so your feedback is work to route.
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 3,
            unresolvedThreadParticipants: selfThreads,
            latestReviews: [review('reidbaker', 'COMMENTED', approvedAt)],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.substantialFeedback);
        expect(item.reason, contains('3 unresolved review threads'));
      });

      test('count again after a later change request from you', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            headCommitDate: kNow.subtract(const Duration(days: 2)),
            unresolvedReviewThreads: 1,
            unresolvedThreadParticipants: [
              ['reidbaker'],
            ],
            allReviews: [
              approval,
              review(
                'reidbaker',
                'CHANGES_REQUESTED',
                kNow.subtract(const Duration(hours: 1)),
              ),
            ],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.substantialFeedback);
      });

      test('a later COMMENTED review does not withdraw your approval', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 1,
            unresolvedThreadParticipants: [
              ['reidbaker'],
            ],
            allReviews: [
              approval,
              review(
                'reidbaker',
                'COMMENTED',
                kNow.subtract(const Duration(hours: 1)),
              ),
            ],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.freshInReview);
      });

      test('a thread with an outside commenter still counts', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 2,
            unresolvedThreadParticipants: [
              ['reidbaker', 'reidbaker-agent'],
              ['gmackall', 'reidbaker-agent'],
            ],
            latestReviews: [approval],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.substantialFeedback);
        expect(item.reason, contains('1 unresolved review threads'));
      });

      test('a thread with unknown participants still counts', () {
        // Truncated comment lists are recorded as an empty list.
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'APPROVED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 1,
            unresolvedThreadParticipants: [<String>[]],
            latestReviews: [approval],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.minorFeedbackWithApproval);
      });

      test('approved by others with only settled self threads can merge', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'APPROVED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 1,
            unresolvedThreadParticipants: [
              ['reidbaker', 'reidbaker-agent'],
            ],
            latestReviews: [approval, review('gmackall', 'APPROVED', kNow)],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.readyToMerge);
      });

      test('a truncated thread list is never clear', () {
        // Threads beyond the fetched page are unknown, so the PR is not clear.
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'APPROVED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 4,
            unresolvedReviewThreads: 1,
            unresolvedThreadsExact: false,
            unresolvedThreadParticipants: [
              ['reidbaker'],
            ],
            latestReviews: [approval],
          ),
          kConfig,
        );
        expect(item.tier, isNot(MyWorkTier.readyToMerge));
      });
    });

    group('agent PR awaiting own review', () {
      test('ranks green unapproved agent PR above in-review tiers', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            createdAt: kNow.subtract(const Duration(days: 7)),
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.awaitingOwnReview);
        expect(item.actionPrompt, '[Action: Review & approve agent PR]');
      });

      test('stays in-review while CI is still pending', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.pending,
            totalCheckCount: 6,
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.freshInReview);
      });

      test('does not flag human-authored PR awaiting external reviewers', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            requestedReviewers: ['gmackall'],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.freshInReview);
      });

      test('teammate approval does not jump unreviewed agent PR to merge', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'APPROVED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            latestReviews: [review('gmackall', 'APPROVED', kNow)],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.awaitingOwnReview);
      });

      test('moves to readyToMerge once your human account approves', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'APPROVED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            latestReviews: [review('reidbaker', 'APPROVED', kNow)],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.readyToMerge);
      });

      test('re-requesting your review returns PR to awaitingOwnReview', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            allReviews: [
              review(
                'reidbaker',
                'APPROVED',
                kNow.subtract(const Duration(hours: 2)),
              ),
            ],
            requestedReviewers: ['reidbaker'],
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.awaitingOwnReview);
      });

      test('truncated threads prevent awaitingOwnReview promotion', () {
        final item = classifier().classifyMyWork(
          pr(
            author: 'reidbaker-agent',
            reviewDecision: 'REVIEW_REQUIRED',
            ciStatus: CiStatus.passing,
            totalCheckCount: 6,
            unresolvedReviewThreads: 0,
            unresolvedThreadsExact: false,
          ),
          kConfig,
        );
        expect(item.tier, MyWorkTier.freshInReview);
      });
    });

    test('a human blocking review is substantial feedback', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          headCommitDate: kNow.subtract(const Duration(days: 3)),
          latestReviews: [
            review(
              'cbracken',
              'CHANGES_REQUESTED',
              kNow.subtract(const Duration(days: 1)),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.substantialFeedback);
      expect(item.reason, contains('cbracken'));
    });

    test('a bot blocking review does not bury the PR', () {
      // gemini-code-assist left CHANGES_REQUESTED on 9 of 10 live items,
      // which buried the entire queue behind an automated opinion.
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          headCommitDate: kNow.subtract(const Duration(days: 3)),
          latestReviews: [
            review(
              'gemini-code-assist',
              'CHANGES_REQUESTED',
              kNow.subtract(const Duration(days: 1)),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.substantialFeedback));
    });

    test('a review predating the head commit is already addressed', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          headCommitDate: kNow.subtract(const Duration(days: 1)),
          latestReviews: [
            review(
              'cbracken',
              'CHANGES_REQUESTED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, isNot(MyWorkTier.substantialFeedback));
    });
  });

  group('My Work: review age', () {
    test('past the threshold is stalled', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          createdAt: DateTime(2025, 12, 1),
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.stalledInReview);
    });

    test('inside the threshold is fresh', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
          createdAt: kNow.subtract(const Duration(days: 1)),
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.freshInReview);
    });
  });

  group('My Work: repository scoping', () {
    test('an untracked org is not called a personal fork', () {
      final item = classifier().classifyMyWork(pr(repo: 'google/x'), kConfig);
      expect(item.tier, MyWorkTier.nonPrimaryRepo);
    });

    test('a repo owned by one of my accounts is a fork', () {
      final item = classifier().classifyMyWork(
        pr(repo: 'reidbaker/dotfiles'),
        kConfig,
      );
      expect(item.tier, MyWorkTier.forkOrPoc);
    });
  });

  group('My Work: overrides', () {
    const demoted = TriageConfig(
      accounts: ['reidbaker'],
      prOverrides: {
        'flutter/flutter#189918': PrOverride(
          demote: true,
          action: '[Action: Delete when DSL migration bug is closed]',
          note: 'Exploratory POC.',
        ),
      },
    );

    test('demote buries the PR and keeps the custom action', () {
      final item = classifier().classifyMyWork(pr(number: 189918), demoted);
      expect(item.tier, MyWorkTier.forkOrPoc);
      expect(item.actionPrompt, contains('DSL migration'));
      expect(item.reason, contains('Exploratory POC.'));
    });

    test('a note-only override annotates without demoting', () {
      const annotated = TriageConfig(
        accounts: ['reidbaker'],
        prOverrides: {
          'flutter/flutter#7': PrOverride(note: 'blocked on infra'),
        },
      );
      final item = classifier().classifyMyWork(
        pr(
          number: 7,
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.passing,
          totalCheckCount: 4,
        ),
        annotated,
      );
      expect(item.tier, MyWorkTier.readyToMerge);
      expect(item.reason, contains('blocked on infra'));
    });

    test('an unknown pinned tier fails loudly', () {
      const bad = TriageConfig(
        accounts: ['reidbaker'],
        prOverrides: {'flutter/flutter#9': PrOverride(tier: 'urgentish')},
      );
      expect(
        () => classifier().classifyMyWork(pr(number: 9), bad),
        throwsA(isA<FormatException>()),
      );
    });
  });

  group('Review Queue', () {
    test('a push after my review is re-review ready', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          allReviews: [
            review(
              'reidbaker',
              'APPROVED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
          headCommitDate: kNow.subtract(const Duration(days: 1)),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.reReviewReady);
    });

    test('a re-request finds my review even when GitHub hides it', () {
      // GitHub drops a reviewer from latestReviews once a re-review is
      // requested from them, which is exactly this state.
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          allReviews: [
            review(
              'reidbaker',
              'CHANGES_REQUESTED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.reReviewReady);
    });

    test('a re-request with merge conflicts waits on the author', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          mergeable: 'CONFLICTING',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          allReviews: [
            review(
              'reidbaker',
              'DISMISSED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.waitingOnAuthor);
      expect(item.reason, contains('merge conflicts'));
    });

    test('threads the author never answered keep it on the author', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          allReviews: [
            review(
              'reidbaker',
              'COMMENTED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
          headCommitDate: kNow.subtract(const Duration(days: 1)),
          unresolvedReviewThreads: 2,
          unresolvedThreadParticipants: [
            ['bkonyi'],
            ['bkonyi', 'Stranger'],
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.waitingOnAuthor);
      expect(
        item.reason,
        contains('1 unresolved threads with no author reply'),
      );
      expect(item.reason, contains('bkonyi'));
    });

    test('threads the author answered do not block re-review', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          allReviews: [
            review(
              'reidbaker',
              'COMMENTED',
              kNow.subtract(const Duration(days: 5)),
            ),
          ],
          headCommitDate: kNow.subtract(const Duration(days: 1)),
          unresolvedReviewThreads: 1,
          unresolvedThreadParticipants: [
            ['bkonyi', 'stranger'],
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.reReviewReady);
    });

    test('a teammate PR outranks an external one', () {
      final team = classifier().classifyReviewQueue(
        pr(author: 'gmackall', ciStatus: CiStatus.passing, totalCheckCount: 3),
        kConfig,
      );
      final external = classifier().classifyReviewQueue(
        pr(author: 'stranger', ciStatus: CiStatus.passing, totalCheckCount: 3),
        kConfig,
      );
      expect(team.tier, ReviewQueueTier.teamReviewRequest);
      expect(external.tier, ReviewQueueTier.cleanExternalPr);
      expect(team.tierRank, lessThan(external.tierRank));
    });

    test('a waiting label defers to the author', () {
      final item = classifier().classifyReviewQueue(
        pr(author: 'stranger', labels: ['waiting for response']),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.waitingOnAuthor);
    });

    test('an incoming draft is deprioritized', () {
      final item = classifier().classifyReviewQueue(
        pr(author: 'stranger', isDraft: true),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.draftReview);
    });

    test('an unsigned CLA blocks, and says so honestly', () {
      final item = classifier().classifyReviewQueue(
        pr(author: 'stranger', labels: ['cla: no']),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.blockedExternalPr);
      expect(item.reason, contains('CLA'));
    });

    test('blocking reviews are reported as such, not as a CLA problem', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          headCommitDate: kNow.subtract(const Duration(days: 3)),
          latestReviews: [
            review(
              'cbracken',
              'CHANGES_REQUESTED',
              kNow.subtract(const Duration(days: 1)),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.blockedExternalPr);
      expect(item.reason, isNot(contains('CLA')));
      expect(item.reason, contains('cbracken'));
    });

    test('the backlog tier is reachable', () {
      final item = classifier().classifyReviewQueue(
        pr(author: 'stranger', ciStatus: CiStatus.failing, totalCheckCount: 3),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('untracked and fork repos get their own review tiers', () {
      expect(
        classifier().classifyReviewQueue(pr(repo: 'google/x'), kConfig).tier,
        ReviewQueueTier.nonPrimaryRepoReview,
      );
      expect(
        classifier()
            .classifyReviewQueue(pr(repo: 'reidbaker/dotfiles'), kConfig)
            .tier,
        ReviewQueueTier.forkOrPocReview,
      );
    });
  });

  group('Review Queue: team-only requests', () {
    test('a team-only draft goes to the bottom, not the draft tier', () {
      // The shape of flutter/flutter#178551: teams and other people asked,
      // not you; draft; conflicting.
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          isDraft: true,
          mergeable: 'CONFLICTING',
          requestedTeams: ['ios-reviewers', 'android-reviewers'],
          requestedReviewers: ['justinmc', 'jtmcdole', 'loic-sharma'],
          latestReviews: [
            review(
              'Renzo-Olivares',
              'COMMENTED',
              kNow.subtract(const Duration(days: 30)),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamOnlyRequest);
      expect(item.reason, contains('ios-reviewers, android-reviewers'));
      expect(item.reason, contains('4 people already on it (crowded)'));
      expect(item.reason, contains('merge conflicts'));
      expect(item.reason, contains('draft'));
    });

    test('a request to you and a team is not team-only', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          requestedTeams: ['android-reviewers'],
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamReviewRequest);
    });

    test('an assignment is not team-only', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          requestedTeams: ['android-reviewers'],
          assignedReviewers: ['reidbaker-agent'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamReviewRequest);
    });

    test(
      'a push after my review stays re-review ready under a team request',
      () {
        final item = classifier().classifyReviewQueue(
          pr(
            author: 'gmackall',
            requestedTeams: ['android-reviewers'],
            allReviews: [
              review(
                'reidbaker',
                'COMMENTED',
                kNow.subtract(const Duration(days: 5)),
              ),
            ],
            headCommitDate: kNow.subtract(const Duration(days: 1)),
          ),
          kConfig,
        );
        expect(item.tier, ReviewQueueTier.reReviewReady);
      },
    );

    test('team-only ranks below the backlog tier', () {
      expect(
        ReviewQueueTier.teamOnlyRequest.rank,
        greaterThan(ReviewQueueTier.other.rank),
      );
    });

    test('crowded team-only requests sort after uncrowded ones', () {
      final crowded = pr(
        number: 1,
        author: 'stranger',
        requestedTeams: ['android-reviewers'],
        requestedReviewers: ['a1', 'a2', 'a3', 'a4'],
        lastReviewRequestedAt: kNow.subtract(const Duration(days: 40)),
      );
      final small = pr(
        number: 2,
        author: 'stranger',
        requestedTeams: ['android-reviewers'],
        requestedReviewers: ['a1'],
        lastReviewRequestedAt: kNow.subtract(const Duration(days: 2)),
      );
      final (_, queue) = classifier().classifyAll(
        myPrs: const [],
        reviewPrs: [crowded, small],
        config: kConfig,
      );
      expect(queue.map((i) => i.pr.number), [2, 1]);
    });
  });

  group('Review Queue: merge conflicts', () {
    test('a conflicting teammate PR falls to the backlog with the reason', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          mergeable: 'CONFLICTING',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
      expect(item.reason, contains('Merge conflicts'));
    });

    test('a conflicting draft asked of you falls to the backlog', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          isDraft: true,
          mergeable: 'CONFLICTING',
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
      expect(item.reason, contains('merge conflicts'));
    });
  });

  group('Review Queue: co-reviewer stalled', () {
    // kNow is Thursday 2026-01-15; 2026-01-01 is 10 business days earlier
    // and 2026-01-02 is 9.
    PrItem stalledShape(
      DateTime requestedAt, {
      String mergeable = 'MERGEABLE',
    }) => pr(
      author: 'stranger',
      mergeable: mergeable,
      ciStatus: CiStatus.failing,
      totalCheckCount: 3,
      requestedReviewers: ['reidbaker', 'jesswrd'],
      lastReviewRequestedAt: requestedAt,
    );

    test('fires at the threshold and names the co-reviewer', () {
      final item = classifier().classifyReviewQueue(
        stalledShape(DateTime(2026, 1, 1, 10)),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.coReviewerStalled);
      expect(item.reason, contains('jesswrd'));
      expect(item.businessDaysElapsed, 10);
    });

    test('does not fire one day before the threshold', () {
      final item = classifier().classifyReviewQueue(
        stalledShape(DateTime(2026, 1, 2, 10)),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('does not fire when the PR has merge conflicts', () {
      final item = classifier().classifyReviewQueue(
        stalledShape(DateTime(2026, 1, 1, 10), mergeable: 'CONFLICTING'),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('ignores bot reviewers', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          ciStatus: CiStatus.failing,
          totalCheckCount: 3,
          requestedReviewers: [
            'reidbaker',
            'copilot-pull-request-reviewer[bot]',
          ],
          lastReviewRequestedAt: DateTime(2026, 1, 1, 10),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('a passing teammate PR stays in the teammate tier', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'gmackall',
          ciStatus: CiStatus.passing,
          totalCheckCount: 3,
          requestedReviewers: ['reidbaker', 'jesswrd'],
          lastReviewRequestedAt: DateTime(2026, 1, 1, 10),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamReviewRequest);
      expect(
        item.reason,
        contains(
          'jesswrd requested 10 business days ago with no review '
          '(ping or reassign)',
        ),
      );
    });

    // The shape of flutter/flutter#190339: an external PR whose only red
    // check is tree-status ranks as clean, and must still surface the ping.
    test('a clean external PR keeps the stalled co-reviewer note', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: '4akloon',
          ciStatus: CiStatus.failing,
          totalCheckCount: 12,
          failingChecks: ['tree-status'],
          requestedReviewers: ['reidbaker', 'jesswrd'],
          lastReviewRequestedAt: DateTime(2026, 1, 1, 10),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.cleanExternalPr);
      expect(item.reason, startsWith('External contributor PR'));
      expect(item.reason, contains('jesswrd requested 10 business days ago'));
    });

    test('no note when the co-reviewer is inside the threshold', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: '4akloon',
          ciStatus: CiStatus.passing,
          totalCheckCount: 12,
          requestedReviewers: ['reidbaker', 'jesswrd'],
          lastReviewRequestedAt: DateTime(2026, 1, 2, 10),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.cleanExternalPr);
      expect(item.reason, isNot(contains('jesswrd')));
    });
  });

  group('Non-PR checks (tree-status, code freeze)', () {
    // The shape of flutter/flutter#193595: a teammate asked you by name,
    // mergeable, and the only red check is tree-status, which reports
    // master rather than the PR.
    PrItem teammateShape(List<String> failingChecks) => pr(
      author: 'gmackall',
      ciStatus: CiStatus.failing,
      totalCheckCount: 29,
      failingChecks: failingChecks,
      requestedReviewers: ['reidbaker'],
    );

    test('a red tree does not push a teammate PR to the backlog', () {
      final item = classifier().classifyReviewQueue(
        teammateShape(['tree-status']),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamReviewRequest);
      expect(item.reason, isNot(contains('failing)')));
      expect(item.reason, isNot(contains('CI: failing')));
      expect(item.reason, contains('tree-status red'));
    });

    test('a real failure alongside tree-status still counts', () {
      final item = classifier().classifyReviewQueue(
        teammateShape(['tree-status', 'analyze']),
        kConfig,
      );
      expect(item.tier, isNot(ReviewQueueTier.teamReviewRequest));
      expect(item.reason, contains('CI is failing'));
    });

    test('matches the check name case-insensitively', () {
      final item = classifier().classifyReviewQueue(
        teammateShape(['Tree-Status']),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.teamReviewRequest);
    });

    test('a red rollup with no named failures is still failing', () {
      // The failing check may lie beyond the contexts that were fetched.
      final item = classifier().classifyReviewQueue(
        teammateShape(const []),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('a custom non_pr_checks list replaces the default', () {
      final config = TriageConfig.fromYamlString(
        'accounts: [reidbaker]\n'
        'team_members: [gmackall]\n'
        'non_pr_checks: [merge-gate]',
      );
      expect(
        classifier()
            .classifyReviewQueue(teammateShape(['merge-gate']), config)
            .tier,
        ReviewQueueTier.teamReviewRequest,
      );
      expect(
        classifier()
            .classifyReviewQueue(teammateShape(['tree-status']), config)
            .tier,
        ReviewQueueTier.other,
      );
    });

    test('a clean external PR behind a code freeze is not called failing', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['Check Code Freeze', 'Check Code Freeze'],
          requestedReviewers: ['reidbaker'],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.cleanExternalPr);
      expect(item.reason, isNot(contains('CI: failing')));
      // Duplicate check runs are named once.
      expect(item.reason, contains('Check Code Freeze red)'));
    });

    test('an @-mention reason notes the tree instead of "CI failing"', () {
      final item = classifier().classifyReviewQueue(
        pr(
          author: 'stranger',
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status'],
          recentComments: [
            comment('cbracken', '@reidbaker PTAL', DateTime(2026, 1, 14, 9)),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.explicitlyAsked);
      expect(item.reason, isNot(contains('CI failing')));
      expect(item.reason, contains('tree-status red'));
    });

    test('a draft with only tree-status red is not reported as CI failing', () {
      // flutter/flutter#193693 and flutter/packages#12663 both read
      // "CI failing (1 checks)" when the one check was tree-status.
      final item = classifier().classifyMyWork(
        pr(
          isDraft: true,
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status'],
          unresolvedReviewThreads: 11,
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.draft);
      expect(item.reason, isNot(contains('CI failing')));
      expect(item.reason, contains('tree-status red'));
      expect(item.reason, contains('11 unresolved review threads'));
    });

    test('a draft with only tree-status red is not promoted as green', () {
      // The PR's own checks may still be running behind the red rollup.
      final item = classifier().classifyMyWork(
        pr(
          isDraft: true,
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.draft);
      expect(item.reason, contains('PR checks not confirmed green'));
    });

    test('an approved PR held only by the tree waits instead of merging', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.waitingOnCicdTask);
      expect(item.reason, contains('merge waits for the tree'));
      expect(item.reason, isNot(contains('CI failing')));
      expect(item.actionPrompt, contains('tree to go green'));
    });

    test('an approved PR with a real failure behind the tree needs a fix', () {
      final item = classifier().classifyMyWork(
        pr(
          reviewDecision: 'APPROVED',
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status', 'analyze'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.failingCiWorkRelated);
      expect(item.reason, endsWith(': analyze'));
    });

    test('an unapproved PR with only tree-status red is not a CI failure', () {
      // tree-status is also a flaky keyword; it must not make the PR a
      // flaky-CI candidate either.
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.freshInReview);
    });

    test('a flaky failure behind the tree lists only the PR check', () {
      final item = classifier().classifyMyWork(
        pr(
          ciStatus: CiStatus.failing,
          totalCheckCount: 16,
          failingChecks: ['tree-status', 'Mac_android flaky_integration'],
        ),
        kConfig,
      );
      expect(item.tier, MyWorkTier.flakyCiFailure);
      expect(item.reason, endsWith(': Mac_android flaky_integration'));
    });
  });

  group('PR comment mentions', () {
    test('parses logins, ignoring emails and team mentions', () {
      expect(
        PrComment.mentionedLogins(
          '/cc @ReidBaker and @flutter/android-reviewers; '
          'mail x@reidbaker.dev. Thanks @gmackall.',
        ),
        ['reidbaker', 'gmackall'],
      );
    });

    test('PrItem.fromJson reads GraphQL comment nodes and round-trips', () {
      final item = PrItem.fromJson({
        'number': 7,
        'comments': {
          'nodes': [
            {
              'author': {'login': 'cbracken'},
              'body': '/cc @reidbaker for Android review',
              'createdAt': '2026-01-14T15:00:00Z',
            },
          ],
        },
      });
      final c = item.recentComments.single;
      expect(c.author, 'cbracken');
      expect(c.mentions, ['reidbaker']);
      expect(c.excerpt, '/cc @reidbaker for Android review');

      final again = PrComment.fromJson(c.toJson());
      expect(again.mentions, ['reidbaker']);
      expect(again.author, 'cbracken');
      expect(again.createdAt, c.createdAt);
    });

    test('the fetcher maps reviews to allReviews and keeps comments', () async {
      final runner = _RecordingRunner(
        response: '''
{"data":{"search":{"issueCount":1,"nodes":[{
  "number": 12357,
  "repository": {"nameWithOwner": "flutter/packages"},
  "author": {"login": "stranger"},
  "reviews": {"nodes": [
    {"author": {"login": "reidbaker"}, "state": "COMMENTED",
     "submittedAt": "2026-01-05T10:00:00Z"}
  ]},
  "comments": {"nodes": [
    {"author": {"login": "cbracken"}, "body": "/cc @reidbaker",
     "createdAt": "2026-01-14T10:00:00Z"}
  ]}
}]}}}''',
      );
      final result = await GitHubPrFetcher(runner: runner.call)
          .fetchReviewQueue(reviewers: ['reidbaker']);
      final item = result.items.single;
      expect(item.allReviews.single.author, 'reidbaker');
      expect(item.recentComments.single.author, 'cbracken');
    });

    test('the fetcher records who took part in each open thread', () async {
      final runner = _RecordingRunner(
        response: '''
{"data":{"search":{"issueCount":1,"nodes":[{
  "number": 193693,
  "repository": {"nameWithOwner": "flutter/flutter"},
  "author": {"login": "reidbaker-agent"},
  "reviewThreads": {"totalCount": 5, "pageInfo": {"hasNextPage": false},
   "nodes": [
    {"isResolved": false, "comments": {"totalCount": 3, "nodes": [
      {"author": {"login": "reidbaker"}},
      {"author": {"login": "reidbaker-agent"}},
      {"author": {"login": "reidbaker"}}]}},
    {"isResolved": true, "comments": {"totalCount": 1, "nodes": [
      {"author": {"login": "gemini-code-assist"}}]}},
    {"isResolved": false, "comments": {"totalCount": 30, "nodes": [
      {"author": {"login": "reidbaker"}}]}},
    {"isResolved": false, "comments": {"totalCount": 1, "nodes": [
      {"author": null}]}},
    {"isResolved": false}
  ]}
}]}}}''',
      );
      final result = await GitHubPrFetcher(runner: runner.call)
          .fetchAuthored(authors: ['reidbaker-agent']);
      final item = result.items.single;
      expect(item.unresolvedReviewThreads, 4);
      expect(item.unresolvedThreadParticipants, [
        ['reidbaker', 'reidbaker-agent'],
        <String>[],
        <String>[],
        <String>[],
      ]);
      expect(item.unresolvedThreadsExcluding(kConfig.isMyAccount), 3);

      final again = PrItem.fromJson({
        'unresolved_thread_participants': item
            .toJson()['unresolved_thread_participants'],
      });
      expect(
        again.unresolvedThreadParticipants,
        item.unresolvedThreadParticipants,
      );
    });
  });

  group('Review Queue: asked by @-mention', () {
    // kNow is Thursday 2026-01-15; 2026-01-01 is 10 business days earlier.
    PrItem askedShape({
      required List<PrComment> comments,
      List<PrReview> allReviews = const [],
      List<String> requestedReviewers = const ['LongCatIsLooong', 'reidbaker'],
      List<String> requestedTeams = const [],
      bool isDraft = false,
      DateTime? headCommitDate,
      String mergeable = 'CONFLICTING',
    }) => pr(
      repo: 'flutter/packages',
      author: 'stranger',
      isDraft: isDraft,
      mergeable: mergeable,
      ciStatus: CiStatus.failing,
      totalCheckCount: 3,
      failingChecks: ['analyze'],
      requestedReviewers: requestedReviewers,
      requestedTeams: requestedTeams,
      headCommitDate: headCommitDate,
      latestReviews: [
        review('mdebbar', 'APPROVED', DateTime(2026, 1, 6)),
        review('stuartmorgan-g', 'APPROVED', DateTime(2026, 1, 7)),
        review('vashworth', 'COMMENTED', DateTime(2026, 1, 8)),
      ],
      allReviews: allReviews,
      recentComments: comments,
    );

    test('a direct ask outranks conflicts and failing CI', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          comments: [
            comment(
              'cbracken',
              '/cc @reidbaker for Android review',
              DateTime(2026, 1, 14, 9),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.explicitlyAsked);
      expect(item.businessDaysElapsed, 1);
      expect(item.reason, contains('cbracken asked for your review'));
      expect(item.reason, contains('2 approvals from others'));
      expect(item.reason, contains('merge conflicts'));
      expect(item.reason, contains('CI failing'));
    });

    test('fires at the window edge and not one day past it', () {
      PrItem at(DateTime when) =>
          askedShape(comments: [comment('cbracken', '@reidbaker ptal', when)]);
      expect(
        classifier()
            .classifyReviewQueue(at(DateTime(2026, 1, 1, 10)), kConfig)
            .tier,
        ReviewQueueTier.explicitlyAsked,
      );
      expect(
        classifier()
            .classifyReviewQueue(at(DateTime(2025, 12, 31, 10)), kConfig)
            .tier,
        ReviewQueueTier.other,
      );
    });

    test('a mention you already reviewed after does not fire', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          requestedReviewers: const ['LongCatIsLooong'],
          comments: [
            comment('cbracken', '@reidbaker ptal', DateTime(2026, 1, 12)),
          ],
          allReviews: [review('reidbaker', 'COMMENTED', DateTime(2026, 1, 13))],
          headCommitDate: DateTime(2026, 1, 10),
        ),
        kConfig,
      );
      expect(item.tier, isNot(ReviewQueueTier.explicitlyAsked));
    });

    test('ignores mentions written by you or by bots', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          comments: [
            comment(
              'reidbaker-agent',
              '@reidbaker ptal',
              DateTime(2026, 1, 14),
            ),
            comment(
              'github-actions[bot]',
              'Ping @reidbaker',
              DateTime(2026, 1, 14),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.other);
    });

    test('re-review ready still outranks the ask', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          comments: [
            comment('cbracken', '@reidbaker ptal', DateTime(2026, 1, 14)),
          ],
          allReviews: [review('reidbaker', 'COMMENTED', DateTime(2026, 1, 12))],
          headCommitDate: DateTime(2026, 1, 13),
          mergeable: 'MERGEABLE',
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.reReviewReady);
    });

    test('an ask outranks a re-review the author still owes work on', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          comments: [
            comment('cbracken', '@reidbaker ptal', DateTime(2026, 1, 14)),
          ],
          allReviews: [review('reidbaker', 'COMMENTED', DateTime(2026, 1, 12))],
          headCommitDate: DateTime(2026, 1, 13),
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.explicitlyAsked);
    });

    test('lifts a team-only draft when you are asked by name', () {
      final item = classifier().classifyReviewQueue(
        askedShape(
          isDraft: true,
          requestedReviewers: const [],
          requestedTeams: const ['flutter/android-reviewers'],
          comments: [
            comment(
              'cbracken',
              '@reidbaker early look?',
              DateTime(2026, 1, 14),
            ),
          ],
        ),
        kConfig,
      );
      expect(item.tier, ReviewQueueTier.explicitlyAsked);
      expect(item.reason, contains('draft'));
    });
  });

  group('TriageEngine', () {
    late MemoryFileSystem fs;

    setUp(() {
      fs = MemoryFileSystem();
      fs.file('/config.yaml')
        ..createSync(recursive: true)
        ..writeAsStringSync('accounts:\n  - reidbaker\n');
    });

    Future<TriageResult> run({
      List<PrItem> authored = const [],
      List<PrItem> reviews = const [],
      bool truncated = false,
      int topCount = 3,
      String? configPath = '/config.yaml',
    }) {
      return TriageEngine(
        fs: fs,
        fetcher: _FakeFetcher(
          authored: authored,
          reviews: reviews,
          truncated: truncated,
        ),
        classifier: classifier(),
        teamResolver: _FakeResolver(fs, const {}),
      ).runTriage(
        configPath: configPath,
        topCount: topCount,
        refreshMergeable: false,
      );
    }

    test('caps each highlight list at topCount', () async {
      final result = await run(
        authored: [for (var i = 0; i < 6; i++) pr(number: i)],
        reviews: [
          for (var i = 0; i < 6; i++) pr(number: 100 + i, author: 'stranger'),
        ],
      );
      expect(result.myWork, hasLength(6));
      expect(result.topMyWork, hasLength(3));
      expect(result.topReviewQueue, hasLength(3));
    });

    test('drops self-authored PRs from the review queue', () async {
      final result = await run(
        reviews: [
          pr(number: 1, author: 'reidbaker'),
          pr(number: 2, author: 'stranger'),
        ],
      );
      expect(result.reviewQueue.map((i) => i.pr.number), [2]);
    });

    test(
      'reports truncation so a partial queue is not read as complete',
      () async {
        final result = await run(authored: [pr()], truncated: true);
        expect(result.truncated, isTrue);
        expect(result.toJson()['truncated'], isTrue);
      },
    );

    test('surfaces config warnings', () async {
      final result = await run(configPath: '/missing.yaml');
      expect(result.warnings, isNotEmpty);
    });

    test('warns when org membership cannot be resolved', () async {
      fs
          .file('/config.yaml')
          .writeAsStringSync(
            'accounts:\n  - reidbaker\nteam_orgs:\n  - flutter\n',
          );
      final result = await run();
      expect(result.warnings.any((w) => w.contains('read:org')), isTrue);
    });

    test('promotes teammates once org membership resolves', () async {
      fs
          .file('/config.yaml')
          .writeAsStringSync(
            'accounts:\n  - reidbaker\nteam_orgs:\n  - flutter\n',
          );
      final result = await TriageEngine(
        fs: fs,
        fetcher: _FakeFetcher(
          reviews: [
            pr(
              author: 'gmackall',
              ciStatus: CiStatus.passing,
              totalCheckCount: 3,
            ),
          ],
        ),
        classifier: classifier(),
        teamResolver: _FakeResolver(fs, const {'gmackall'}),
      ).runTriage(configPath: '/config.yaml', refreshMergeable: false);

      expect(result.reviewQueue.single.tier, ReviewQueueTier.teamReviewRequest);
      expect(result.warnings, isEmpty);
    });

    test('throws when no account can be determined', () {
      expect(
        () => TriageEngine(
          fs: MemoryFileSystem(),
          fetcher: _FakeFetcher(currentUser: null),
          classifier: classifier(),
          teamResolver: _FakeResolver(fs, const {}),
        ).runTriage(configPath: null, refreshMergeable: false),
        throwsA(isA<StateError>()),
      );
    });

    test('top lists serialize as compact references', () async {
      final result = await run(authored: [pr(number: 42)]);
      final json = result.toJson();
      final top = (json['top_my_work'] as List).single as Map;
      expect(top['number'], 42);
      expect(top.containsKey('action_prompt'), isTrue);
      // Full PR payloads belong in my_work, not in the highlights.
      expect(top.containsKey('pr'), isFalse);
    });

    test('triages only requested prSpecs and partitions by author', () async {
      final result =
          await TriageEngine(
            fs: fs,
            fetcher: _FakeFetcher(
              specific: [
                pr(number: 10, author: 'reidbaker'),
                pr(number: 20, author: 'someone-else'),
              ],
            ),
            classifier: classifier(),
            teamResolver: _FakeResolver(fs, const {}),
          ).runTriage(
            configPath: '/config.yaml',
            prSpecs: [
              PrSpec.parse('flutter/flutter#10'),
              PrSpec.parse('https://github.com/flutter/flutter/pull/20'),
            ],
            refreshMergeable: false,
          );

      expect(result.myWork.single.pr.number, 10);
      expect(result.reviewQueue.single.pr.number, 20);
      expect(result.truncated, isFalse);
    });
  });

  group('PrSpec.parse', () {
    test('parses owner/repo#number and GitHub URLs', () {
      final short = PrSpec.parse('flutter/flutter#193693');
      expect(short.repo, 'flutter/flutter');
      expect(short.number, 193693);

      final url = PrSpec.parse(
        'https://github.com/google/skills_lint.dart/pull/103/files',
      );
      expect(url.repo, 'google/skills_lint.dart');
      expect(url.number, 103);
    });

    test('rejects bare numbers or malformed strings', () {
      expect(() => PrSpec.parse('193693'), throwsFormatException);
      expect(() => PrSpec.parse('flutter#193693'), throwsFormatException);
      expect(() => PrSpec.parse('o/..#1'), throwsFormatException);
      expect(() => PrSpec.parse('o/r#0'), throwsFormatException);
    });
  });

  group('GitHub search query construction', () {
    test('emits one query per account', () async {
      // Search qualifiers are ANDed with no grouping syntax, so
      // "author:a author:b" is an intersection and matches nothing.
      final runner = _RecordingRunner();
      await GitHubPrFetcher(runner: runner.call)
          .fetchAuthored(authors: ['reidbaker', 'reidbaker-agent'], limit: 10);
      final queries = runner.queries;
      expect(queries, hasLength(2));
      expect(queries[0], endsWith('author:reidbaker'));
      expect(queries[1], endsWith('author:reidbaker-agent'));
      expect(
        queries.any((q) => q.contains('author:reidbaker author:')),
        isFalse,
      );
    });

    test('clamps the page size to GitHub\'s cap', () async {
      // first: 101 returns EXCESSIVE_PAGINATION and kills the whole run.
      final runner = _RecordingRunner();
      await GitHubPrFetcher(runner: runner.call)
          .fetchAuthored(authors: ['reidbaker'], limit: 500);
      expect(runner.lastArgs, contains('limit=$kMaxSearchPageSize'));
    });

    test(
      'surfaces GraphQL errors instead of returning an empty queue',
      () async {
        final runner = _RecordingRunner(
          response: '{"errors":[{"message":"Bad credentials"}]}',
        );
        await expectLater(
          GitHubPrFetcher(runner: runner.call)
              .fetchAuthored(authors: ['reidbaker'], limit: 10),
          throwsA(
            isA<FormatException>().having(
              (e) => e.message,
              'message',
              allOf(contains('Bad credentials'), contains('author:reidbaker')),
            ),
          ),
        );
      },
    );

    test(
      'reports truncation when GitHub has more matches than requested',
      () async {
        final runner = _RecordingRunner(
          response: '{"data":{"search":{"issueCount":137,"nodes":[]}}}',
        );
        final result = await GitHubPrFetcher(runner: runner.call)
            .fetchAuthored(authors: ['reidbaker'], limit: 10);
        expect(result.truncated, isTrue);
      },
    );

    test('includes assignee only when asked', () async {
      final plain = _RecordingRunner();
      await GitHubPrFetcher(runner: plain.call)
          .fetchReviewQueue(reviewers: ['reidbaker'], limit: 10);
      expect(plain.queries, hasLength(1));

      final both = _RecordingRunner();
      await GitHubPrFetcher(runner: both.call).fetchReviewQueue(
        reviewers: ['reidbaker'],
        limit: 10,
        includeAssignee: true,
      );
      expect(both.queries, hasLength(2));
      expect(both.queries.any((q) => q.contains('assignee:')), isTrue);
    });

    test('fetches specific PR specs by repo and number', () async {
      final runner = _RecordingRunner();
      await GitHubPrFetcher(runner: runner.call)
          .fetchSpecificPrs([PrSpec.parse('flutter/flutter#193693')]);
      expect(runner.queries, ['searchQuery=repo:flutter/flutter is:pr 193693']);
    });
  });

  group('Base commit staleness config and matching', _staleBaseConfigTests);
  group('My Work: stale base commit warning', _staleBaseClassifierTests);
  group('GitHubPrFetcher.resolveBaseCommitDates', _resolveBaseCommitDateTests);

  group('Tier ranks', () {
    test('ReviewQueueTier preserves canonical priority order and ranks', () {
      expect(ReviewQueueTier.values.map((t) => t.name).toList(), [
        'reReviewReady',
        'explicitlyAsked',
        'teamReviewRequest',
        'cleanExternalPr',
        'waitingOnAuthor',
        'draftReview',
        'coReviewerStalled',
        'blockedExternalPr',
        'nonPrimaryRepoReview',
        'forkOrPocReview',
        'other',
        'teamOnlyRequest',
      ]);
      expect(ReviewQueueTier.reReviewReady.rank, 1);
      expect(ReviewQueueTier.teamOnlyRequest.rank, 12);
      expect(MyWorkTier.byName('readytomerge'), MyWorkTier.readyToMerge);
      expect(
        ReviewQueueTier.byName('TEAMONLYREQUEST'),
        ReviewQueueTier.teamOnlyRequest,
      );
    });
  });
}

/// Fetcher stub that returns canned queues without touching the network.
class _FakeFetcher extends GitHubPrFetcher {
  _FakeFetcher({
    this.authored = const [],
    this.reviews = const [],
    this.specific = const [],
    this.truncated = false,
    this.currentUser = 'reidbaker',
  }) : super(runner: _unreachableRunner);

  final List<PrItem> authored;
  final List<PrItem> reviews;
  final List<PrItem> specific;
  final bool truncated;
  final String? currentUser;

  @override
  Future<String?> getCurrentUser() async => currentUser;

  @override
  Future<PrSearchResult> fetchAuthored({
    required List<String> authors,
    int limit = 50,
  }) async => PrSearchResult(items: authored, truncated: truncated);

  @override
  Future<PrSearchResult> fetchReviewQueue({
    required List<String> reviewers,
    int limit = 50,
    bool includeAssignee = false,
  }) async => PrSearchResult(items: reviews);

  @override
  Future<List<PrItem>> fetchSpecificPrs(List<PrSpec> specs) async => specific;

  @override
  Future<List<PrItem>> refreshUnknownMergeable(
    List<PrItem> items, {
    Duration delay = Duration.zero,
  }) async => items;
}

/// Fails the test rather than shelling out if a stub misses an override.
Future<ProcessResult> _unreachableRunner(String _, List<String> args) async {
  throw StateError('Unexpected process call: gh ${args.join(' ')}');
}

/// Team resolver stub; an empty set stands in for a token without read:org.
class _FakeResolver extends TeamResolver {
  _FakeResolver(FileSystem fs, this.members)
    : super(fs: fs, runner: _unreachableRunner);

  final Set<String> members;

  @override
  Future<Set<String>> resolveMembers(
    List<String> orgs, {
    String? cachePath,
  }) async => members;
}

/// Captures the arguments passed to `gh` so query construction can be asserted
/// without a network round trip.
class _RecordingRunner {
  _RecordingRunner({this.response = '{"data":{"search":{"nodes":[]}}}'});

  final String response;
  final List<List<String>> calls = [];

  List<String> get lastArgs => calls.last;

  /// Every `searchQuery=` payload seen, in call order.
  List<String> get queries => [
    for (final args in calls)
      args.firstWhere(
        (a) => a.startsWith('searchQuery='),
        orElse: () => args.join(' '),
      ),
  ];

  Future<ProcessResult> call(String executable, List<String> args) async {
    calls.add(args);
    return ProcessResult(0, 0, response, '');
  }
}

void _staleBaseConfigTests() {
  test('reads max_base_commit_age_days with defaults and empty override', () {
    final defaults = TriageConfig.fromYamlString('accounts: [me]');
    expect(defaults.maxBaseCommitAgeDays, kDefaultMaxBaseCommitAgeDays);
    expect(
      defaults.toJson()['max_base_commit_age_days'],
      kDefaultMaxBaseCommitAgeDays,
    );

    final custom = TriageConfig.fromYamlString('''
accounts: [me]
max_base_commit_age_days:
  flutter/packages/main: 10
  org/repo: 14
''');
    expect(custom.maxBaseCommitAgeDays, {
      'flutter/packages/main': 10,
      'org/repo': 14,
    });
    expect(
      custom.withTeamMembers(['x']).maxBaseCommitAgeDays,
      custom.maxBaseCommitAgeDays,
    );

    final camel = TriageConfig.fromYamlString(
      'accounts: [me]\nmaxBaseCommitAgeDays:\n  org/repo/main: 5\n',
    );
    expect(camel.maxBaseCommitAgeDays, {'org/repo/main': 5});

    // Explicit empty map turns the check off instead of restoring defaults.
    final disabled = TriageConfig.fromYamlString(
      'accounts: [me]\nmax_base_commit_age_days: {}\n',
    );
    expect(disabled.maxBaseCommitAgeDays, isEmpty);
  });

  test('rejects malformed max_base_commit_age_days entries', () {
    for (final yaml in [
      'accounts: [me]\nmax_base_commit_age_days: 7\n',
      'accounts: [me]\nmax_base_commit_age_days:\n  flutter: 7\n',
      'accounts: [me]\nmax_base_commit_age_days:\n  flutter/flutter/: 7\n',
      'accounts: [me]\nmax_base_commit_age_days:\n  flutter/flutter/main: 0\n',
      'accounts: [me]\nmax_base_commit_age_days:\n  flutter/flutter/main: -2\n',
      'accounts: [me]\nmax_base_commit_age_days:\n  flutter/flutter/main: "7"\n',
    ]) {
      expect(
        () => TriageConfig.fromYamlString(yaml),
        throwsA(isA<FormatException>()),
        reason: yaml,
      );
    }
  });

  test('matches exact repo/branch first and falls back to repo-wide limit', () {
    const config = TriageConfig(
      accounts: ['me'],
      maxBaseCommitAgeDays: {
        'flutter/flutter/master': 7,
        'flutter/flutter': 14,
        'org/repo/release/1.0': 21,
      },
    );
    expect(config.maxBaseCommitAgeDaysFor('Flutter/Flutter', 'master'), 7);
    expect(config.maxBaseCommitAgeDaysFor('flutter/flutter', 'other'), 14);
    expect(config.maxBaseCommitAgeDaysFor('flutter/flutter', null), 14);
    expect(config.maxBaseCommitAgeDaysFor('org/repo', 'release/1.0'), 21);
    expect(config.maxBaseCommitAgeDaysFor('org/repo', 'main'), isNull);
    expect(
      kConfig.maxBaseCommitAgeDaysFor(
        'flutter/flutter',
        'flutter-3.41-candidate.0',
      ),
      isNull,
    );
    expect(kConfig.maxBaseCommitAgeDaysFor('flutter/packages', 'main'), isNull);
    expect(kConfig.maxBaseCommitAgeDaysFor('flutter/cocoon', 'main'), 30);
  });
}

void _staleBaseClassifierTests() {
  PrItem readyPr({
    String repo = 'flutter/flutter',
    String? baseRefName = 'master',
    DateTime? baseCommitDate,
  }) => pr(
    repo: repo,
    reviewDecision: 'APPROVED',
    ciStatus: CiStatus.passing,
    totalCheckCount: 12,
    baseRefName: baseRefName,
    baseCommitDate: baseCommitDate,
  );

  test('is clean when base commit is newer than 7 days', () {
    final item = classifier().classifyMyWork(
      readyPr(
        baseCommitDate: kNow.subtract(
          const Duration(days: 6, hours: 23, minutes: 59, seconds: 59),
        ),
      ),
      kConfig,
    );
    expect(item.tier, MyWorkTier.readyToMerge);
    expect(item.actionPrompt, '[Action: Merge]');
    expect(item.warnings, isEmpty);
    expect(item.reason, isNot(contains('base commit')));
    expect(item.toJson().containsKey('warnings'), isFalse);
    expect(item.toRefJson().containsKey('warnings'), isFalse);
  });

  test('warns at the exact 7-day boundary, matching cocoon', () {
    final item = classifier().classifyMyWork(
      readyPr(baseCommitDate: kNow.subtract(const Duration(days: 7))),
      kConfig,
    );
    expect(item.tier, MyWorkTier.readyToMerge);
    expect(item.actionPrompt, '[Action: Merge latest master before merging]');
    expect(item.warnings.single, contains('7 days old'));
    expect(
      item.warnings.single,
      contains('limit: 7 days for flutter/flutter/master'),
    );
    expect(item.reason, contains('warning: base commit is 7 days old'));
  });

  test(
    'warns when base commit is older than 7 days and serializes warnings',
    () {
      final baseDate = kNow.toUtc().subtract(
        const Duration(days: 12, hours: 3),
      );
      final item = classifier().classifyMyWork(
        readyPr(baseCommitDate: baseDate),
        kConfig,
      );
      expect(item.tier, MyWorkTier.readyToMerge);
      expect(item.actionPrompt, '[Action: Merge latest master before merging]');
      expect(item.warnings.single, contains('12 days old'));
      expect(item.toJson()['warnings'], item.warnings);
      expect(item.toRefJson()['warnings'], item.warnings);
      expect(item.pr.toJson()['base_ref_name'], 'master');
      expect(item.pr.toJson()['base_commit_date'], baseDate.toIso8601String());
    },
  );

  test('warns on other My Work tiers without replacing their action', () {
    final item = classifier().classifyMyWork(
      pr(
        author: 'reidbaker-agent',
        reviewDecision: 'REVIEW_REQUIRED',
        ciStatus: CiStatus.passing,
        totalCheckCount: 5,
        baseRefName: 'master',
        baseCommitDate: kNow.subtract(const Duration(days: 9)),
      ),
      kConfig,
    );
    expect(item.tier, MyWorkTier.awaitingOwnReview);
    expect(item.actionPrompt, '[Action: Review & approve agent PR]');
    expect(item.warnings.single, contains('9 days old'));
    expect(item.reason, contains('base commit is 9 days old'));
  });

  test('warns on clean drafts ready for review', () {
    final item = classifier().classifyMyWork(
      pr(
        isDraft: true,
        ciStatus: CiStatus.passing,
        totalCheckCount: 5,
        baseRefName: 'master',
        baseCommitDate: kNow.subtract(const Duration(days: 8)),
      ),
      kConfig,
    );
    expect(item.tier, MyWorkTier.draftReadyForReview);
    expect(item.warnings.single, contains('8 days old'));
  });

  test(
    'does not warn on unconfigured repos, release branches, or missing dates',
    () {
      final old = kNow.subtract(const Duration(days: 40));
      final cases = [
        readyPr(baseRefName: 'flutter-3.41-candidate.0', baseCommitDate: old),
        readyPr(
          repo: 'flutter/packages',
          baseRefName: 'main',
          baseCommitDate: old,
        ),
        readyPr(
          repo: 'dart-lang/sdk',
          baseRefName: 'main',
          baseCommitDate: old,
        ),
        readyPr(baseRefName: 'master', baseCommitDate: null),
        readyPr(
          repo: 'flutter/cocoon',
          baseRefName: 'main',
          baseCommitDate: kNow.subtract(const Duration(days: 29)),
        ),
      ];
      for (final candidate in cases) {
        final item = classifier().classifyMyWork(candidate, kConfig);
        expect(
          item.warnings,
          isEmpty,
          reason: '${candidate.repo}/${candidate.baseRefName}',
        );
        expect(item.actionPrompt, '[Action: Merge]');
      }
    },
  );

  test(
    'warns on flutter/cocoon at 30 days and supports repo-wide fallback',
    () {
      final cocoon = classifier().classifyMyWork(
        readyPr(
          repo: 'flutter/cocoon',
          baseRefName: 'main',
          baseCommitDate: kNow.subtract(const Duration(days: 30)),
        ),
        kConfig,
      );
      expect(
        cocoon.warnings.single,
        contains('limit: 30 days for flutter/cocoon/main'),
      );

      const repoWide = TriageConfig(
        accounts: ['reidbaker'],
        maxBaseCommitAgeDays: {'flutter/packages': 7},
      );
      final noBranch = classifier().classifyMyWork(
        readyPr(
          repo: 'flutter/packages',
          baseRefName: null,
          baseCommitDate: kNow.subtract(const Duration(days: 8)),
        ),
        repoWide,
      );
      expect(
        noBranch.actionPrompt,
        '[Action: Update branch from base before merging]',
      );
      expect(
        noBranch.warnings.single,
        contains('merge the latest base branch'),
      );
    },
  );

  test('respects pr_overrides annotations and demotions', () {
    const config = TriageConfig(
      accounts: ['reidbaker'],
      prOverrides: {
        'flutter/flutter#1': PrOverride(note: 'Needs release note'),
        'flutter/flutter#2': PrOverride(action: '[Action: Custom]'),
        'flutter/flutter#3': PrOverride(demote: true, note: 'POC'),
      },
    );
    final old = kNow.subtract(const Duration(days: 10));

    final noted = classifier().classifyMyWork(
      pr(
        number: 1,
        reviewDecision: 'APPROVED',
        ciStatus: CiStatus.passing,
        totalCheckCount: 3,
        baseRefName: 'master',
        baseCommitDate: old,
      ),
      config,
    );
    expect(noted.actionPrompt, '[Action: Merge latest master before merging]');
    expect(noted.warnings, hasLength(1));
    expect(noted.reason, contains('Annotated: Needs release note'));

    final customAction = classifier().classifyMyWork(
      pr(
        number: 2,
        reviewDecision: 'APPROVED',
        ciStatus: CiStatus.passing,
        totalCheckCount: 3,
        baseRefName: 'master',
        baseCommitDate: old,
      ),
      config,
    );
    expect(customAction.actionPrompt, '[Action: Custom]');
    expect(customAction.warnings, hasLength(1));

    final demoted = classifier().classifyMyWork(
      pr(number: 3, baseRefName: 'master', baseCommitDate: old),
      config,
    );
    expect(demoted.tier, MyWorkTier.forkOrPoc);
    expect(demoted.warnings, isEmpty);
  });
}

void _resolveBaseCommitDateTests() {
  final shaA = 'a' * 40;
  final shaB = 'b' * 40;

  test('deduplicates targets, skips unconfigured repos/branches, and resolves dates', () async {
    final calls = <List<String>>[];
    Future<ProcessResult> runner(String exe, List<String> args) async {
      calls.add(args);
      return ProcessResult(
        0,
        0,
        jsonEncode({
          'data': {
            'r0': {
              'c0': {'authoredDate': '2026-01-01T00:00:00Z'},
              'c1': {'authoredDate': '2026-01-12T00:00:00Z'},
            },
          },
        }),
        '',
      );
    }

    final fetcher = GitHubPrFetcher(runner: runner);
    final resolved = await fetcher.resolveBaseCommitDates([
      pr(number: 1, baseRefName: 'master', baseRefOid: shaA),
      pr(number: 2, baseRefName: 'master', baseRefOid: shaA.toUpperCase()),
      pr(number: 3, baseRefName: 'main', baseRefOid: shaB),
      pr(
        number: 4,
        baseRefName: 'flutter-3.41-candidate.0',
        baseRefOid: 'c' * 40,
      ),
      pr(
        number: 5,
        repo: 'flutter/packages',
        baseRefName: 'main',
        baseRefOid: 'd' * 40,
      ),
      pr(number: 6, baseRefName: 'master', baseRefOid: 'not-a-sha'),
    ], maxBaseCommitAgeDays: kDefaultMaxBaseCommitAgeDays);

    expect(calls, hasLength(1));
    final queryArg = calls.single.firstWhere((a) => a.startsWith('query='));
    expect(queryArg, contains(shaA));
    expect(queryArg, contains(shaB));
    expect(queryArg, isNot(contains('c' * 40)));
    expect(queryArg, isNot(contains('d' * 40)));
    expect(resolved[0].baseCommitDate, DateTime.utc(2026, 1, 1));
    expect(resolved[1].baseCommitDate, DateTime.utc(2026, 1, 1));
    expect(resolved[2].baseCommitDate, DateTime.utc(2026, 1, 12));
    expect(resolved[3].baseCommitDate, isNull);
    expect(resolved[4].baseCommitDate, isNull);
    expect(resolved[5].baseCommitDate, isNull);
  });

  test(
    'makes zero API calls when no PR matches configured thresholds',
    () async {
      final runner = _RecordingRunner();
      final fetcher = GitHubPrFetcher(runner: runner.call);
      final items = [
        pr(
          number: 1,
          repo: 'dart-lang/sdk',
          baseRefName: 'main',
          baseRefOid: shaA,
        ),
        pr(
          number: 2,
          baseRefName: 'master',
          baseCommitDate: DateTime.utc(2026, 1, 1),
        ),
      ];
      expect(
        await fetcher.resolveBaseCommitDates(
          items,
          maxBaseCommitAgeDays: kDefaultMaxBaseCommitAgeDays,
        ),
        same(items),
      );
      expect(runner.calls, isEmpty);
    },
  );

  test('degrades gracefully when the GraphQL lookup fails', () async {
    Future<ProcessResult> failingRunner(String _, List<String> _) async =>
        ProcessResult(0, 1, '', 'HTTP 502');
    final fetcher = GitHubPrFetcher(runner: failingRunner);
    final items = [pr(number: 1, baseRefName: 'master', baseRefOid: shaA)];
    final resolved = await fetcher.resolveBaseCommitDates(
      items,
      maxBaseCommitAgeDays: kDefaultMaxBaseCommitAgeDays,
    );
    expect(resolved.single.baseCommitDate, isNull);
  });

  test('batches more than 25 unique targets across GraphQL requests', () async {
    var callCount = 0;
    Future<ProcessResult> runner(String exe, List<String> args) async {
      callCount++;
      final queryArg = args.firstWhere((a) => a.startsWith('query='));
      final matches = RegExp(r'c(\d+):').allMatches(queryArg);
      return ProcessResult(
        0,
        0,
        jsonEncode({
          'data': {
            'r0': {
              for (final m in matches)
                'c${m.group(1)}': {'authoredDate': '2026-01-01T00:00:00Z'},
            },
          },
        }),
        '',
      );
    }

    final items = [
      for (var i = 0; i < 27; i++)
        pr(
          number: i + 1,
          baseRefName: 'master',
          baseRefOid: i.toRadixString(16).padLeft(40, '0'),
        ),
    ];
    final resolved = await GitHubPrFetcher(runner: runner)
        .resolveBaseCommitDates(
          items,
          maxBaseCommitAgeDays: kDefaultMaxBaseCommitAgeDays,
        );
    expect(callCount, 2);
    expect(
      resolved.every((p) => p.baseCommitDate == DateTime.utc(2026, 1, 1)),
      isTrue,
    );
  });

  test(
    'TriageEngine resolves base commit dates and surfaces stale warnings',
    () async {
      final fs = MemoryFileSystem();
      fs.file('/config.yaml')
        ..createSync(recursive: true)
        ..writeAsStringSync('accounts:\n  - reidbaker\n');

      Future<ProcessResult> runner(String exe, List<String> args) async {
        final queryArg = args.firstWhere((a) => a.startsWith('query='));
        if (queryArg.contains('search(query:')) {
          return ProcessResult(
            0,
            0,
            jsonEncode({
              'data': {
                'search': {
                  'issueCount': 1,
                  'nodes': [
                    {
                      'number': 196738,
                      'title': 'Plugin build types',
                      'url': 'https://github.com/flutter/flutter/pull/196738',
                      'repository': {'nameWithOwner': 'flutter/flutter'},
                      'author': {'login': 'reidbaker'},
                      'isDraft': false,
                      'mergeable': 'MERGEABLE',
                      'reviewDecision': 'APPROVED',
                      'baseRefName': 'master',
                      'baseRefOid': shaA,
                      'createdAt': '2026-01-01T00:00:00Z',
                      'updatedAt': '2026-01-14T00:00:00Z',
                      'commits': {
                        'nodes': [
                          {
                            'commit': {
                              'committedDate': '2026-01-14T00:00:00Z',
                              'statusCheckRollup': {
                                'state': 'SUCCESS',
                                'contexts': {'totalCount': 5, 'nodes': []},
                              },
                            },
                          },
                        ],
                      },
                    },
                  ],
                },
              },
            }),
            '',
          );
        }
        return ProcessResult(
          0,
          0,
          jsonEncode({
            'data': {
              'r0': {
                'c0': {
                  'authoredDate': kNow
                      .toUtc()
                      .subtract(const Duration(days: 13))
                      .toIso8601String(),
                },
              },
            },
          }),
          '',
        );
      }

      final result =
          await TriageEngine(
            fs: fs,
            fetcher: GitHubPrFetcher(runner: runner),
            classifier: classifier(),
            teamResolver: _FakeResolver(fs, const {}),
          ).runTriage(
            configPath: '/config.yaml',
            prSpecs: [PrSpec.parse('flutter/flutter#196738')],
            refreshMergeable: false,
          );

      final item = result.myWork.single;
      expect(item.tier, MyWorkTier.readyToMerge);
      expect(item.actionPrompt, '[Action: Merge latest master before merging]');
      expect(item.warnings.single, contains('13 days old'));
      expect(result.topMyWork.single.warnings, item.warnings);
    },
  );

  test('TriageEngine preserves both refreshed mergeable state and resolved base dates', () async {
    final fs = MemoryFileSystem();
    fs.file('/config.yaml')
      ..createSync(recursive: true)
      ..writeAsStringSync('accounts:\n  - reidbaker\n');

    final staleDate = kNow.toUtc().subtract(const Duration(days: 10));
    final fetcher = _ConcurrentResolveFetcher(
      authored: [
        pr(
          number: 1,
          reviewDecision: 'APPROVED',
          mergeable: 'UNKNOWN',
          ciStatus: CiStatus.passing,
          totalCheckCount: 5,
          baseRefName: 'master',
          baseRefOid: shaA,
        ),
        pr(
          number: 2,
          reviewDecision: 'APPROVED',
          mergeable: 'UNKNOWN',
          ciStatus: CiStatus.passing,
          totalCheckCount: 5,
          baseRefName: 'master',
          baseRefOid: shaB,
        ),
      ],
      mergeableByNumber: const {1: 'CONFLICTING', 2: 'MERGEABLE'},
      baseDateByNumber: {1: staleDate, 2: staleDate},
    );

    final result = await TriageEngine(
      fs: fs,
      fetcher: fetcher,
      classifier: classifier(),
      teamResolver: _FakeResolver(fs, const {}),
    ).runTriage(configPath: '/config.yaml', refreshMergeable: true);

    final byNumber = {for (final item in result.myWork) item.pr.number: item};
    expect(byNumber[1]!.pr.mergeable, 'CONFLICTING');
    expect(byNumber[1]!.tier, isNot(MyWorkTier.readyToMerge));
    expect(byNumber[1]!.warnings.single, contains('10 days old'));

    expect(byNumber[2]!.pr.mergeable, 'MERGEABLE');
    expect(byNumber[2]!.tier, MyWorkTier.readyToMerge);
    expect(
      byNumber[2]!.actionPrompt,
      '[Action: Merge latest master before merging]',
    );
    expect(byNumber[2]!.warnings.single, contains('10 days old'));
  });
}

class _ConcurrentResolveFetcher extends _FakeFetcher {
  _ConcurrentResolveFetcher({
    required super.authored,
    required this.mergeableByNumber,
    required this.baseDateByNumber,
  });

  final Map<int, String> mergeableByNumber;
  final Map<int, DateTime> baseDateByNumber;

  @override
  Future<List<PrItem>> refreshUnknownMergeable(
    List<PrItem> items, {
    Duration delay = Duration.zero,
  }) async => [
    for (final item in items)
      if (mergeableByNumber[item.number] case final String state)
        item.withMergeable(state)
      else
        item,
  ];

  @override
  Future<List<PrItem>> resolveBaseCommitDates(
    List<PrItem> items, {
    required Map<String, int> maxBaseCommitAgeDays,
  }) async => [
    for (final item in items)
      if (baseDateByNumber[item.number] case final DateTime date)
        item.withBaseCommitDate(date)
      else
        item,
  ];
}
