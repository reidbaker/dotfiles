import 'dart:convert';
import 'dart:io';

import 'package:path/path.dart' as p;

import '../pr_triage/github_fetcher.dart'
    show CommandRunner, defaultCommandRunner;
import 'repo_health_stats.dart';

/// Thrown when a `git` or `gh` call fails.
final class RepoHealthException implements Exception {
  /// Creates an exception for [command] with its [stderr].
  const RepoHealthException(this.command, this.stderr);

  /// The command that failed.
  final String command;

  /// What it printed to stderr.
  final String stderr;

  @override
  String toString() => '$command failed: ${stderr.trim()}';
}

/// Every metric the CLI reports.
final class RepoHealthReport {
  /// Creates a report.
  const RepoHealthReport({
    required this.repo,
    required this.generatedAt,
    required this.windowDays,
    required this.releases,
    required this.prs,
    required this.issues,
    required this.ci,
    required this.coverageGates,
  });

  /// `owner/name`.
  final String repo;

  /// When the metrics were collected.
  final DateTime generatedAt;

  /// How many days back the PR and issue windows reach.
  final int windowDays;

  /// Release state.
  final ReleaseStats releases;

  /// PR authorship and review.
  final PrStats prs;

  /// Issue intake and response.
  final IssueStats issues;

  /// CI reliability.
  final CiStats ci;

  /// `path:line: text` for each coverage threshold found in workflows.
  final List<String> coverageGates;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'repo': repo,
    'generated_at': generatedAt.toUtc().toIso8601String(),
    'window_days': windowDays,
    'releases': releases.toJson(),
    'prs': prs.toJson(),
    'issues': issues.toJson(),
    'ci': ci.toJson(),
    'coverage_gates': coverageGates,
  };
}

/// Collects [RepoHealthReport] metrics with read-only `git` and `gh` calls.
final class RepoHealthCollector {
  /// Creates a collector for [repo] (`owner/name`) checked out at [clonePath].
  RepoHealthCollector({
    required this.repo,
    required this.clonePath,
    CommandRunner? runner,
    DateTime? now,
  }) : _runner = runner ?? defaultCommandRunner,
       _now = now ?? DateTime.now().toUtc();

  /// `owner/name`.
  final String repo;

  /// A local clone of [repo] whose HEAD is the default branch.
  final String clonePath;

  final CommandRunner _runner;
  final DateTime _now;

  /// Collects every metric. [windowDays] bounds PRs and issues; [workflow]
  /// limits CI runs to one workflow file when set.
  Future<RepoHealthReport> collect({
    int windowDays = 180,
    String? workflow,
  }) async {
    final since = _now.subtract(Duration(days: windowDays));
    return RepoHealthReport(
      repo: repo,
      generatedAt: _now,
      windowDays: windowDays,
      releases: await _releases(),
      prs: PrStats.from(await _ghList(_prArgs), since: since),
      issues: IssueStats.from(await _ghList(_issueArgs), since: since),
      ci: CiStats.from(await _ghList(_runArgs(workflow))),
      coverageGates: _coverageGates(),
    );
  }

  List<String> get _prArgs => [
    'pr', 'list', '-R', repo, '--state', 'all', '--limit', '1000', //
    '--json', 'number,author,createdAt,mergedAt,reviews',
  ];

  List<String> get _issueArgs => [
    'issue', 'list', '-R', repo, '--state', 'all', '--limit', '1000', //
    '--json', 'number,author,createdAt,closedAt,state',
  ];

  List<String> _runArgs(String? workflow) => [
    'run', 'list', '-R', repo, '--limit', '400', //
    '--json', 'conclusion,createdAt,updatedAt',
    if (workflow != null) ...['--workflow', workflow],
  ];

  Future<ReleaseStats> _releases() async {
    final tagLines = await _git([
      'for-each-ref',
      '--sort=creatordate',
      '--format=%(refname:short) %(creatordate:iso-strict)',
      'refs/tags',
    ]);
    final tags = <DatedTag>[
      for (final line in LineSplitter.split(tagLines))
        if (line.split(' ') case [final name, final date])
          if (DateTime.tryParse(date) case final d?) (name: name, date: d),
    ];
    if (tags.isEmpty) {
      return ReleaseStats.from(tags, now: _now, unreleasedCommits: 0);
    }
    final range = '${tags.last.name}..HEAD';
    final dates = LineSplitter.split(
      await _git(['log', '--reverse', '--format=%cI', range]),
    ).toList();
    return ReleaseStats.from(
      tags,
      now: _now,
      unreleasedCommits: dates.length,
      oldestUnreleased: dates.isEmpty ? null : DateTime.tryParse(dates.first),
    );
  }

  List<String> _coverageGates() {
    final dir = Directory(p.join(clonePath, '.github', 'workflows'));
    if (!dir.existsSync()) return const [];
    final files = dir.listSync().whereType<File>().toList()
      ..sort((a, b) => a.path.compareTo(b.path));
    return [
      for (final f in files)
        for (final (i, line) in f.readAsLinesSync().indexed)
          if (coverageGatePattern.hasMatch(line))
            '${p.relative(f.path, from: clonePath)}:${i + 1}: ${line.trim()}',
    ];
  }

  Future<String> _git(List<String> args) =>
      _run('git', ['-C', clonePath, ...args]);

  Future<List<Map<String, Object?>>> _ghList(List<String> args) async {
    final decoded = jsonDecode(await _run('gh', args));
    return [
      if (decoded is List)
        for (final item in decoded)
          if (item is Map<String, Object?>) item,
    ];
  }

  Future<String> _run(String exe, List<String> args) async {
    final result = await _runner(exe, args);
    if (result.exitCode != 0) {
      throw RepoHealthException(
        '$exe ${args.take(3).join(' ')}',
        '${result.stderr}',
      );
    }
    return '${result.stdout}';
  }
}
