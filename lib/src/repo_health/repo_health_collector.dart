import 'dart:convert';
import 'dart:io';

import 'package:path/path.dart' as p;

import '../pr_triage/github_fetcher.dart'
    show CommandRunner, defaultCommandRunner;
import 'repo_health_ownership.dart';
import 'repo_health_stats.dart';

/// How many items each `gh ... list` call fetches before it stops.
const int kListLimit = 1000;

/// How many CI runs to sample.
const int kRunLimit = 400;

/// Thrown when a `git` or `gh` call fails or returns unreadable output.
final class RepoHealthException implements Exception {
  /// Creates an exception for [command] with its [detail].
  const RepoHealthException(this.command, this.detail);

  /// The command that failed.
  final String command;

  /// Its stderr, or why its output could not be read.
  final String detail;

  @override
  String toString() => '$command failed: ${detail.trim()}';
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
    required this.ownership,
    required this.truncated,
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

  /// Ownership per piece, busiest first.
  final List<PieceOwnership> ownership;

  /// The lists that hit their fetch limit, so their numbers undercount.
  final List<String> truncated;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'repo': repo,
    'generated_at': generatedAt.toUtc().toIso8601String(),
    'window_days': windowDays,
    'truncated': truncated,
    'releases': releases.toJson(),
    'prs': prs.toJson(),
    'issues': issues.toJson(),
    'ci': ci.toJson(),
    'coverage_gates': coverageGates,
    'ownership': [for (final o in ownership) o.toJson()],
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

  /// Collects every metric. [windowDays] bounds PRs, issues and commits;
  /// [workflow] limits CI runs to one workflow file when set. Each immediate
  /// subdirectory of each [pieceRoots] entry (repo-relative; `.` for the top
  /// level) is one piece for ownership.
  Future<RepoHealthReport> collect({
    int windowDays = 180,
    String? workflow,
    List<String> pieceRoots = const ['.'],
  }) async {
    final since = _now.subtract(Duration(days: windowDays));
    final day = since.toIso8601String().substring(0, 10);
    final prs = await _ghList(['pr', ..._windowArgs(day), _prFields]);
    final issues = await _ghList(['issue', ..._windowArgs(day), _issueFields]);
    final open = await _ghList([
      'issue', 'list', '-R', repo, '--state', 'open', //
      '--limit', '$kListLimit', '--json', 'createdAt',
    ]);
    final runs = await _ghList([
      'run', 'list', '-R', repo, '--limit', '$kRunLimit', //
      '--json', 'conclusion,createdAt,updatedAt',
      if (workflow != null) ...['--workflow', workflow],
    ]);
    return RepoHealthReport(
      repo: repo,
      generatedAt: _now,
      windowDays: windowDays,
      releases: await _releases(),
      prs: PrStats.from(prs, since: since),
      issues: IssueStats.from(
        issues,
        openIssues: open,
        openNow: await _openIssueCount(),
        since: since,
      ),
      ci: CiStats.from(runs),
      coverageGates: _coverageGates(),
      ownership: await _ownership(pieceRoots, prs: prs, since: since),
      truncated: [
        if (prs.length >= kListLimit) 'prs',
        if (issues.length >= kListLimit) 'issues',
        if (open.length >= kListLimit) 'open_by_month',
        if (runs.length >= kRunLimit) 'ci',
      ],
    );
  }

  static const _prFields = 'number,author,createdAt,mergedAt,reviews';
  static const _issueFields = 'number,author,createdAt,closedAt';

  /// `list` arguments that fetch only items created on or after [day]
  /// server-side, followed by `--json` (the caller appends the fields).
  List<String> _windowArgs(String day) => [
    'list', '-R', repo, '--state', 'all', '--limit', '$kListLimit', //
    '--search', 'created:>=$day', '--json',
  ];

  Future<int> _openIssueCount() async {
    final decoded = await _ghJson([
      'api', '-X', 'GET', 'search/issues', //
      '-f', 'q=repo:$repo is:issue is:open', '-f', 'per_page=1',
    ]);
    return decoded is Map && decoded['total_count'] is int
        ? decoded['total_count'] as int
        : 0;
  }

  Future<ReleaseStats> _releases() async {
    final tags = <DatedTag>[
      for (final line in LineSplitter.split(
        await _git([
          'for-each-ref',
          '--format=%(refname:short) %(creatordate:iso-strict)',
          'refs/tags',
        ]),
      ))
        if (line.split(' ') case [final name, final date])
          if (DateTime.tryParse(date) case final d?) (name: name, date: d),
    ];
    final base = await _baseTag();
    final dates = base == null
        ? const <DateTime>[]
        : [
            for (final line in LineSplitter.split(
              await _git([
                'log',
                '--first-parent',
                '--format=%cI',
                '$base..HEAD',
              ]),
            ))
              ?DateTime.tryParse(line),
          ];
    return ReleaseStats.from(
      tags,
      now: _now,
      baseTag: base,
      unreleasedCommits: dates.length,
      oldestUnreleased: dates.isEmpty
          ? null
          : dates.reduce((a, b) => a.isBefore(b) ? a : b),
    );
  }

  /// The latest tag reachable from HEAD, or null when there is none.
  Future<String?> _baseTag() async {
    final result = await _runSafely('git', [
      '-C', clonePath, 'describe', '--tags', '--abbrev=0', 'HEAD', //
    ]);
    return result.exitCode == 0 ? '${result.stdout}'.trim() : null;
  }

  Future<List<PieceOwnership>> _ownership(
    List<String> roots, {
    required List<Map<String, Object?>> prs,
    required DateTime since,
  }) async {
    final pieces = _pieces(roots);
    final commits = parseGitLog(
      await _git([
        'log', '--first-parent', '--since=${since.toIso8601String()}', //
        '--format=%x1e%an%x1f%cI%x1f%s', '--name-only',
      ]),
    );
    final lastTouched = <String, DateTime?>{
      for (final piece in pieces)
        piece: DateTime.tryParse(
          (await _git([
            'log', '-1', '--format=%cI', '--', ':(glob)$piece', //
          ])).trim(),
        ),
    };
    return ownershipOf(
      pieces,
      commits: commits,
      reviewersByPr: {
        for (final pr in prs)
          if (pr['number'] case final int n) n: humanReviewersOf(pr),
      },
      lastTouched: lastTouched,
      codeowners: _codeowners(),
      now: _now,
    );
  }

  List<String> _pieces(List<String> roots) => [
    for (final root in roots)
      for (final dir in _subdirectories(root)) dir,
  ]..sort();

  /// Each visible subdirectory of [root], plus `<root>/*` when [root] holds
  /// files directly, so loose files get an owner too.
  List<String> _subdirectories(String root) {
    final dir = Directory(p.normalize(p.join(clonePath, root)));
    if (!dir.existsSync()) {
      throw RepoHealthException('--pieces $root', 'not a directory');
    }
    final rel = p.posix.joinAll(p.split(p.relative(dir.path, from: clonePath)));
    final entries = [
      for (final e in dir.listSync())
        if (!p.basename(e.path).startsWith('.')) e,
    ];
    return [
      for (final d in entries.whereType<Directory>())
        p.posix.join(rel, p.basename(d.path)).replaceFirst(RegExp(r'^\./'), ''),
      if (entries.whereType<File>().isNotEmpty) rel == '.' ? '*' : '$rel/*',
    ];
  }

  List<(String, List<String>)>? _codeowners() {
    for (final path in [
      '.github/CODEOWNERS',
      'CODEOWNERS',
      'docs/CODEOWNERS',
    ]) {
      final f = File(p.join(clonePath, path));
      if (f.existsSync()) return parseCodeowners(f.readAsStringSync());
    }
    return null;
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
    final decoded = await _ghJson(args);
    return [
      if (decoded is List)
        for (final item in decoded)
          if (item is Map<String, Object?>) item,
    ];
  }

  Future<Object?> _ghJson(List<String> args) async {
    final out = await _run('gh', args);
    try {
      return jsonDecode(out);
    } on FormatException catch (e) {
      throw RepoHealthException(_describe('gh', args), e.message);
    }
  }

  Future<String> _run(String exe, List<String> args) async {
    final result = await _runSafely(exe, args);
    if (result.exitCode != 0) {
      throw RepoHealthException(_describe(exe, args), '${result.stderr}');
    }
    return '${result.stdout}';
  }

  Future<ProcessResult> _runSafely(String exe, List<String> args) async {
    try {
      return await _runner(exe, args);
    } on ProcessException catch (e) {
      throw RepoHealthException(_describe(exe, args), e.message);
    }
  }

  static String _describe(String exe, List<String> args) =>
      '$exe ${args.take(3).join(' ')}';
}
