import 'dart:convert';
import 'dart:io';

import 'package:path/path.dart' as p;

import '../process_runner.dart';
import 'repo_health_ownership.dart';
import 'repo_health_stats.dart';

/// How many items each `gh ... list` call fetches before it stops.
const int kListLimit = 1000;

/// GitHub search returns at most this many results per query.
const int _kSearchCap = 1000;

/// Days per search slice when fetching a window of PRs or issues.
const int _kSliceDays = 6;

/// How many CI runs to sample.
const int _kRunLimit = 400;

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
    this.listLimit = kListLimit,
    ProcessRunner? runner,
    DateTime? now,
  }) : _runner = runner ?? Process.run,
       _now = now ?? DateTime.now().toUtc();

  /// `owner/name`.
  final String repo;

  /// A local clone of [repo] whose HEAD is the default branch.
  final String clonePath;

  /// How many items each PR and issue list fetches.
  final int listLimit;

  final ProcessRunner _runner;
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
    final (prs, prsCut) = await _windowList('pr', _prFields, since);
    final (issues, issuesCut) = await _windowList('issue', _issueFields, since);
    final open = await _ghList([
      'issue', 'list', '-R', repo, '--state', 'open', //
      '--limit', '$listLimit', '--json', 'createdAt',
    ]);
    final runs = await _ghList([
      'run', 'list', '-R', repo, '--limit', '$_kRunLimit', //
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
      coverageGates: await _coverageGates(),
      ownership: await _ownership(pieceRoots, prs: prs, since: since),
      truncated: [
        if (prsCut) 'prs',
        if (issuesCut) 'issues',
        if (open.length >= listLimit) 'open_by_month',
        if (runs.length >= _kRunLimit) 'ci',
      ],
    );
  }

  static const _prFields = 'number,author,createdAt,mergedAt,reviews';
  static const _issueFields = 'number,author,createdAt,closedAt';

  /// Fetches `gh <kind> list` items created from [since] to now, in date
  /// slices of [_kSliceDays] so no slice reaches GitHub search's 1000-result
  /// cap. Returns the items (deduplicated by number) and whether any slice
  /// still hit a cap, meaning the list undercounts.
  Future<(List<Map<String, Object?>>, bool)> _windowList(
    String kind,
    String fields,
    DateTime since,
  ) async {
    final cap = listLimit < _kSearchCap ? listLimit : _kSearchCap;
    final byNumber = <Object?, Map<String, Object?>>{};
    var cut = false;
    for (var start = since; !start.isAfter(_now);) {
      final candidateEnd = start.add(const Duration(days: _kSliceDays));
      final end = candidateEnd.isAfter(_now) ? _now : candidateEnd;
      final slice = await _ghList([
        kind, 'list', '-R', repo, '--state', 'all', '--limit', '$cap', //
        '--search', 'created:${_day(start)}..${_day(end)}', '--json', fields,
      ]);
      cut |= slice.length >= cap;
      for (final item in slice) {
        byNumber[item['number']] = item;
      }
      start = end.add(const Duration(days: 1));
    }
    return (byNumber.values.toList(), cut);
  }

  static String _day(DateTime d) => d.toIso8601String().substring(0, 10);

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
    final (pieces, submodules) = await _pieces(roots);
    final commits = parseGitLog(
      await _git([
        'log', '--first-parent', '--no-renames', //
        '--since=${since.toIso8601String()}',
        '--format=$kGitLogFormat', '--name-only',
      ]),
    );
    final lastTouched = <String, DateTime?>{
      for (final piece in pieces)
        piece: DateTime.tryParse(
          (await _git([
            'log', '-1', '--first-parent', '--format=%cI', '--', //
            ':(glob)$piece',
            ..._submoduleExcludes(piece, submodules),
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
      botPrs: {
        for (final pr in prs)
          if ((pr['number'], isBotAuthor(pr['author'])) case (
            final int n,
            true,
          ))
            n,
      },
      lastTouched: lastTouched,
      codeowners: await _codeowners(),
      now: _now,
      submodules: submodules,
    );
  }

  /// Excludes sibling submodules from loose-file `:(glob)` pathspecs so
  /// submodule bumps don't update `*` or `<dir>/*`.
  List<String> _submoduleExcludes(String piece, Set<String> submodules) {
    if (piece != '*' && !piece.endsWith('/*')) return const [];
    return [
      for (final sub in submodules)
        if (inPiece(sub, piece)) ':!$sub',
    ];
  }

  Future<(List<String>, Set<String>)> _pieces(List<String> roots) async {
    final pieces = <String>[];
    final submodules = <String>{};
    for (final root in roots) {
      final (subPieces, subModules) = await _subdirectories(root);
      pieces.addAll(subPieces);
      submodules.addAll(subModules);
    }
    pieces.sort();
    return (pieces, submodules);
  }

  /// Each visible subdirectory or submodule of [root] at HEAD, plus `<root>/*`
  /// when [root] holds files directly, so loose files get an owner too. Reads
  /// the git tree, so a `--no-checkout` or blobless clone works.
  Future<(List<String>, Set<String>)> _subdirectories(String root) async {
    final rel = p.posix.normalize(root);
    final result = await _runSafely('git', [
      '-C', clonePath, 'ls-tree', '-z', 'HEAD', //
      if (rel != '.') '$rel/',
    ]);
    if (result.exitCode != 0 || '${result.stdout}'.trim().isEmpty) {
      throw RepoHealthException('--pieces $root', 'not a directory at HEAD');
    }
    return _parseLsTreeOutput('${result.stdout}', rel);
  }

  static (List<String>, Set<String>) _parseLsTreeOutput(
    String output,
    String rel,
  ) {
    final dirs = <String>[];
    final submodules = <String>{};
    var hasFiles = false;
    for (final line in output.split('\x00')) {
      // `<mode> <type> <sha>\t<path>`
      if (line.split('\t') case [final meta, final path]
          when !p.posix.basename(path).startsWith('.')) {
        switch (meta.split(' ').elementAtOrNull(1)) {
          case 'tree':
            dirs.add(path);
          case 'commit':
            dirs.add(path);
            submodules.add(path);
          default:
            hasFiles = true;
        }
      }
    }
    final loosePiece = rel == '.' ? '*' : '$rel/*';
    return ([...dirs, if (hasFiles) loosePiece], submodules);
  }

  Future<List<(String, List<String>)>?> _codeowners() async {
    for (final path in [
      '.github/CODEOWNERS',
      'CODEOWNERS',
      'docs/CODEOWNERS',
    ]) {
      if (await _show(path) case final text?) return parseCodeowners(text);
    }
    return null;
  }

  Future<List<String>> _coverageGates() async {
    final listing = await _git([
      'ls-tree', '--name-only', 'HEAD', '.github/workflows/', //
    ]);
    final files = LineSplitter.split(listing).toList()..sort();
    return [
      for (final f in files)
        if (await _show(f) case final text?)
          for (final (i, line) in LineSplitter.split(text).indexed)
            if (coverageGatePattern.hasMatch(line))
              '$f:${i + 1}: ${line.trim()}',
    ];
  }

  /// The contents of [path] at HEAD, or null when it does not exist.
  Future<String?> _show(String path) async {
    final result = await _runSafely('git', [
      '-C', clonePath, 'show', 'HEAD:$path', //
    ]);
    return result.exitCode == 0 ? '${result.stdout}' : null;
  }

  Future<String> _git(List<String> args) =>
      _run('git', ['-C', clonePath, '-c', 'core.quotePath=false', ...args]);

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
