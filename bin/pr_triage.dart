import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:dotfiles/src/github_names.dart' show isPrNumber, isRepoName;
import 'package:dotfiles/src/pr_triage/github_fetcher.dart';
import 'package:dotfiles/src/pr_triage/ready_check.dart';
import 'package:dotfiles/src/pr_triage/thread_scanner.dart';
import 'package:dotfiles/src/pr_triage/triage_engine.dart';
import 'package:dotfiles/src/skill_config_path.dart' show findSkillConfig;
import 'package:file/file.dart';
import 'package:file/local.dart';
import 'package:path/path.dart' as p;

Future<void> main(List<String> args) async {
  final parser = _buildParser();
  final opts = _parseArgs(parser, args);
  if (opts == null) return;
  exitCode = await _dispatch(opts);
}

Future<int> _dispatch(ArgResults opts) async {
  final threads = opts.flag('threads');
  final ready = opts.flag('ready');
  if (threads && ready) {
    stderr.writeln('--threads and --ready cannot be used together.');
    return 64;
  }
  if (threads) return runThreads(opts);
  if (ready) return runReady(opts);
  return _runTriage(opts);
}

Future<int> _runTriage(ArgResults opts) async {
  final parsed = _parseTriageOptions(opts);
  if (parsed == null) return 64;

  const fs = LocalFileSystem();
  final configPath =
      opts.option('config') ??
      findSkillConfig(fs, 'pr-triage', homeDir: Platform.environment['HOME']);

  try {
    final result = await TriageEngine(fs: fs).runTriage(
      configPath: configPath,
      topCount: parsed.top,
      limitOverride: parsed.limit,
      prSpecs: parsed.prSpecs,
    );
    _writeOutput(result);
    return 0;
  } catch (e, st) {
    stderr.writeln('Error running PR triage: $e');
    stderr.writeln(st);
    return 1;
  }
}

({int? limit, int top, List<PrSpec> prSpecs})? _parseTriageOptions(
  ArgResults opts,
) {
  final rawLimit = opts.option('limit');
  final limit = _parseInt(rawLimit, 'limit');
  if (rawLimit != null && limit == null) return null;

  final top = _parseInt(opts.option('top'), 'top', minValue: 0);
  if (top == null) return null;

  final prSpecs = _parsePrSpecs(opts.multiOption('pr'));
  if (prSpecs == null) return null;

  return (limit: limit, top: top, prSpecs: prSpecs);
}

ArgParser _buildParser() => ArgParser()
  ..addOption('config', abbr: 'c', help: 'Path to config.yaml.')
  ..addOption('limit', abbr: 'l', help: 'Max PRs to fetch per query (1-100).')
  ..addOption(
    'top',
    abbr: 't',
    defaultsTo: '3',
    help: 'Highlights per queue (0 omits highlights).',
  )
  ..addMultiOption(
    'pr',
    help: 'Specific PR(s) to triage or scan (owner/repo#N, URL, or N with --repo).',
  )
  ..addFlag(
    'threads',
    negatable: false,
    help:
        'List reviewer feedback the agent has not answered '
        '(needs --repo or --pr).',
  )
  ..addFlag(
    'ready',
    negatable: false,
    help:
        'Print READY or NOT READY for each --pr (needs --agent). READY needs '
        'an adversarial-review log entry covering every non-merge commit, no '
        'open inline review thread whose last human comment is not from '
        '--agent or --ignore-author, and no human CHANGES_REQUESTED review. '
        'Each waiting thread is printed with who spoke last, an excerpt, and '
        'how to answer it. Exits 1 if any PR is not ready.',
  )
  ..addOption(
    'review-log',
    help: '--ready: review log path (default ~/.agents/review-log.jsonl).',
  )
  ..addOption('repo', help: '--threads, --ready: repository as owner/name.')
  ..addOption(
    'agent',
    help:
        '--threads, --ready: login whose reply marks a thread done '
        '(required for --ready).',
  )
  ..addOption('since', help: '--threads: ISO time or duration (e.g. 6h).')
  ..addOption(
    'include-merged',
    defaultsTo: '2d',
    help: '--threads: include PRs merged within this duration.',
  )
  ..addMultiOption(
    'ignore-author',
    help: '--threads, --ready: login to treat like the agent (repeatable).',
  )
  ..addMultiOption(
    'author',
    help: '--threads: filter repository PRs by author login (repeatable).',
  )
  ..addFlag('json', negatable: false, help: '--threads: print JSON.')
  ..addFlag('help', abbr: 'h', negatable: false, help: 'Show usage.');

ArgResults? _parseArgs(ArgParser parser, List<String> args) {
  final ArgResults opts;
  try {
    opts = parser.parse(args);
  } on FormatException catch (e) {
    stderr.writeln(e.message);
    stderr.writeln(parser.usage);
    exitCode = 64;
    return null;
  }
  if (opts.flag('help')) {
    stdout.writeln('Usage: dart run bin/pr_triage.dart [options]');
    stdout.writeln(parser.usage);
    return null;
  }
  return opts;
}

void _writeOutput(TriageResult result) {
  for (final warning in result.warnings) {
    stderr.writeln('warning: $warning');
  }
  if (result.truncated) {
    stderr.writeln(
      'warning: GitHub reported more matches than --limit allowed; '
      'the queues below are incomplete.',
    );
  }
  stdout.writeln(const JsonEncoder.withIndent('  ').convert(result.toJson()));
}

List<PrSpec>? _parsePrSpecs(List<String> rawSpecs, {String? defaultRepo}) {
  final specs = <PrSpec>[];
  for (final raw in rawSpecs) {
    try {
      specs.add(_parseOnePrSpec(raw, defaultRepo: defaultRepo));
    } on FormatException catch (e) {
      stderr.writeln(e.message);
      return null;
    }
  }
  return specs;
}

PrSpec _parseOnePrSpec(String raw, {String? defaultRepo}) {
  final trimmed = raw.trim();
  if (defaultRepo != null && isPrNumber(trimmed)) {
    return PrSpec(defaultRepo, int.parse(trimmed));
  }
  return PrSpec.parse(trimmed);
}

int? _parseInt(String? raw, String name, {int minValue = 1}) {
  if (raw == null) return null;
  final value = int.tryParse(raw);
  if (value == null || value < minValue) {
    final kind = minValue == 0 ? 'non-negative' : 'positive';
    stderr.writeln('--$name must be a $kind integer, got "$raw".');
    return null;
  }
  return value;
}

/// Runs `--threads` mode and returns the process exit code.
Future<int> runThreads(ArgResults opts, {ThreadScanner? scanner}) async {
  final ThreadScanOptions options;
  try {
    options = parseThreadScanOptions(
      rawRepo: opts.option('repo'),
      rawPrs: opts.multiOption('pr'),
      agent: opts.option('agent'),
      rawSince: opts.option('since'),
      rawIncludeMerged: opts.option('include-merged')!,
      ignoreAuthors: opts.multiOption('ignore-author'),
      authors: opts.multiOption('author'),
      now: DateTime.now(),
    );
  } on FormatException catch (e) {
    stderr.writeln(e.message);
    return 64;
  }
  final result = await (scanner ?? ThreadScanner()).scan(options);
  if (opts.flag('json')) {
    stdout.writeln(const JsonEncoder.withIndent('  ').convert(result.toJson()));
  } else {
    stdout.write(formatThreadReport(result));
  }
  for (final failure in result.failures) {
    stderr.writeln('error: fetch failed, report is incomplete: $failure');
  }
  return result.failures.isEmpty ? 0 : 1;
}

/// Runs `--ready` mode and returns the process exit code: 0 when every PR is
/// ready, 1 when any is not, 64 on bad usage.
Future<int> runReady(
  ArgResults opts, {
  ReadyChecker? checker,
  FileSystem fs = const LocalFileSystem(),
}) async {
  final specs = _parseReadyPrSpecs(opts);
  if (specs == null) return 64;
  final agent = opts.option('agent');
  if (agent == null || agent.isEmpty) {
    stderr.writeln('--ready requires --agent <login>.');
    return 64;
  }
  final logPath = opts.option('review-log') ?? _defaultReviewLog();
  if (logPath == null) {
    stderr.writeln('--ready needs --review-log when HOME is not set.');
    return 64;
  }
  final log = _readReviewLog(fs, logPath);
  final answerers = {agent, ...opts.multiOption('ignore-author')};
  final ready = checker ?? ReadyChecker();
  var allReady = true;
  for (final spec in specs) {
    final verdict = await ready.check(spec, log, answerers: answerers);
    stdout.writeln(verdict.report);
    allReady = allReady && verdict.ready;
  }
  return allReady ? 0 : 1;
}

List<PrSpec>? _parseReadyPrSpecs(ArgResults opts) {
  final rawRepo = opts.option('repo')?.trim();
  if (rawRepo != null && !isRepoName(rawRepo)) {
    stderr.writeln('--repo must be owner/name, got "$rawRepo".');
    return null;
  }
  final specs = _parsePrSpecs(opts.multiOption('pr'), defaultRepo: rawRepo);
  if (specs == null) return null;
  if (specs.isEmpty) {
    stderr.writeln('--ready requires --pr owner/repo#N.');
    return null;
  }
  return specs;
}

List<ReviewedSha> _readReviewLog(FileSystem fs, String logPath) {
  final logFile = fs.file(logPath);
  if (!logFile.existsSync()) {
    stderr.writeln('warning: no review log at $logPath');
    return const [];
  }
  return parseReviewLog(logFile.readAsStringSync());
}

String? _defaultReviewLog() {
  final home = Platform.environment['HOME'];
  if (home == null || home.isEmpty) return null;
  return p.join(home, '.agents', 'review-log.jsonl');
}
