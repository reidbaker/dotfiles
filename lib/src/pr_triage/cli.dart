import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:file/file.dart';
import 'package:file/local.dart';

import '../github_names.dart' show isPrNumber, isRepoName;
import '../process_runner.dart';
import '../skill_config_path.dart' show findSkillConfig;
import 'github_fetcher.dart';
import 'models/triage_config.dart'
    show TriageConfig, kDefaultMaxBaseCommitAgeDays;
import 'pr_classifier.dart';
import 'ready_check.dart';
import 'team_resolver.dart';
import 'thread_scanner.dart';
import 'triage_engine.dart';

/// Entrypoint for `bin/pr_triage.dart`, extracted into `lib/` so CLI flag
/// parsing, formatting, and exit codes can be tested in-process.
Future<int> runPrTriageCli(
  List<String> args, {
  FileSystem fs = const LocalFileSystem(),
  ProcessRunner? runner,
  StringSink? out,
  StringSink? err,
  String? homeDir,
  DateTime Function()? clock,
}) async {
  final outSink = out ?? stdout;
  final errSink = err ?? stderr;
  final parser = _buildPrTriageParser();
  final ArgResults opts;
  try {
    opts = parser.parse(args);
  } on FormatException catch (e) {
    errSink
      ..writeln(e.message)
      ..writeln(parser.usage);
    return 64;
  }
  if (opts.flag('help')) {
    outSink
      ..writeln('Usage: dart run bin/pr_triage.dart [options]')
      ..writeln(parser.usage);
    return 0;
  }
  return _dispatch(
    opts,
    fs: fs,
    runner: runner,
    out: outSink,
    err: errSink,
    homeDir: homeDir ?? Platform.environment['HOME'],
    clock: clock,
  );
}

Future<int> _dispatch(
  ArgResults opts, {
  required FileSystem fs,
  ProcessRunner? runner,
  required StringSink out,
  required StringSink err,
  String? homeDir,
  DateTime Function()? clock,
}) async {
  final threads = opts.flag('threads');
  final ready = opts.flag('ready');
  if (threads && ready) {
    err.writeln('--threads and --ready cannot be used together.');
    return 64;
  }
  if (threads) {
    return _runThreads(opts, runner: runner, out: out, err: err);
  }
  if (ready) {
    return _runReady(
      opts,
      runner: runner,
      fs: fs,
      out: out,
      err: err,
      homeDir: homeDir,
      clock: clock,
    );
  }
  return _runTriage(
    opts,
    fs: fs,
    runner: runner,
    out: out,
    err: err,
    homeDir: homeDir,
    clock: clock,
  );
}

Future<int> _runTriage(
  ArgResults opts, {
  required FileSystem fs,
  ProcessRunner? runner,
  required StringSink out,
  required StringSink err,
  String? homeDir,
  DateTime Function()? clock,
}) async {
  final parsed = _parseTriageOptions(opts, err);
  if (parsed == null) return 64;

  final configPath =
      opts.option('config') ??
      findSkillConfig(fs, 'pr-triage', homeDir: homeDir);

  final triageEngine = TriageEngine(
    fs: fs,
    fetcher: GitHubPrFetcher(runner: runner),
    classifier: PrClassifier(clock: clock),
    teamResolver: TeamResolver(fs: fs, runner: runner),
  );
  try {
    final result = await triageEngine.runTriage(
      configPath: configPath,
      topCount: parsed.top,
      limitOverride: parsed.limit,
      prSpecs: parsed.prSpecs,
    );
    _writeOutput(result, out, err);
    return 0;
  } catch (e, st) {
    err
      ..writeln('Error running PR triage: $e')
      ..writeln(st);
    return 1;
  }
}

({int? limit, int top, List<PrSpec> prSpecs})? _parseTriageOptions(
  ArgResults opts,
  StringSink err,
) {
  final rawLimit = opts.option('limit');
  final limit = _parseInt(rawLimit, 'limit', err);
  if (rawLimit != null && limit == null) return null;

  final top = _parseInt(opts.option('top'), 'top', err, minValue: 0);
  if (top == null) return null;

  final prSpecs = _parsePrSpecs(opts.multiOption('pr'), err);
  if (prSpecs == null) return null;

  return (limit: limit, top: top, prSpecs: prSpecs);
}

/// Builds the [ArgParser] for `bin/pr_triage.dart`.
ArgParser _buildPrTriageParser() => ArgParser()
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
        'how to answer it. Prints a non-blocking WARNING when the base commit '
        'meets or exceeds max_base_commit_age_days. Exits 1 if any PR is not '
        'ready.',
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

void _writeOutput(TriageResult result, StringSink out, StringSink err) {
  for (final warning in result.warnings) {
    err.writeln('warning: $warning');
  }
  if (result.truncated) {
    err.writeln(
      'warning: GitHub reported more matches than --limit allowed; '
      'the queues below are incomplete.',
    );
  }
  out.writeln(const JsonEncoder.withIndent('  ').convert(result.toJson()));
}

List<PrSpec>? _parsePrSpecs(
  List<String> rawSpecs,
  StringSink err, {
  String? defaultRepo,
}) {
  final specs = <PrSpec>[];
  for (final raw in rawSpecs) {
    try {
      specs.add(_parseOnePrSpec(raw, defaultRepo: defaultRepo));
    } on FormatException catch (e) {
      err.writeln(e.message);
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

int? _parseInt(String? raw, String name, StringSink err, {int minValue = 1}) {
  if (raw == null) return null;
  final value = int.tryParse(raw);
  if (value == null || value < minValue) {
    final kind = minValue == 0 ? 'non-negative' : 'positive';
    err.writeln('--$name must be a $kind integer, got "$raw".');
    return null;
  }
  return value;
}

/// Runs `--threads` mode and returns the process exit code.
Future<int> _runThreads(
  ArgResults opts, {
  ProcessRunner? runner,
  StringSink? out,
  StringSink? err,
}) async {
  final outSink = out ?? stdout;
  final errSink = err ?? stderr;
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
    errSink.writeln(e.message);
    return 64;
  }
  final result = await ThreadScanner(runner: runner).scan(options);
  if (opts.flag('json')) {
    outSink.writeln(
      const JsonEncoder.withIndent('  ').convert(result.toJson()),
    );
  } else {
    outSink.write(formatThreadReport(result));
  }
  for (final failure in result.failures) {
    errSink.writeln('error: fetch failed, report is incomplete: $failure');
  }
  return result.failures.isEmpty ? 0 : 1;
}

/// Runs `--ready` mode and returns the process exit code: 0 when every PR is
/// ready, 1 when any is not, 64 on bad usage.
Future<int> _runReady(
  ArgResults opts, {
  ProcessRunner? runner,
  FileSystem fs = const LocalFileSystem(),
  StringSink? out,
  StringSink? err,
  String? homeDir,
  DateTime Function()? clock,
}) async {
  final outSink = out ?? stdout;
  final errSink = err ?? stderr;
  final specs = _parseReadyPrSpecs(opts, errSink);
  if (specs == null) return 64;
  final agent = opts.option('agent');
  if (agent == null || agent.isEmpty) {
    errSink.writeln('--ready requires --agent <login>.');
    return 64;
  }
  final resolvedHome = homeDir ?? Platform.environment['HOME'];
  final logPath =
      opts.option('review-log') ?? _defaultReviewLog(fs, resolvedHome);
  if (logPath == null) {
    errSink.writeln('--ready needs --review-log when HOME is not set.');
    return 64;
  }
  final maxBaseAgeDays = _loadReadyBaseAgeLimits(
    fs,
    opts.option('config'),
    resolvedHome,
    errSink,
  );
  if (maxBaseAgeDays == null) return 64;
  final log = _readReviewLog(fs, logPath, errSink);
  final answerers = {agent, ...opts.multiOption('ignore-author')};
  final ready = ReadyChecker(runner: runner, clock: clock);
  var allReady = true;
  for (final spec in specs) {
    final verdict = await ready.check(
      spec,
      log,
      answerers: answerers,
      maxBaseCommitAgeDays: maxBaseAgeDays,
    );
    outSink.writeln(verdict.report);
    allReady = allReady && verdict.ready;
  }
  return allReady ? 0 : 1;
}

/// Loads `max_base_commit_age_days` for `--ready` from an explicit `--config`
/// or an auto-discovered `config.yaml`, falling back to
/// [kDefaultMaxBaseCommitAgeDays]. Returns null only when an explicit
/// `--config` file fails to parse.
Map<String, int>? _loadReadyBaseAgeLimits(
  FileSystem fs,
  String? explicitConfig,
  String? homeDir,
  StringSink err,
) {
  final path =
      explicitConfig ?? findSkillConfig(fs, 'pr-triage', homeDir: homeDir);
  if (path == null) return kDefaultMaxBaseCommitAgeDays;
  final file = fs.file(path);
  if (!file.existsSync()) {
    if (explicitConfig != null) err.writeln('warning: no config at $path');
    return kDefaultMaxBaseCommitAgeDays;
  }
  try {
    return TriageConfig.fromYamlString(file.readAsStringSync())
        .maxBaseCommitAgeDays;
  } on FormatException catch (e) {
    if (explicitConfig != null) {
      err.writeln('Invalid --config at $path: ${e.message}');
      return null;
    }
    err.writeln('warning: ignoring invalid config at $path: ${e.message}');
    return kDefaultMaxBaseCommitAgeDays;
  }
}

List<PrSpec>? _parseReadyPrSpecs(ArgResults opts, StringSink err) {
  final rawRepo = opts.option('repo')?.trim();
  if (rawRepo != null && !isRepoName(rawRepo)) {
    err.writeln('--repo must be owner/name, got "$rawRepo".');
    return null;
  }
  final specs = _parsePrSpecs(
    opts.multiOption('pr'),
    err,
    defaultRepo: rawRepo,
  );
  if (specs == null) return null;
  if (specs.isEmpty) {
    err.writeln('--ready requires --pr owner/repo#N.');
    return null;
  }
  return specs;
}

List<ReviewedSha> _readReviewLog(
  FileSystem fs,
  String logPath,
  StringSink err,
) {
  final logFile = fs.file(logPath);
  if (!logFile.existsSync()) {
    err.writeln('warning: no review log at $logPath');
    return const [];
  }
  return parseReviewLog(logFile.readAsStringSync());
}

String? _defaultReviewLog(FileSystem fs, String? home) {
  if (home == null || home.isEmpty) return null;
  return fs.path.join(home, '.agents', 'review-log.jsonl');
}
