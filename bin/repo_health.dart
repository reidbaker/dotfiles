import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:dotfiles/src/github_names.dart' show isRepoName;
import 'package:dotfiles/src/repo_health/repo_health_collector.dart';

const _exitUsage = 64;
const _exitError = 2;

/// Prints project-health metrics for a GitHub repo as JSON.
///
/// Read-only: runs `git` in the given clone and `gh ... list` against the
/// repo. The `repo-health-audit` skill turns this output into a scorecard.
Future<void> main(List<String> args) async {
  final parser = ArgParser()
    ..addOption('repo', abbr: 'r', help: 'Repository as owner/name.')
    ..addOption('clone', abbr: 'c', help: 'Path to a local clone of --repo.')
    ..addOption('days', defaultsTo: '180', help: 'PR and issue window.')
    ..addOption(
      'limit',
      defaultsTo: '$kListLimit',
      help: 'Max PRs or issues per search slice (GitHub caps it at 1000).',
    )
    ..addOption('workflow', help: 'Limit CI runs to this workflow file.')
    ..addMultiOption(
      'pieces',
      defaultsTo: ['.'],
      help:
          'Directory whose subdirectories are each one piece for '
          'ownership (repeatable).',
    )
    ..addFlag('help', abbr: 'h', negatable: false, help: 'Show usage.');

  final ArgResults opts;
  try {
    opts = parser.parse(args);
  } on FormatException catch (e) {
    _usage(parser, e.message);
    return;
  }
  if (opts.flag('help')) {
    stdout
      ..writeln('Usage: dart run bin/repo_health.dart -r owner/name -c <clone>')
      ..writeln(parser.usage);
    return;
  }

  final repo = opts.option('repo');
  final clone = opts.option('clone');
  final days = int.tryParse(opts.option('days')!);
  final limit = int.tryParse(opts.option('limit')!);
  if (repo == null ||
      !isRepoName(repo) ||
      clone == null ||
      days == null ||
      days <= 0 ||
      limit == null ||
      limit <= 0) {
    _usage(
      parser,
      '--repo owner/name, --clone <path> and positive --days and --limit '
      'are required.',
    );
    return;
  }

  try {
    final report =
        await RepoHealthCollector(
          repo: repo,
          clonePath: clone,
          listLimit: limit,
        ).collect(
          windowDays: days,
          workflow: opts.option('workflow'),
          pieceRoots: opts.multiOption('pieces'),
        );
    stdout.writeln(const JsonEncoder.withIndent('  ').convert(report.toJson()));
  } on RepoHealthException catch (e) {
    stderr.writeln('error: $e');
    exitCode = _exitError;
  }
}

void _usage(ArgParser parser, String message) {
  stderr
    ..writeln(message)
    ..writeln(parser.usage);
  exitCode = _exitUsage;
}
