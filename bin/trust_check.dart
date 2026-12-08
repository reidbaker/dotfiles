import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:dotfiles/src/github_names.dart' show isPrNumber, isRepoName;
import 'package:dotfiles/src/skill_config_path.dart'
    show findSkillConfig, skillConfigRelativePath;
import 'package:dotfiles/src/trust_check/trust_checker.dart';
import 'package:dotfiles/src/trust_check/trust_config.dart';
import 'package:file/local.dart';
import 'package:path/path.dart' as p;

const _skillName = 'adversarial-review';

/// Exit codes. Anything other than [_exitTrusted] means "run the security
/// pass before executing the change".
const _exitTrusted = 0;
const _exitUntrusted = 1;
const _exitError = 2;
const _exitUsage = 64;

Future<void> main(List<String> args) async {
  final parser = ArgParser()
    ..addOption('repo', abbr: 'r', help: 'Repository as owner/name.')
    ..addOption('pr', abbr: 'p', help: 'Pull request number.')
    ..addOption('config', abbr: 'c', help: 'Path to config.yaml.')
    ..addFlag('json', negatable: false, help: 'Print a JSON report.')
    ..addFlag('help', abbr: 'h', negatable: false, help: 'Show usage.');

  final ArgResults opts;
  try {
    opts = parser.parse(args);
  } on FormatException catch (e) {
    stderr
      ..writeln(e.message)
      ..writeln(parser.usage);
    exitCode = _exitUsage;
    return;
  }

  if (opts.flag('help')) {
    stdout
      ..writeln('Usage: dart run bin/trust_check.dart --repo owner/name --pr N')
      ..writeln()
      ..writeln('Exit 0: all trusted. 1: someone untrusted. 2: check failed.')
      ..writeln(parser.usage);
    return;
  }

  final repo = opts.option('repo');
  final number = _parsePrNumber(opts.option('pr'));
  if (repo == null || !isRepoName(repo) || number == null) {
    stderr
      ..writeln('--repo owner/name and positive --pr <number> are required.')
      ..writeln(parser.usage);
    exitCode = _exitUsage;
    return;
  }

  final TrustConfig config;
  try {
    config = _loadConfig(opts.option('config'));
  } on Object catch (e) {
    stderr.writeln('error: invalid trust config: $e');
    exitCode = _exitError;
    return;
  }

  final TrustReport report;
  try {
    report = await TrustChecker(readAsExecutable: _readAsExecutable())
        .check(repo: repo, number: number, config: config);
  } on Object catch (e) {
    stderr.writeln('error: $e (treat this change as untrusted)');
    exitCode = _exitError;
    return;
  }

  _printReport(report, asJson: opts.flag('json'));
  exitCode = report.allTrusted ? _exitTrusted : _exitUntrusted;
}

void _printReport(TrustReport report, {required bool asJson}) {
  if (asJson) {
    stdout.writeln(const JsonEncoder.withIndent('  ').convert(report.toJson()));
    return;
  }
  for (final v in report.verdicts) {
    stdout.writeln(
      '${v.trusted ? 'TRUSTED  ' : 'UNTRUSTED'} ${v.login} (${v.via})',
    );
  }
}

/// `bin/gh_read_as`, next to this script.
String _readAsExecutable() =>
    p.join(p.dirname(Platform.script.toFilePath()), 'gh_read_as');

int? _parsePrNumber(String? raw) =>
    raw != null && isPrNumber(raw) ? int.parse(raw) : null;

TrustConfig _loadConfig(String? explicit) {
  const fs = LocalFileSystem();
  final path =
      explicit ??
      findSkillConfig(fs, _skillName, homeDir: Platform.environment['HOME']);
  if (path == null) {
    stderr.writeln(
      'warning: no ${skillConfigRelativePath(_skillName)} found; using the '
      'defaults (${TrustConfig.kDefaultTrustedOrgs.join(', ')}, '
      '${TrustConfig.kDefaultTrustedTeams.join(', ')}).',
    );
    return const TrustConfig();
  }
  final file = fs.file(path);
  if (!file.existsSync()) {
    throw FileSystemException('config not found', path);
  }
  return TrustConfig.fromYamlString(file.readAsStringSync());
}
