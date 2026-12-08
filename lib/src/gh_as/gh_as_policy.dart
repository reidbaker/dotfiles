import 'dart:convert';

import '../github_names.dart';
import '../pr_triage/github_fetcher.dart' show CommandRunner;

/// Exit code of `bin/gh_as` when a request is not on its allowlist.
const kRejectedExitCode = 64;

/// Exit code of `bin/gh_as` when the token of the requested account cannot be
/// read. `bin/gh_as` repeats this value.
const kTokenUnavailableExitCode = 77;

final _prPattern = RegExp(r'^[1-9][0-9]{0,9}$');

/// Why a wrapper refused or failed a request.
class GhAsException implements Exception {
  GhAsException(this.message, {this.exitCode = kRejectedExitCode});

  final String message;

  /// The exit code the wrapper reports.
  final int exitCode;

  @override
  String toString() => message;
}

/// `gh api` flags that take no value and cannot change the request method.
const _readSwitches = {'--paginate', '--slurp', '--silent', '-i', '--include'};

/// `gh api` flags that take a value. `--jq` is not here: gh's jq can read
/// the environment, including `GH_TOKEN`.
const _readValueFlags = {'--cache'};

/// `gh api` flags that add a request body, which makes the request a write.
const _bodyFlags = {'-f', '-F', '--field', '--raw-field', '--input'};

/// Checks the arguments of `bin/gh_read_as`, a login and then a `gh api`
/// request that can only be a GET, and returns the `gh` arguments.
///
/// Flags outside a small allowlist are rejected, so a new or combined flag
/// fails closed. Throws [GhAsException] when the request is not allowed.
List<String> planRead(List<String> args) {
  if (args.isEmpty || !isGitHubLogin(args.first)) {
    throw GhAsException('usage: gh_read_as <login> api <endpoint> [flags]');
  }
  if (args.length < 2 || args[1] != 'api') {
    throw GhAsException('only `gh api` requests are allowed');
  }
  if (args.any((a) => a.isEmpty || a.contains(RegExp(r'[\t\n\r]')))) {
    throw GhAsException('arguments must be non-empty and on one line');
  }
  final endpoints = <String>[];
  for (var i = 2; i < args.length; i++) {
    if (args[i].startsWith('-')) {
      i = _checkReadFlag(args, i);
    } else {
      endpoints.add(args[i]);
    }
  }
  if (endpoints.length != 1) {
    throw GhAsException('expected one endpoint, got ${endpoints.length}');
  }
  _checkEndpoint(endpoints.single);
  return args.sublist(1);
}

void _checkEndpoint(String endpoint) {
  if (endpoint.replaceFirst(RegExp('^/+'), '').startsWith('graphql')) {
    throw GhAsException('graphql requests are not allowed');
  }
  if (endpoint.contains('://')) {
    throw GhAsException('the endpoint must be a github.com API path');
  }
}

/// Checks the flag at [i] and returns the index of the last argument it uses.
int _checkReadFlag(List<String> args, int i) {
  final arg = args[i];
  final (name, inline) = _splitFlag(arg);
  final isMethod = name == '-X' || name == '--method';
  if (_bodyFlags.contains(name) || RegExp('^-[fF]').hasMatch(name)) {
    throw GhAsException('`$arg` adds a request body; only GET is allowed');
  }
  if (_readSwitches.contains(name) && inline == null) return i;
  if (!isMethod && !_readValueFlags.contains(name)) {
    throw GhAsException('`$arg` is not an allowed flag');
  }
  final value = inline ?? (i + 1 < args.length ? args[i + 1] : null);
  if (value == null) throw GhAsException('`$arg` needs a value');
  if (isMethod && value.toUpperCase() != 'GET') {
    throw GhAsException('only GET requests are allowed, got `$value`');
  }
  return inline == null ? i + 1 : i;
}

/// Splits `--name=value` and `-Xvalue` into the flag name and its attached
/// value. Other flags have no attached value.
(String, String?) _splitFlag(String arg) {
  final eq = arg.startsWith('--') ? arg.indexOf('=') : -1;
  if (eq > 0) return (arg.substring(0, eq), arg.substring(eq + 1));
  if (arg.startsWith('-X') && arg.length > 2) return ('-X', arg.substring(2));
  return (arg, null);
}

/// The write actions `bin/gh_write_as` accepts.
enum WriteAction {
  addCicdLabel('add-cicd-label', 'PR number', 'add the CICD label'),
  addAutosubmitLabel(
    'add-autosubmit-label',
    'PR number',
    're-add autosubmit (for example after a flaky failure)',
  ),
  addCpStableLabel(
    'add-cp-stable-label',
    'PR number',
    'mark a merged PR for a requested stable cherry-pick',
  ),
  addCpBetaLabel(
    'add-cp-beta-label',
    'PR number',
    'mark a merged PR for a requested beta cherry-pick',
  ),
  addCpReviewLabel(
    'add-cp-review-label',
    'PR number',
    'mark a cherry-pick PR for review',
  ),
  commentGcbrun(
    'comment-gcbrun',
    'PR number',
    'comment /gcbrun to start Cloud Build checks waiting on a collaborator',
  ),
  addSelfReviewer(
    'add-self-reviewer',
    'PR number',
    'add <login> as a reviewer when asked by the user',
  ),
  approveForkRuns(
    'approve-fork-runs',
    'head SHA',
    'approve fork Actions runs (run proactively after every push to a fork PR '
        'you own, including flutter/flutter, flutter/website, and '
        'flutter/cocoon)',
  );

  const WriteAction(this.command, this.target, this.when);

  /// The action name on the command line.
  final String command;

  /// What the argument after the repository names.
  final String target;

  /// When this action is allowed without asking.
  final String when;
}

/// Usage of `bin/gh_write_as`, listing every action and when it applies.
String get writeUsage => [
  'usage: gh_write_as <login> <action> <owner/repo> <target>',
  for (final a in WriteAction.values)
    '  ${a.command} <owner/repo> <${a.target}>  ${a.when}',
].join('\n');

/// Turns the arguments of `bin/gh_write_as` into the exact `gh` commands to
/// run as the login: `<login> <action> <owner/repo> <PR number|head SHA>`.
///
/// For [WriteAction.approveForkRuns], [runner] lists the runs as the active
/// gh account, and only fork runs awaiting approval for that head SHA are
/// approved. Throws [GhAsException] when the request is not allowed.
Future<List<List<String>>> planWrite(
  List<String> args,
  CommandRunner runner,
) async {
  if (args.length != 4 || !isGitHubLogin(args[0])) {
    throw GhAsException(writeUsage);
  }
  final login = args[0];
  final action = WriteAction.values
      .where((a) => a.command == args[1])
      .firstOrNull;
  if (action == null) {
    throw GhAsException('unknown action `${args[1]}`\n$writeUsage');
  }
  final repo = args[2];
  if (!isRepoName(repo)) {
    throw GhAsException('`$repo` is not an owner/repo name');
  }
  final target = args[3];
  final valid = action == WriteAction.approveForkRuns
      ? isFullSha(target)
      : _prPattern.hasMatch(target);
  if (!valid) {
    throw GhAsException('`$target` is not a ${action.target}');
  }
  const post = ['api', '--method', 'POST', '--silent'];
  return switch (action) {
    WriteAction.addCicdLabel => [
      [...post, 'repos/$repo/issues/$target/labels', '-f', 'labels[]=CICD'],
    ],
    WriteAction.addAutosubmitLabel => [
      [
        ...post,
        'repos/$repo/issues/$target/labels',
        '-f',
        'labels[]=autosubmit',
      ],
    ],
    WriteAction.addCpStableLabel => _addLabel(repo, target, 'cp: stable'),
    WriteAction.addCpBetaLabel => _addLabel(repo, target, 'cp: beta'),
    WriteAction.addCpReviewLabel => _addLabel(repo, target, 'cp: review'),
    WriteAction.commentGcbrun => [
      [...post, 'repos/$repo/issues/$target/comments', '-f', 'body=/gcbrun'],
    ],
    WriteAction.addSelfReviewer => [
      ['pr', 'edit', target, '-R', repo, '--add-reviewer', login],
    ],
    WriteAction.approveForkRuns => [
      for (final id in await _forkRunsAwaitingApproval(repo, target, runner))
        [...post, 'repos/$repo/actions/runs/$id/approve'],
    ],
  };
}

/// The command that adds exactly [label] to PR [pr] in [repo].
List<List<String>> _addLabel(String repo, String pr, String label) => [
  [
    ...['api', '--method', 'POST', '--silent'],
    'repos/$repo/issues/$pr/labels',
    '-f',
    'labels[]=$label',
  ],
];

/// IDs of the fork runs in [repo] for [sha] that wait for approval.
Future<List<int>> _forkRunsAwaitingApproval(
  String repo,
  String sha,
  CommandRunner runner,
) async {
  final res = await runner('gh', [
    'api',
    '--paginate',
    '--slurp',
    'repos/$repo/actions/runs?head_sha=$sha&status=action_required'
        '&per_page=100',
  ]);
  if (res.exitCode != 0) {
    throw GhAsException(
      'could not list runs for $sha: ${res.stderr}'.trim(),
      exitCode: 1,
    );
  }
  final pages = jsonDecode(res.stdout as String);
  return [
    for (final page in pages is List ? pages : const [])
      for (final run
          in (page is Map ? page['workflow_runs'] : null) ?? const [])
        if (run is Map &&
            run['head_sha'] == sha &&
            (run['status'] == 'action_required' ||
                run['conclusion'] == 'action_required') &&
            '${run['head_repository']?['full_name']}'.toLowerCase() !=
                repo.toLowerCase())
          run['id'] as int,
  ];
}
