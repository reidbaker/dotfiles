import 'dart:io';

import 'package:dotfiles/src/gh_as/gh_as_policy.dart';
import 'package:dotfiles/src/pr_triage/github_fetcher.dart';

/// Allowlist check behind `bin/gh_read_as` and `bin/gh_write_as`.
///
/// `read <login> api ...` exits 0 when the request is a read-only GET.
/// `write <login> <action> <owner/repo> <target>` prints the `gh` commands
/// for the action, one per line with tab-separated arguments.
/// A refused request exits [kRejectedExitCode] with the reason on stderr.
Future<void> main(List<String> args) async {
  try {
    switch (args.firstOrNull) {
      case 'read':
        checkReadArgs(args.sublist(1));
      case 'write':
        final plan = await planWrite(args.sublist(1), defaultCommandRunner);
        if (plan.isEmpty) stderr.writeln('nothing to do');
        for (final command in plan) {
          stdout.writeln(command.join('\t'));
        }
      default:
        throw GhAsException('usage: gh_as_policy.dart <read|write> ...');
    }
  } on GhAsException catch (e) {
    stderr.writeln(e.message);
    exitCode = e.exitCode;
  }
}
