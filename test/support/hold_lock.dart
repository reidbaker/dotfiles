import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/process_lock.dart';

/// Takes the lock at `args[0]` and prints `locked`, or `busy` when another
/// process holds it. Without `--try`, keeps the lock until killed.
Future<void> main(List<String> args) async {
  final locked = tryHoldExclusiveLock(args[0]);
  stdout.writeln(locked ? 'locked' : 'busy');
  await stdout.flush();
  if (locked && !args.contains('--try')) {
    await ProcessSignal.sigterm.watch().first;
  }
}
