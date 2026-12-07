import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/session_manager.dart';
import 'package:file/local.dart';

Future<void> main(List<String> args) async {
  exitCode = await runJetskiTabsCli(args, fs: const LocalFileSystem());
}
