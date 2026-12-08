import 'dart:io';

import 'package:dotfiles/src/pr_triage/cli.dart';
import 'package:file/local.dart';

Future<void> main(List<String> args) async {
  exitCode = await runPrTriageCli(args, fs: const LocalFileSystem());
}
