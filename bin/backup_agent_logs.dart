import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/cli.dart';
import 'package:dotfiles/src/agent_log_backup/sqlite_library.dart';

Future<void> main(List<String> args) async {
  exitCode = await runAgentLogBackupCli(
    args,
    homeDir: Platform.environment['HOME']!,
    defaultMachine: Platform.isMacOS ? 'mac' : 'cloudtop',
    sqlite: SqliteLibrary.system(),
    runProcess: Process.run,
    out: stdout,
    err: stderr,
  );
}
