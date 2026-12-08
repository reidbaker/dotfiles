import 'dart:io';

/// Function signature for running external processes (`gh`, `git`, `osascript`,
/// `ps`). Defaults to [Process.run] in production and is injected in tests.
typedef ProcessRunner = Future<ProcessResult> Function(
  String executable,
  List<String> arguments,
);
