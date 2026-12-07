import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/process_table.dart';

/// Home folder used by test fixtures.
const home = '/home/user';

/// A terminal in [FakeMac]: what iTerm2 shows and what runs on its tty.
class FakeTab {
  FakeTab({
    required this.tty,
    required this.cwd,
    this.name = '-zsh',
    this.jetskiArgs,
    this.jetskiElapsed = '08:37',
    this.foregroundCommand,
    this.foregroundPid,
  });

  /// Device name without `/dev/`, such as `ttys002`.
  final String tty;
  final String cwd;
  final String name;

  /// Arguments after `/usr/local/bin/jetski`, or null when jetski isn't
  /// running. An empty string means plain `jetski`.
  String? jetskiArgs;
  String jetskiElapsed;

  /// A non-shell foreground program, such as `vim notes.md`.
  String? foregroundCommand;

  /// Pid for [foregroundCommand]; defaults to one derived from the tty.
  int? foregroundPid;

  int get _base => int.parse(tty.substring(tty.length - 3)) * 100;
  int get loginPid => _base;
  int get shellPid => _base + 1;
  int get jetskiPid => _base + 2;
  int get programPid => foregroundPid ?? _base + 3;

  bool get _shellIsForeground =>
      jetskiArgs == null && foregroundCommand == null;

  /// `ps` rows for this terminal, in [psArguments] column order.
  List<String> psRows() => [
    '$loginPid 1 $tty Ss 13:36 /usr/bin/login -fpl user '
        '/Applications/iTerm.app/Contents/MacOS/ShellLauncher --launch_shell',
    '$shellPid $loginPid $tty ${_shellIsForeground ? 'S+' : 'S'} 13:36 -zsh',
    // Prompt helper shells that powerlevel10k leaves running.
    '${_base + 50} 1 $tty S 13:35 -zsh',
    if (jetskiArgs != null)
      '$jetskiPid $shellPid $tty S+ $jetskiElapsed '
              '/usr/local/bin/jetski --dangerously-skip-permissions $jetskiArgs'
          .trimRight(),
    if (jetskiArgs != null)
      '${_base + 4} $jetskiPid $tty S+ 08:36 /usr/bin/dart mcp-server',
    if (foregroundCommand != null)
      '$programPid $shellPid $tty S+ 00:10 $foregroundCommand',
  ];

  Map<int, String> cwds() => {
    shellPid: cwd,
    if (jetskiArgs != null) jetskiPid: cwd,
  };
}

/// Stands in for iTerm2, `ps` and `lsof`, and records restore scripts.
///
/// Never runs a real process.
class FakeMac {
  FakeMac(
    this.tabs, {
    this.extraPsRows = const [],
    this.itermRunning = true,
    this.itermQueryFails = false,
    this.extraCwds = const {},
  });

  final List<FakeTab> tabs;
  final List<String> extraPsRows;
  bool itermRunning;

  /// Makes the session query fail, as when Automation access is denied.
  bool itermQueryFails;

  /// Working folders of pids in [extraPsRows].
  final Map<int, String> extraCwds;

  /// AppleScript passed to `osascript` that types into or opens tabs.
  final List<String> restoreScripts = [];

  /// Pids answered by `ps -p <pid> -o command=`.
  final Map<int, String> commandsByPid = {};

  Future<ProcessResult> run(String exe, List<String> args) async {
    switch (exe) {
      case 'osascript':
        return _osascript(args.last);
      case 'ps':
        return _ps(args);
      case 'lsof':
        return _lsof(args.last);
      default:
        return ProcessResult(0, 1, '', '$exe is not faked');
    }
  }

  ProcessResult _osascript(String script) {
    if (script.contains('write text')) {
      restoreScripts.add(script);
      return ProcessResult(0, 0, '', '');
    }
    if (!itermRunning) return ProcessResult(0, 0, '', '');
    if (itermQueryFails) {
      return ProcessResult(0, 1, '', 'Not authorized (-1743)');
    }
    final out = tabs.map((t) => '/dev/${t.tty}|${t.name}\n').join();
    return ProcessResult(0, 0, out, '');
  }

  ProcessResult _ps(List<String> args) {
    if (args.first == '-p') {
      final command = commandsByPid[int.parse(args[1])];
      return command == null
          ? ProcessResult(0, 1, '', '')
          : ProcessResult(0, 0, '$command\n', '');
    }
    final rows = [...tabs.expand((t) => t.psRows()), ...extraPsRows];
    return ProcessResult(0, 0, '${rows.join('\n')}\n', '');
  }

  ProcessResult _lsof(String pidList) {
    final cwds = {for (final t in tabs) ...t.cwds(), ...extraCwds};
    final buf = StringBuffer();
    for (final pid in pidList.split(',').map(int.parse)) {
      final cwd = cwds[pid];
      if (cwd != null) buf.write('p$pid\nfcwd\nn$cwd\n');
    }
    return ProcessResult(0, 0, buf.toString(), '');
  }
}

/// Lines of `resumeInTty(...)` calls in a restore script.
List<String> resumeCalls(String script) =>
    script.split('\n').where((l) => l.startsWith('resumeInTty(')).toList();

/// Number of new tabs a restore script opens.
int openedTabCount(String script) =>
    'create tab with default profile'.allMatches(script).length;
