import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/history.dart';
import 'package:dotfiles/src/iterm_sessions/models.dart';
import 'package:dotfiles/src/iterm_sessions/process_table.dart';
import 'package:file/file.dart';
import 'package:path/path.dart' as p;

/// Function signature for running external processes (`osascript`, `ps`).
typedef ProcessRunner = Future<ProcessResult> Function(
  String executable,
  List<String> arguments,
);

/// What an iTerm2 session's terminal is doing right now.
enum TabActivity {
  /// The shell is at its prompt; typing a command into it is safe.
  idleShell,

  /// A `jetski` process runs in the terminal.
  jetski,

  /// Another program (or nothing yet) holds the terminal; never type into it.
  busy,
}

/// An iTerm2 session in window/tab order with what its terminal is running.
class LiveTab {
  const LiveTab({
    required this.index,
    required this.tty,
    required this.name,
    required this.activity,
    this.cwd,
    this.conversationId,
  });

  /// Position across all windows, tabs and split panes, starting at 0.
  final int index;
  final String tty;
  final String name;
  final TabActivity activity;

  /// Working folder of the shell (or of `jetski` when it runs).
  final String? cwd;

  /// Conversation of the running `jetski`, when known.
  final String? conversationId;
}

/// A `jetski` process started without `--conversation`.
class PlainJetski {
  const PlainJetski({
    required this.pid,
    required this.cwd,
    required this.startMs,
  });

  final int pid;
  final String cwd;
  final int startMs;
}

/// `ps` reports elapsed time in whole seconds, so a process can have started
/// up to one second before `now - elapsed`.
const _startSlackMs = 2000;

/// Maps plain `jetski` processes to the conversations they created.
///
/// A plain `jetski` starts a new conversation, so its first prompt in
/// [conversations] comes after the process started, in the same working
/// folder. Conversations in [claimed] already belong to another process.
/// Processes are matched newest first so that an older process can't take
/// the conversation a newer process created after it.
Map<int, String> resolvePlainJetskiConversations({
  required List<PlainJetski> processes,
  required Iterable<DiscoveredSession> conversations,
  required Set<String> claimed,
}) {
  final taken = {...claimed};
  final result = <int, String>{};
  final newestFirst = [...processes]
    ..sort((a, b) => b.startMs.compareTo(a.startMs));
  for (final proc in newestFirst) {
    final candidates =
        conversations
            .where(
              (c) =>
                  !taken.contains(c.conversationId) &&
                  samePath(c.workspace, proc.cwd) &&
                  c.firstTimestampMs >= proc.startMs - _startSlackMs,
            )
            .toList()
          ..sort((a, b) => a.firstTimestampMs.compareTo(b.firstTimestampMs));
    if (candidates.isEmpty) continue;
    result[proc.pid] = candidates.first.conversationId;
    taken.add(candidates.first.conversationId);
  }
  return result;
}

/// Whether two folder paths name the same folder, ignoring trailing slashes.
bool samePath(String a, String b) => p.normalize(a) == p.normalize(b);

/// Reads iTerm2 sessions and classifies what each terminal runs.
class LiveTabReader {
  LiveTabReader({
    required this.fs,
    required this.runner,
    required this.historyPath,
    required this.clock,
    required this.selfPid,
  });

  final FileSystem fs;
  final ProcessRunner runner;
  final String historyPath;
  final DateTime Function() clock;

  /// This process; its terminal counts as idle so `restore` can type into
  /// the tab it runs in once it exits.
  final int selfPid;

  /// Returns every iTerm2 session in order, or an empty list when iTerm2 is
  /// not running. Never launches iTerm2.
  Future<List<LiveTab>> read() async {
    final sessions = await _querySessions();
    if (sessions.isEmpty) return const [];
    final ps = await readProcesses();
    final byPid = {for (final e in ps) e.pid: e};
    final ignorable = _selfAndAncestors(byPid);

    final classified = [
      for (final (tty, _) in sessions)
        _classify(ps.where((e) => e.tty == tty).toList(), byPid, ignorable),
    ];
    final cwds = await _readCwds([
      for (final c in classified) ?(c.jetski ?? c.shell)?.pid,
    ]);
    final plain = _resolvePlain(ps, classified, cwds);

    return [
      for (final (i, (tty, name)) in sessions.indexed)
        _toLiveTab(i, tty, name, classified[i], cwds, plain),
    ];
  }

  /// Returns every process from `ps`, or an empty list if `ps` fails.
  Future<List<PsEntry>> readProcesses() async {
    final res = await runner('ps', psArguments);
    if (res.exitCode != 0) return const [];
    return parsePsOutput(res.stdout as String);
  }

  LiveTab _toLiveTab(
    int index,
    String tty,
    String name,
    _TtyState state,
    Map<int, String> cwds,
    Map<int, String> plain,
  ) {
    final jetski = state.jetski;
    final cwdPid = (jetski ?? state.shell)?.pid;
    return LiveTab(
      index: index,
      tty: tty,
      name: name,
      activity: state.activity,
      cwd: cwdPid == null ? null : cwds[cwdPid],
      conversationId: jetski == null
          ? null
          : jetski.conversationId ?? plain[jetski.pid],
    );
  }

  Map<int, String> _resolvePlain(
    List<PsEntry> ps,
    List<_TtyState> classified,
    Map<int, String> cwds,
  ) {
    final nowMs = clock().millisecondsSinceEpoch;
    final plain = <PlainJetski>[
      for (final c in classified)
        if (c.jetski case final j? when j.conversationId == null)
          if (cwds[j.pid] case final cwd?)
            PlainJetski(
              pid: j.pid,
              cwd: cwd,
              startMs: nowMs - j.elapsed.inMilliseconds,
            ),
    ];
    if (plain.isEmpty) return const {};
    return resolvePlainJetskiConversations(
      processes: plain,
      conversations: summarizeHistory(fs: fs, historyPath: historyPath).values,
      claimed: {for (final e in ps) ?e.conversationId},
    );
  }

  Set<int> _selfAndAncestors(Map<int, PsEntry> byPid) {
    final result = <int>{};
    int? current = selfPid;
    while (current != null && current > 1 && result.add(current)) {
      current = byPid[current]?.ppid;
    }
    return result;
  }

  Future<Map<int, String>> _readCwds(List<int> pids) async {
    if (pids.isEmpty) return const {};
    // lsof exits 1 when any pid is gone but still prints the others.
    final res = await runner('lsof', [
      '-a',
      '-d',
      'cwd',
      '-Fn',
      '-p',
      pids.join(','),
    ]);
    return parseLsofCwds(res.stdout as String);
  }

  Future<List<(String, String)>> _querySessions() async {
    const script = '''
if application "iTerm2" is not running then return ""
tell application "iTerm2"
  set out to ""
  repeat with w in windows
    repeat with t in tabs of w
      repeat with s in sessions of t
        set out to out & (tty of s) & "|" & (name of s) & linefeed
      end repeat
    end repeat
  end repeat
  return out
end tell
''';
    final res = await runner('osascript', ['-e', script]);
    if (res.exitCode != 0) return const [];
    return parseSessionList(res.stdout as String);
  }
}

/// Parses `tty|name` lines, dropping iTerm2's trailing `(job)` suffix.
List<(String, String)> parseSessionList(String stdout) {
  final sessions = <(String, String)>[];
  for (final line in stdout.split('\n')) {
    final idx = line.indexOf('|');
    if (idx <= 0) continue;
    final rawName = line.substring(idx + 1).trim();
    final cleanName = rawName.replaceFirst(RegExp(r'\s*\([^)]*\)$'), '');
    sessions.add((line.substring(0, idx).trim(), cleanName));
  }
  return sessions;
}

class _TtyState {
  const _TtyState(this.activity, {this.jetski, this.shell});

  final TabActivity activity;
  final PsEntry? jetski;
  final PsEntry? shell;
}

_TtyState _classify(
  List<PsEntry> procs,
  Map<int, PsEntry> byPid,
  Set<int> ignorable,
) {
  final jetski = procs.where((e) => e.isJetski).firstOrNull;
  final shell = _interactiveShell(procs, byPid);
  if (jetski != null) {
    return _TtyState(TabActivity.jetski, jetski: jetski, shell: shell);
  }
  final foreground = procs.where(
    (e) => e.isForeground && !ignorable.contains(e.pid),
  );
  final idle = shell != null && foreground.every((e) => e.isShell);
  return _TtyState(
    idle ? TabActivity.idleShell : TabActivity.busy,
    shell: shell,
  );
}

/// The shell iTerm2 started for the session: the child of `login`, else the
/// foreground shell.
PsEntry? _interactiveShell(List<PsEntry> procs, Map<int, PsEntry> byPid) {
  final shells = procs.where((e) => e.isShell);
  return shells.where((e) => byPid[e.ppid]?.isLogin ?? false).firstOrNull ??
      shells.where((e) => e.isForeground).firstOrNull;
}
