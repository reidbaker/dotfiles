import 'dart:io';

import 'package:dotfiles/src/iterm_sessions/history.dart';
import 'package:dotfiles/src/iterm_sessions/models.dart';
import 'package:dotfiles/src/iterm_sessions/process_table.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:file/file.dart';
import 'package:path/path.dart' as p;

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
///
/// Several plain processes in one folder are matched oldest first. A
/// conversation that began before the next process started can only belong
/// to the current one. When the current process has no such conversation but
/// a later one exists, either process could own it, so that process and the
/// later ones in the folder stay unresolved rather than risk a swap.
Map<int, String> resolvePlainJetskiConversations({
  required List<PlainJetski> processes,
  required Iterable<DiscoveredSession> conversations,
  required Set<String> claimed,
}) {
  final byFolder = <String, List<PlainJetski>>{};
  for (final proc in processes) {
    byFolder.putIfAbsent(p.normalize(proc.cwd), () => []).add(proc);
  }
  return {
    for (final MapEntry(key: folder, value: procs) in byFolder.entries)
      ..._resolveFolder(
        procs..sort((a, b) => a.startMs.compareTo(b.startMs)),
        (conversations
                .where(
                  (c) =>
                      !claimed.contains(c.conversationId) &&
                      p.equals(c.workspace, folder),
                )
                .toList()
              ..sort(
                (a, b) => a.firstTimestampMs.compareTo(b.firstTimestampMs),
              ))
            .map((c) => (c.conversationId, c.firstTimestampMs))
            .toList(),
      ),
  };
}

/// Matches [procs] (oldest first) in one folder to [candidates] (by first
/// prompt time, earliest first).
Map<int, String> _resolveFolder(
  List<PlainJetski> procs,
  List<(String, int)> candidates,
) {
  final result = <int, String>{};
  var next = 0;
  for (final (i, proc) in procs.indexed) {
    final from = proc.startMs - _startSlackMs;
    final until = i + 1 < procs.length
        ? procs[i + 1].startMs - _startSlackMs
        : null;
    while (next < candidates.length && candidates[next].$2 < from) {
      next++;
    }
    if (next >= candidates.length) break;
    if (until != null && candidates[next].$2 >= until) break;
    result[proc.pid] = candidates[next].$1;
    next++;
  }
  return result;
}

/// Reads iTerm2 sessions and classifies what each terminal runs.
class LiveTabReader {
  LiveTabReader({
    required this.fs,
    required this.runner,
    required this.historyPath,
    required this.clock,
    required this.selfPid,
    Map<String, DiscoveredSession> Function()? loadHistory,
  }) : _loadHistory =
           loadHistory ??
           (() => summarizeHistory(fs: fs, historyPath: historyPath));

  final FileSystem fs;
  final ProcessRunner runner;
  final String historyPath;
  final DateTime Function() clock;

  /// This process; its terminal counts as idle so `restore` can type into
  /// the tab it runs in once it exits.
  final int selfPid;
  final Map<String, DiscoveredSession> Function() _loadHistory;

  /// Returns every iTerm2 session in order, or an empty list when iTerm2 is
  /// not running. Never launches iTerm2.
  Future<List<LiveTab>> read() async => (await readState()).tabs;

  /// Returns every iTerm2 session in order along with every running Jetski
  /// conversation ID, including plain `jetski` processes running outside
  /// iTerm2 resolved via history.
  Future<({List<LiveTab> tabs, Set<String> runningConversationIds})>
  readState() async {
    final sessions = await _querySessions();
    final ps = await readProcesses();
    final byPid = {for (final e in ps) e.pid: e};
    final ignorable = _selfAndJtabsAncestors(byPid);

    final classified = [
      for (final (tty, _) in sessions)
        _classify(ps.where((e) => e.tty == tty).toList(), byPid, ignorable),
    ];
    final cwds = await _readCwds([
      for (final c in classified) ?c.shell?.pid,
      for (final e in ps)
        if (e.isJetski) e.pid,
    ]);
    final plain = _resolvePlain(ps, cwds);

    final tabs = [
      for (final (i, (tty, name)) in sessions.indexed)
        _toLiveTab(i, tty, name, classified[i], cwds, plain),
    ];
    final running = {for (final e in ps) ?e.conversationId, ...plain.values};
    return (tabs: tabs, runningConversationIds: running);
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

  /// Resolves every plain `jetski`, in iTerm2 or not, so that one outside a
  /// tab competes for conversations in its folder instead of losing them.
  Map<int, String> _resolvePlain(List<PsEntry> ps, Map<int, String> cwds) {
    final nowMs = clock().millisecondsSinceEpoch;
    final plain = <PlainJetski>[
      for (final j in ps)
        if (j.isJetski && j.conversationId == null)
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
      conversations: _loadHistory().values,
      claimed: {for (final e in ps) ?e.conversationId},
    );
  }

  /// This process and the ancestors that run `jtabs` too (such as `dart run`
  /// wrappers). Stops at the first other process, so a program that launched
  /// `jtabs` (an editor shelling out) still makes its tab busy.
  Set<int> _selfAndJtabsAncestors(Map<int, PsEntry> byPid) {
    final result = {selfPid};
    var parent = byPid[byPid[selfPid]?.ppid];
    while (parent != null && parent.isJtabs && result.add(parent.pid)) {
      parent = byPid[parent.ppid];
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
    if (res.exitCode != 0) {
      throw ProcessException(
        'osascript',
        const ['-e', '<list iTerm2 sessions>'],
        '${res.stderr}'.trim(),
        res.exitCode,
      );
    }
    return parseSessionList(res.stdout as String);
  }
}

/// iTerm2's trailing ` (job)` suffix on a session name.
final _jobSuffix = RegExp(r'\s*\(([^)]*)\)$');

/// Parses `tty|name` lines, dropping a trailing `(job)` suffix such as
/// `(jetski)` but keeping user text in parentheses, such as `api (staging)`.
List<(String, String)> parseSessionList(String stdout) {
  final sessions = <(String, String)>[];
  for (final line in stdout.split('\n')) {
    final idx = line.indexOf('|');
    if (idx <= 0) continue;
    final rawName = line.substring(idx + 1).trim();
    final job = _jobSuffix.firstMatch(rawName);
    final cleanName = job != null && isJobTitle(job.group(1)!)
        ? rawName.substring(0, job.start)
        : rawName;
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
  final idle = shell != null && foreground.every((e) => e.pid == shell.pid);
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
