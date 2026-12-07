import 'package:path/path.dart' as p;

/// Arguments for `ps` that [parsePsOutput] understands.
const psArguments = ['ax', '-o', 'pid=,ppid=,tty=,stat=,etime=,command='];

/// Matches `--conversation <id>` and `--conversation=<id>` (the form Jetski
/// prints in its resume hint).
final _conversationFlag = RegExp(
  r'''--conversation(?:=|\s+)['"]?([0-9a-fA-F][0-9a-fA-F-]{7,})''',
);

const _shellNames = {'zsh', 'bash', 'sh', 'fish', 'tcsh', 'ksh', 'dash'};

/// One row of `ps` output.
class PsEntry {
  const PsEntry({
    required this.pid,
    required this.ppid,
    required this.tty,
    required this.stat,
    required this.elapsed,
    required this.command,
  });

  final int pid;
  final int ppid;

  /// Controlling terminal as a device path (`/dev/ttys002`), or null.
  final String? tty;
  final String stat;
  final Duration elapsed;
  final String command;

  /// Whether the process is in its terminal's foreground process group.
  bool get isForeground => stat.contains('+');

  /// Basename of the executable without a login-shell `-` prefix.
  String get executableName => _jobName(command.split(RegExp(r'\s+')).first);

  bool get isJetski => executableName == 'jetski';

  bool get isShell => _shellNames.contains(executableName);

  bool get isLogin => executableName == 'login';

  /// Whether this process runs the `jtabs` CLI: the compiled `jtabs`
  /// executable, or `dart` running `jetski_tabs.dart`.
  bool get isJtabs =>
      executableName == 'jtabs' || command.contains('jetski_tabs.dart');

  /// The conversation named on a Jetski command line, if any.
  String? get conversationId =>
      isJetski ? conversationIdFromCommand(command) : null;
}

/// Extracts the `--conversation` value from a command line.
String? conversationIdFromCommand(String command) =>
    _conversationFlag.firstMatch(command)?.group(1);

String _jobName(String executable) {
  final name = p.basename(executable.trim());
  return name.startsWith('-') ? name.substring(1) : name;
}

/// Whether [title] is what iTerm2 shows for a session the user hasn't
/// named: the job it runs, such as `-zsh`, `cd` or `jetskic`.
bool isJobTitle(String title) {
  final name = _jobName(title);
  return name.isEmpty ||
      _shellNames.contains(name) ||
      const {'login', 'cd', 'jetski', 'jetskic'}.contains(name);
}

final _psLine = RegExp(r'^\s*(\d+)\s+(\d+)\s+(\S+)\s+(\S+)\s+(\S+)\s+(.*)$');

/// Parses the output of `ps` run with [psArguments].
List<PsEntry> parsePsOutput(String stdout) {
  final entries = <PsEntry>[];
  for (final line in stdout.split('\n')) {
    final m = _psLine.firstMatch(line);
    if (m == null) continue;
    final elapsed = parseEtime(m.group(5)!);
    if (elapsed == null) continue;
    final tty = m.group(3)!;
    entries.add(
      PsEntry(
        pid: int.parse(m.group(1)!),
        ppid: int.parse(m.group(2)!),
        tty: tty.startsWith('?') ? null : '/dev/$tty',
        stat: m.group(4)!,
        elapsed: elapsed,
        command: m.group(6)!.trim(),
      ),
    );
  }
  return entries;
}

/// Parses a `ps` `etime` value: `[[dd-]hh:]mm:ss`.
Duration? parseEtime(String raw) {
  final dash = raw.indexOf('-');
  final days = dash < 0 ? 0 : int.tryParse(raw.substring(0, dash));
  final parts = raw.substring(dash + 1).split(':').map(int.tryParse).toList();
  if (days == null || parts.length < 2 || parts.length > 3) return null;
  if (dash >= 0 && parts.length != 3) return null;
  if (parts.contains(null)) return null;
  final values = parts.cast<int>();
  final hours = values.length == 3 ? values[0] : 0;
  return Duration(
    days: days,
    hours: hours,
    minutes: values[values.length - 2],
    seconds: values.last,
  );
}

/// Parses `lsof -a -d cwd -Fn -p <pids>` output into pid -> working folder.
Map<int, String> parseLsofCwds(String stdout) {
  final cwds = <int, String>{};
  int? current;
  for (final line in stdout.split('\n')) {
    if (line.startsWith('p')) {
      current = int.tryParse(line.substring(1).trim());
    } else if (line.startsWith('n') && current != null) {
      cwds[current] = line.substring(1).trim();
    }
  }
  return cwds;
}
