import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:dotfiles/src/iterm_sessions/iterm_state_reader.dart';
import 'package:file/file.dart';
import 'package:path/path.dart' as p;

export 'package:dotfiles/src/iterm_sessions/iterm_state_reader.dart'
    show SavedSessionColor, parseSavedSessionXml, readItermSavedTabColors;

/// Function signature for running external processes (`osascript`, `ps`).
typedef ProcessRunner = Future<ProcessResult> Function(
  String executable,
  List<String> arguments,
);

/// An RGB color for an iTerm2 tab (0-255 per channel).
class RgbColor {
  const RgbColor(this.r, this.g, this.b);

  factory RgbColor.fromJson(Map<String, dynamic> json) =>
      RgbColor(json['r'] as int, json['g'] as int, json['b'] as int);

  final int r;
  final int g;
  final int b;

  /// Named palette of distinct iTerm2 tab colors.
  static const Map<String, RgbColor> palette = {
    'blue': RgbColor(66, 133, 244),
    'purple': RgbColor(161, 66, 244),
    'green': RgbColor(52, 168, 83),
    'orange': RgbColor(250, 123, 23),
    'teal': RgbColor(20, 184, 166),
    'yellow': RgbColor(251, 188, 4),
    'red': RgbColor(234, 67, 53),
    'pink': RgbColor(236, 72, 153),
  };

  /// Raw OSC 6 escape sequence understood by iTerm2 to color a tab.
  String toOsc6Raw() =>
      '\x1B]6;1;bg;red;brightness;$r\x07'
      '\x1B]6;1;bg;green;brightness;$g\x07'
      '\x1B]6;1;bg;blue;brightness;$b\x07';

  /// Shell `printf` command that sets the tab color before launching `jetski`.
  String toOsc6ShellPrintf() =>
      "printf '\\033]6;1;bg;red;brightness;$r\\a"
      "\\033]6;1;bg;green;brightness;$g\\a"
      "\\033]6;1;bg;blue;brightness;$b\\a'";

  Map<String, dynamic> toJson() => {'r': r, 'g': g, 'b': b};

  @override
  bool operator ==(Object other) =>
      other is RgbColor && other.r == r && other.g == g && other.b == b;

  @override
  int get hashCode => Object.hash(r, g, b);
}

/// Specification for a single iTerm2 Mayor tab and its Jetski conversation.
class TabSpec {
  const TabSpec({
    required this.name,
    required this.workspace,
    required this.conversationId,
    this.colorName,
    this.rgb,
  });

  factory TabSpec.fromJson(Map<String, dynamic> json) {
    final rawRgb = json['rgb'];
    final colorName = json['colorName'] as String?;
    return TabSpec(
      name: json['name'] as String,
      workspace: json['workspace'] as String,
      conversationId: json['conversationId'] as String,
      colorName: colorName,
      rgb: rawRgb is Map<String, dynamic>
          ? RgbColor.fromJson(rawRgb)
          : (colorName != null ? RgbColor.palette[colorName] : null),
    );
  }

  final String name;
  final String workspace;
  final String conversationId;
  final String? colorName;
  final RgbColor? rgb;

  Map<String, dynamic> toJson() => {
    'name': name,
    'workspace': workspace,
    'conversationId': conversationId,
    if (colorName != null) 'colorName': colorName,
    if (rgb != null) 'rgb': rgb!.toJson(),
  };
}

/// A recent CLI conversation entry discovered from `history.jsonl`.
class DiscoveredSession {
  const DiscoveredSession({
    required this.conversationId,
    required this.workspace,
    required this.lastTimestampMs,
    required this.firstPrompt,
    required this.lastPrompt,
  });

  final String conversationId;
  final String workspace;
  final int lastTimestampMs;
  final String firstPrompt;
  final String lastPrompt;
}

/// Reads `~/.gemini/jetski/cli/history.jsonl` and returns recent conversations.
List<DiscoveredSession> discoverRecentSessions({
  required FileSystem fs,
  required String historyPath,
  required DateTime now,
  Duration maxAge = const Duration(hours: 72),
}) {
  final file = fs.file(historyPath);
  if (!file.existsSync()) return const [];

  final cutoffMs = now.subtract(maxAge).millisecondsSinceEpoch;
  final grouped = <String, DiscoveredSession>{};

  for (final line in file.readAsLinesSync()) {
    final parsed = _parseHistoryLine(line);
    if (parsed == null) continue;
    final prev = grouped[parsed.conversationId];
    grouped[parsed.conversationId] = prev == null
        ? parsed
        : DiscoveredSession(
            conversationId: parsed.conversationId,
            workspace: parsed.workspace.isNotEmpty
                ? parsed.workspace
                : prev.workspace,
            lastTimestampMs: parsed.lastTimestampMs,
            firstPrompt: prev.firstPrompt,
            lastPrompt: parsed.lastPrompt,
          );
  }

  final recent =
      grouped.values.where((s) => s.lastTimestampMs >= cutoffMs).toList()
        ..sort((a, b) => b.lastTimestampMs.compareTo(a.lastTimestampMs));
  return recent;
}

DiscoveredSession? _parseHistoryLine(String line) {
  if (line.trim().isEmpty) return null;
  final Object? decoded;
  try {
    decoded = jsonDecode(line);
  } on FormatException {
    return null;
  }
  if (decoded is! Map<String, dynamic>) return null;
  final cid = decoded['conversationId'];
  final ts = decoded['timestamp'];
  if (cid is! String || cid.isEmpty || ts is! int) return null;
  final ws = decoded['workspace'] as String? ?? '';
  final display = decoded['display'] as String? ?? '';
  return DiscoveredSession(
    conversationId: cid,
    workspace: ws,
    lastTimestampMs: ts,
    firstPrompt: display,
    lastPrompt: display,
  );
}

/// Infers a friendly Mayor tab title and color from workspace/prompt cues.
TabSpec inferSessionConfig({
  required String conversationId,
  required String workspace,
  required String firstPrompt,
}) {
  final lowerPrompt = firstPrompt.toLowerCase();
  final base = p.basename(workspace);

  for (final color in RgbColor.palette.keys) {
    if (lowerPrompt.contains('$color tab')) {
      return TabSpec(
        name: '$base Mayor',
        workspace: workspace,
        conversationId: conversationId,
        colorName: color,
        rgb: RgbColor.palette[color],
      );
    }
  }

  final (name, color) = _defaultRoleForWorkspace(base, lowerPrompt);
  return TabSpec(
    name: name,
    workspace: workspace,
    conversationId: conversationId,
    colorName: color,
    rgb: RgbColor.palette[color],
  );
}

(String, String) _defaultRoleForWorkspace(String base, String lowerPrompt) {
  if (base == 'flutter-work') return ('Flutter Mayor', 'blue');
  if (base == 'skills_lint.dart') return ('skills_lint Mayor', 'green');
  if (base == 'devconfig') return ('devconfig Mayor', 'orange');
  if (lowerPrompt.contains('docs')) return ('Docs Mayor', 'purple');
  if (lowerPrompt.contains('persona') || lowerPrompt.contains('dangerous')) {
    return ('Persona Mayor', 'red');
  }
  if (lowerPrompt.contains('assistant')) return ('Mayor Assistant', 'yellow');
  return (base.isEmpty ? 'Jetski Mayor' : '$base Mayor', 'yellow');
}

/// Saves, snapshots, and restores iTerm2 Jetski Mayor tabs with colors.
class SessionManager {
  SessionManager({
    required this.fs,
    required this.manifestPath,
    ProcessRunner? runner,
    this.jetskiBinary = '/usr/local/bin/jetski',
  }) : runner = runner ?? Process.run;

  final FileSystem fs;
  final String manifestPath;
  final ProcessRunner runner;
  final String jetskiBinary;

  /// Persists [tabs] to [manifestPath].
  void saveManifest(List<TabSpec> tabs) {
    final file = fs.file(manifestPath);
    file.parent.createSync(recursive: true);
    final payload = {'tabs': tabs.map((t) => t.toJson()).toList()};
    file.writeAsStringSync(
      '${const JsonEncoder.withIndent('  ').convert(payload)}\n',
    );
  }

  /// Reads saved [TabSpec] entries from [manifestPath].
  List<TabSpec> loadManifest() {
    final file = fs.file(manifestPath);
    if (!file.existsSync()) return const [];
    final decoded = jsonDecode(file.readAsStringSync()) as Map<String, dynamic>;
    final rawTabs = decoded['tabs'] as List<dynamic>? ?? const [];
    return rawTabs
        .whereType<Map<String, dynamic>>()
        .map(TabSpec.fromJson)
        .toList();
  }

  /// Queries `ps` for currently running `jetski --conversation <id>` processes.
  Future<Set<String>> findOpenConversationIds() async {
    final res = await runner('ps', ['ax', '-o', 'command=']);
    if (res.exitCode != 0) return const {};
    final ids = <String>{};
    final pattern = RegExp(r'--conversation\s+([0-9a-fA-F-]{8,})');
    for (final line in (res.stdout as String).split('\n')) {
      final match = pattern.firstMatch(line);
      if (match != null) ids.add(match.group(1)!);
    }
    return ids;
  }

  /// Queries `ps` for TTY -> conversationId of running `jetski` processes.
  Future<Map<String, String>> _findTtyToConversationId() async {
    final res = await runner('ps', ['ax', '-o', 'tty=,command=']);
    if (res.exitCode != 0) return const {};
    final map = <String, String>{};
    final pattern = RegExp(r'^(\S+)\s+.*--conversation\s+([0-9a-fA-F-]{8,})');
    for (final line in (res.stdout as String).split('\n')) {
      final m = pattern.firstMatch(line.trim());
      if (m != null) map['/dev/${m.group(1)}'] = m.group(2)!;
    }
    return map;
  }

  /// Queries iTerm2 via AppleScript for live `(tty, sessionName)` in tab order.
  Future<List<(String, String)>> _queryLiveTabOrder() async {
    const script = '''
tell application "iTerm2"
  if (count of windows) = 0 then return ""
  set out to ""
  repeat with t in tabs of current window
    tell current session of t
      set out to out & (tty) & "|" & (name) & linefeed
    end tell
  end repeat
  return out
end tell
''';
    final res = await runner('osascript', ['-e', script]);
    if (res.exitCode != 0) return const [];
    final tabs = <(String, String)>[];
    for (final line in (res.stdout as String).split('\n')) {
      final idx = line.indexOf('|');
      if (idx > 0) {
        final rawName = line.substring(idx + 1).trim();
        final cleanName = rawName.replaceFirst(RegExp(r'\s*\([^)]*\)$'), '');
        tabs.add((line.substring(0, idx).trim(), cleanName));
      }
    }
    return tabs;
  }

  /// Captures active Jetski conversations in exact iTerm2 tab order (along with
  /// any custom UI tab colors in `restorable-state.sqlite`) and updates
  /// [manifestPath].
  Future<List<TabSpec>> snapshot({
    required String historyPath,
    required DateTime now,
    String? itermSqlitePath,
    Duration maxAge = const Duration(hours: 24),
  }) async {
    final existingById = {
      for (final tab in loadManifest()) tab.conversationId: tab,
    };
    final recentById = {
      for (final s in discoverRecentSessions(
        fs: fs,
        historyPath: historyPath,
        now: now,
        maxAge: const Duration(days: 30),
      ))
        s.conversationId: s,
    };

    final liveSpecs = await _snapshotFromLiveTabs(
      existingById: existingById,
      recentById: recentById,
      itermSqlitePath: itermSqlitePath,
    );
    if (liveSpecs.isNotEmpty) {
      saveManifest(liveSpecs);
      return liveSpecs;
    }

    final fallbackSpecs = await _snapshotFromProcessesOrHistory(
      existingById: existingById,
      recentById: recentById,
      historyPath: historyPath,
      now: now,
      maxAge: maxAge,
    );
    if (fallbackSpecs.isNotEmpty) saveManifest(fallbackSpecs);
    return fallbackSpecs;
  }

  Future<List<TabSpec>> _snapshotFromLiveTabs({
    required Map<String, TabSpec> existingById,
    required Map<String, DiscoveredSession> recentById,
    String? itermSqlitePath,
  }) async {
    final liveTabs = await _queryLiveTabOrder();
    if (liveTabs.isEmpty) return const [];
    final ttyToCid = await _findTtyToConversationId();
    if (ttyToCid.isEmpty) return const [];

    final home = Platform.environment['HOME'] ?? '';
    final sqlite =
        itermSqlitePath ??
        p.join(
          home,
          'Library',
          'Application Support',
          'iTerm2',
          'SavedState',
          'restorable-state.sqlite',
        );
    final ttyColors = fs.file(sqlite).existsSync()
        ? await readItermSavedTabColors(sqlitePath: sqlite, runner: runner)
        : const <String, RgbColor>{};

    final specs = <TabSpec>[];
    for (final (tty, tabTitle) in liveTabs) {
      final cid = ttyToCid[tty];
      if (cid == null) continue;
      final existing = existingById[cid];
      final info = recentById[cid];
      final liveColor = ttyColors[tty] ?? existing?.rgb;
      final ws = existing?.workspace ?? info?.workspace ?? home;
      final name = tabTitle.isNotEmpty
          ? tabTitle
          : (existing?.name ?? 'Jetski Mayor');
      specs.add(
        TabSpec(
          name: name,
          workspace: ws,
          conversationId: cid,
          colorName: existing?.colorName,
          rgb: liveColor,
        ),
      );
    }
    return specs;
  }

  Future<List<TabSpec>> _snapshotFromProcessesOrHistory({
    required Map<String, TabSpec> existingById,
    required Map<String, DiscoveredSession> recentById,
    required String historyPath,
    required DateTime now,
    required Duration maxAge,
  }) async {
    final openIds = await findOpenConversationIds();
    final targetIds = openIds.isNotEmpty
        ? openIds
        : discoverRecentSessions(
            fs: fs,
            historyPath: historyPath,
            now: now,
            maxAge: maxAge,
          ).map((s) => s.conversationId).toSet();

    final specs = <TabSpec>[];
    for (final cid in targetIds) {
      final existing = existingById[cid];
      if (existing != null) {
        specs.add(existing);
        continue;
      }
      final info = recentById[cid];
      if (info == null) continue;
      specs.add(
        inferSessionConfig(
          conversationId: cid,
          workspace: info.workspace,
          firstPrompt: info.firstPrompt,
        ),
      );
    }
    return specs;
  }

  /// Opens iTerm2 tabs for saved sessions not already running.
  Future<List<TabSpec>> restore({
    Set<String>? alreadyOpenConversationIds,
  }) async {
    final tabs = loadManifest();
    if (tabs.isEmpty) return const [];
    final openIds =
        alreadyOpenConversationIds ?? await findOpenConversationIds();
    final missing = tabs
        .where((t) => !openIds.contains(t.conversationId))
        .toList();
    if (missing.isEmpty) return const [];

    final script = _buildRestoreAppleScript(missing);
    final result = await runner('osascript', ['-e', script]);
    if (result.exitCode != 0) {
      throw ProcessException(
        'osascript',
        const ['-e', '<script>'],
        '${result.stderr}'.trim(),
        result.exitCode,
      );
    }
    return missing;
  }

  String _buildRestoreAppleScript(List<TabSpec> tabs) {
    final buf = StringBuffer()
      ..writeln('tell application "iTerm2"')
      ..writeln('  if (count of windows) = 0 then')
      ..writeln('    create window with default profile')
      ..writeln('  end if')
      ..writeln('  tell current window');

    for (final tab in tabs) {
      final cmd = _buildShellCommand(tab);
      buf
        ..writeln('    set newTab to (create tab with default profile)')
        ..writeln('    tell current session of newTab')
        ..writeln('      set name to "${_escapeAppleScript(tab.name)}"')
        ..writeln('      write text "${_escapeAppleScript(cmd)}"')
        ..writeln('    end tell');
    }

    buf
      ..writeln('  end tell')
      ..writeln('end tell');
    return buf.toString();
  }

  String _buildShellCommand(TabSpec tab) {
    final parts = <String>[];
    if (tab.rgb != null) {
      parts.add(tab.rgb!.toOsc6ShellPrintf());
    }
    parts
      ..add('cd ${_shellQuote(tab.workspace)}')
      ..add(
        '${_shellQuote(jetskiBinary)} --dangerously-skip-permissions '
        '--conversation ${_shellQuote(tab.conversationId)}',
      );
    return parts.join(' && ');
  }
}

String _shellQuote(String value) => "'${value.replaceAll("'", r"'\''")}'";

String _escapeAppleScript(String value) =>
    value.replaceAll(r'\', r'\\').replaceAll('"', r'\"');

/// Entrypoint logic for the `jetski_tabs.dart` CLI.
Future<int> runJetskiTabsCli(
  List<String> args, {
  required FileSystem fs,
  ProcessRunner? runner,
  StringSink? out,
  StringSink? err,
}) async {
  final stdoutSink = out ?? stdout;
  final stderrSink = err ?? stderr;
  final home = Platform.environment['HOME'] ?? '';
  final parser = _buildCliParser(home);

  final ArgResults opts;
  try {
    opts = parser.parse(args);
  } on FormatException catch (e) {
    stderrSink.writeln(e.message);
    stderrSink.writeln(_usageText(parser));
    return 64;
  }

  if (opts.flag('help')) {
    stdoutSink.writeln(_usageText(parser));
    return 0;
  }

  final command = opts.rest.isEmpty ? 'restore' : opts.rest.first;
  final manager = SessionManager(
    fs: fs,
    manifestPath: opts.option('manifest')!,
    runner: runner,
  );

  return _dispatchCommand(
    command: command,
    rest: opts.rest.skip(1).toList(),
    historyPath: opts.option('history')!,
    manager: manager,
    out: stdoutSink,
    err: stderrSink,
  );
}

ArgParser _buildCliParser(String home) => ArgParser()
  ..addOption(
    'manifest',
    abbr: 'm',
    defaultsTo: p.join(home, '.config', 'jetski-tabs.json'),
    help: 'Path to saved iTerm2 tab manifest JSON.',
  )
  ..addOption(
    'history',
    defaultsTo: p.join(home, '.gemini', 'jetski', 'cli', 'history.jsonl'),
    help: 'Path to Jetski CLI history.jsonl.',
  )
  ..addFlag('help', abbr: 'h', negatable: false, help: 'Show usage.');

String _usageText(ArgParser parser) =>
    'Usage: dart run bin/jetski_tabs.dart <restore|snapshot|list|color> '
    '[options]\n'
    'Colors: ${RgbColor.palette.keys.join(', ')}\n\n'
    '${parser.usage}';

Future<int> _dispatchCommand({
  required String command,
  required List<String> rest,
  required String historyPath,
  required SessionManager manager,
  required StringSink out,
  required StringSink err,
}) async {
  switch (command) {
    case 'list':
      return _runList(manager, out);
    case 'snapshot':
      return _runSnapshot(manager, historyPath, out);
    case 'restore':
      return _runRestore(manager, out);
    case 'color':
      return _runColor(rest, out, err);
    default:
      err.writeln(
        'Unknown subcommand "$command". Expected restore|snapshot|list|color.',
      );
      return 64;
  }
}

int _runList(SessionManager manager, StringSink out) {
  final tabs = manager.loadManifest();
  if (tabs.isEmpty) {
    out.writeln('No saved tabs in ${manager.manifestPath}.');
    return 0;
  }
  for (final t in tabs) {
    final color = t.colorName ?? 'default';
    out.writeln(
      '${t.name.padRight(20)} [$color]  ${t.conversationId}  (${t.workspace})',
    );
  }
  return 0;
}

Future<int> _runSnapshot(
  SessionManager manager,
  String historyPath,
  StringSink out,
) async {
  final saved = await manager.snapshot(
    historyPath: historyPath,
    now: DateTime.now(),
  );
  out.writeln('Saved ${saved.length} tab(s) to ${manager.manifestPath}.');
  return 0;
}

Future<int> _runRestore(SessionManager manager, StringSink out) async {
  final restored = await manager.restore();
  out.writeln(
    restored.isEmpty
        ? 'All saved Mayor tabs are already open.'
        : 'Restored ${restored.length} iTerm2 tab(s): '
              '${restored.map((t) => t.name).join(', ')}.',
  );
  return 0;
}

int _runColor(List<String> rest, StringSink out, StringSink err) {
  final colorName = rest.isEmpty ? '' : rest.first.toLowerCase();
  final rgb = RgbColor.palette[colorName];
  if (rgb == null) {
    err.writeln('Specify a color: ${RgbColor.palette.keys.join(', ')}');
    return 64;
  }
  out.write(rgb.toOsc6Raw());
  return 0;
}
