import 'dart:convert';
import 'dart:io';

import 'package:args/args.dart';
import 'package:dotfiles/src/iterm_sessions/history.dart';
import 'package:dotfiles/src/iterm_sessions/iterm_state_reader.dart';
import 'package:dotfiles/src/iterm_sessions/live_tabs.dart';
import 'package:dotfiles/src/iterm_sessions/models.dart';
import 'package:dotfiles/src/iterm_sessions/process_lock.dart';
import 'package:dotfiles/src/iterm_sessions/process_table.dart' show isJobTitle;
import 'package:dotfiles/src/iterm_sessions/restore_planner.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:file/file.dart';
import 'package:file/local.dart';
import 'package:path/path.dart' as p;

export 'package:dotfiles/src/iterm_sessions/history.dart'
    show discoverRecentSessions, summarizeHistory;
export 'package:dotfiles/src/iterm_sessions/iterm_state_reader.dart'
    show SavedSessionColor, parseSavedSessionXml, readItermSavedTabColors;
export 'package:dotfiles/src/iterm_sessions/live_tabs.dart'
    show LiveTab, PlainJetski, TabActivity, resolvePlainJetskiConversations;
export 'package:dotfiles/src/iterm_sessions/models.dart';
export 'package:dotfiles/src/iterm_sessions/restore_planner.dart'
    show RestorePlan, planRestore;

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
    required this.historyPath,
    String? homeDir,
    ProcessRunner? runner,
    this.jetskiBinary = '/usr/local/bin/jetski',
    DateTime Function()? clock,
    int? selfPid,
    Future<void> Function(Duration)? sleep,
    this.settleAttempts = 3,
    this.settleDelay = const Duration(seconds: 2),
    bool Function(String path)? tryLock,
  }) : homeDir = homeDir ?? Platform.environment['HOME'] ?? '',
       runner = runner ?? Process.run,
       clock = clock ?? DateTime.now,
       selfPid = selfPid ?? pid,
       sleep = sleep ?? Future<void>.delayed,
       tryLock = tryLock ?? _defaultTryLock(fs);

  final FileSystem fs;
  final String manifestPath;

  /// Jetski CLI `history.jsonl`, used to name conversations of tabs that run
  /// `jetski` without `--conversation`.
  final String historyPath;
  final String homeDir;
  final ProcessRunner runner;
  final String jetskiBinary;
  final DateTime Function() clock;
  final int selfPid;
  final Future<void> Function(Duration) sleep;

  /// Takes the lock that keeps a second `watch` loop from running.
  final bool Function(String path) tryLock;

  /// How many times `restore` re-reads the tabs while some are busy and a
  /// saved tab has no match. Right after login, restored tabs may still be
  /// running their shell startup files.
  final int settleAttempts;
  final Duration settleDelay;

  /// Snapshots in a row a saved tab may be missing before `watch` drops it.
  static const watchGraceSnapshots = 3;

  /// File that records the pid of the running `watch` loop.
  String get watchLockPath => '$manifestPath.watch.pid';

  LiveTabReader get _reader => _readerWithHistory();

  LiveTabReader _readerWithHistory([
    Map<String, DiscoveredSession> Function()? loadHistory,
  ]) => LiveTabReader(
    fs: fs,
    runner: runner,
    historyPath: historyPath,
    clock: clock,
    selfPid: selfPid,
    loadHistory: loadHistory,
  );

  Map<String, DiscoveredSession> Function() _lazyHistory() {
    Map<String, DiscoveredSession>? cached;
    return () => cached ??= summarizeHistory(fs: fs, historyPath: historyPath);
  }

  /// Persists [tabs] to [manifestPath]. Returns false when the file already
  /// held the same content. Before replacing a manifest, copies it to
  /// [backupPath].
  bool saveManifest(List<TabSpec> tabs) {
    final file = fs.file(manifestPath);
    final payload = {'tabs': tabs.map((t) => t.toJson()).toList()};
    final text = '${const JsonEncoder.withIndent('  ').convert(payload)}\n';
    final previous = _readManifestText();
    if (previous == text) return false;
    file.parent.createSync(recursive: true);
    if (previous != null) fs.file(backupPath).writeAsStringSync(previous);
    file.writeAsStringSync(text);
    return true;
  }

  /// Copy of the manifest as it was before the last change.
  String get backupPath => '$manifestPath.bak';

  /// Reads saved [TabSpec] entries from [manifestPath].
  ///
  /// Returns an empty list if the file doesn't exist, and throws a
  /// [FormatException] if its content isn't a valid manifest.
  List<TabSpec> loadManifest() {
    final text = _readManifestText();
    if (text == null) return const [];
    try {
      final decoded = jsonDecode(text) as Map<String, dynamic>;
      final rawTabs = decoded['tabs'] as List<dynamic>? ?? const [];
      return rawTabs
          .whereType<Map<String, dynamic>>()
          .map(TabSpec.fromJson)
          .toList();
    } on TypeError catch (e) {
      throw FormatException('Invalid manifest $manifestPath: $e');
    }
  }

  String? _readManifestText() {
    final file = fs.file(manifestPath);
    return file.existsSync() ? file.readAsStringSync() : null;
  }

  /// Conversation ids named by running `jetski --conversation` processes.
  Future<Set<String>> findOpenConversationIds() async => {
    for (final e in await _reader.readProcesses()) ?e.conversationId,
  };

  /// Captures the iTerm2 tabs that run `jetski`, in tab order (along with
  /// any custom UI tab colors in `restorable-state.sqlite`), and saves them to
  /// [manifestPath].
  ///
  /// When no tab runs `jetski`, the manifest is left alone, so a snapshot
  /// taken after a reboot but before `restore` never replaces the saved tabs.
  /// With [historyFallback], it instead saves running `jetski` processes, or
  /// conversations active in history within [maxAge].
  Future<List<TabSpec>> snapshot({
    String? itermSqlitePath,
    bool historyFallback = false,
    Duration maxAge = const Duration(hours: 24),
  }) async {
    final history = _lazyHistory();
    final liveSpecs = await _snapshotFromLiveTabs(
      itermSqlitePath: itermSqlitePath,
      loadHistory: history,
    );
    if (liveSpecs.isNotEmpty) {
      saveManifest(liveSpecs);
      return liveSpecs;
    }
    if (!historyFallback) return const [];

    final fallbackSpecs = await _snapshotFromProcessesOrHistory(
      existingById: _manifestById(),
      summaries: history(),
      maxAge: maxAge,
    );
    if (fallbackSpecs.isNotEmpty) saveManifest(fallbackSpecs);
    return fallbackSpecs;
  }

  Map<String, TabSpec> _manifestById() => {
    for (final tab in loadManifest()) tab.conversationId: tab,
  };

  Future<List<TabSpec>> _snapshotFromLiveTabs({
    required Map<String, DiscoveredSession> Function() loadHistory,
    String? itermSqlitePath,
  }) async {
    final jetskiTabs = (await _readerWithHistory(
      loadHistory,
    ).read()).where((t) => t.conversationId != null).toList();
    if (jetskiTabs.isEmpty) return const [];

    final existingById = _manifestById();
    final summaries = loadHistory();
    final sqlite = itermSqlitePath ?? _defaultItermSqlitePath(homeDir);
    final ttyColors = fs.file(sqlite).existsSync()
        ? await readItermSavedTabColors(
            sqlitePath: sqlite,
            runner: runner,
            fs: fs,
          )
        : const <String, RgbColor>{};

    return [
      for (final tab in jetskiTabs)
        _specForLiveTab(
          tab,
          existing: existingById[tab.conversationId],
          info: summaries[tab.conversationId],
          liveColor: ttyColors[tab.tty],
          home: homeDir,
        ),
    ];
  }

  TabSpec _specForLiveTab(
    LiveTab tab, {
    required TabSpec? existing,
    required DiscoveredSession? info,
    required RgbColor? liveColor,
    required String home,
  }) {
    final workspace = tab.cwd ?? existing?.workspace ?? info?.workspace ?? home;
    final fallback =
        existing ??
        inferSessionConfig(
          conversationId: tab.conversationId!,
          workspace: workspace,
          firstPrompt: info?.firstPrompt ?? '',
        );
    return TabSpec(
      name: isJobTitle(tab.name) ? fallback.name : tab.name,
      workspace: workspace,
      conversationId: tab.conversationId!,
      colorName: fallback.colorName,
      rgb: liveColor ?? fallback.rgb,
    );
  }

  Future<List<TabSpec>> _snapshotFromProcessesOrHistory({
    required Map<String, TabSpec> existingById,
    required Map<String, DiscoveredSession> summaries,
    required Duration maxAge,
  }) async {
    final openIds = await findOpenConversationIds();
    final targetIds = openIds.isNotEmpty
        ? openIds
        : recentSessions(
            summaries.values,
            now: clock(),
            maxAge: maxAge,
          ).map((s) => s.conversationId).toSet();

    // Saved tabs keep their manifest order; new ones follow.
    final specs = [
      for (final saved in existingById.values)
        if (targetIds.contains(saved.conversationId)) saved,
    ];
    for (final cid in targetIds) {
      if (existingById.containsKey(cid)) continue;
      final info = summaries[cid];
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

  /// Resumes saved conversations that are not already running.
  ///
  /// Each saved tab is resumed in an idle shell tab in the same folder (as
  /// iTerm2 leaves them after restoring its windows at login); only saved
  /// tabs without such a match get a new tab. See [planRestore].
  Future<RestorePlan> restore() async {
    final manifest = loadManifest();
    if (manifest.isEmpty) {
      return const RestorePlan(reuse: [], open: [], alreadyRunning: []);
    }

    var (plan, anyBusy) = await _planRestore(manifest);
    for (
      var i = 0;
      i < settleAttempts && plan.open.isNotEmpty && anyBusy;
      i++
    ) {
      await sleep(settleDelay);
      (plan, anyBusy) = await _planRestore(manifest);
    }
    if (plan.reuse.isEmpty && plan.open.isEmpty) return plan;

    final result = await runner('osascript', [
      '-e',
      _buildRestoreAppleScript(plan),
    ]);
    if (result.exitCode != 0) {
      throw ProcessException(
        'osascript',
        const ['-e', '<script>'],
        '${result.stderr}'.trim(),
        result.exitCode,
      );
    }
    return plan;
  }

  Future<(RestorePlan, bool)> _planRestore(List<TabSpec> manifest) async {
    final (:tabs, :runningConversationIds) = await _reader.readState();
    final plan = planRestore(
      manifest: manifest,
      tabs: tabs,
      runningConversationIds: runningConversationIds,
    );
    return (plan, tabs.any((t) => t.activity == TabActivity.busy));
  }

  String _buildRestoreAppleScript(RestorePlan plan) {
    final buf = StringBuffer();
    if (plan.reuse.isNotEmpty) {
      buf.write(_resumeInTtyHandler);
      for (final (tab, spec) in plan.reuse) {
        buf.writeln(
          'resumeInTty("${_escapeAppleScript(tab.tty)}", '
          '"${_escapeAppleScript(spec.name)}", '
          '"${_escapeAppleScript(_buildShellCommand(spec))}")',
        );
      }
    }
    if (plan.open.isNotEmpty) _writeOpenTabs(buf, plan.open);
    return buf.toString();
  }

  void _writeOpenTabs(StringBuffer buf, List<TabSpec> tabs) {
    buf
      ..writeln('tell application "iTerm2"')
      ..writeln('  if (count of windows) = 0 then')
      ..writeln('    create window with default profile')
      ..writeln('  end if')
      ..writeln('  tell current window');
    for (final tab in tabs) {
      buf
        ..writeln('    set newTab to (create tab with default profile)')
        ..writeln('    tell current session of newTab')
        ..writeln('      set name to "${_escapeAppleScript(tab.name)}"')
        ..writeln(
          '      write text "${_escapeAppleScript(_buildShellCommand(tab))}"',
        )
        ..writeln('    end tell');
    }
    buf
      ..writeln('  end tell')
      ..writeln('end tell');
  }

  String _buildShellCommand(TabSpec tab) => [
    ?tab.rgb?.toOsc6ShellPrintf(),
    'cd ${_shellQuote(tab.workspace)}',
    '${_shellQuote(jetskiBinary)} --dangerously-skip-permissions '
        '--conversation=${_shellQuote(tab.conversationId)}',
  ].join(' && ');

  /// Takes snapshots every [interval] so the manifest tracks the open tabs.
  ///
  /// Each snapshot saves the tabs that run `jetski`, in tab order. A saved
  /// tab that is not running stays in the manifest, after the running ones,
  /// until it has been missing from [watchGraceSnapshots] snapshots in a row,
  /// so a conversation that is restarting or not yet resumed is not lost.
  /// Nothing is written while no tab runs `jetski`.
  ///
  /// Only one loop runs per manifest: the loop records its pid in
  /// [watchLockPath] (an OS lock released when the process exits), and a second
  /// `watch` exits while the first runs.
  /// Returns 0 after [maxIterations] snapshots (forever when null), or right
  /// away when another loop holds the lock.
  Future<int> watch({
    required Duration interval,
    required StringSink out,
    required StringSink err,
    int? maxIterations,
  }) async {
    if (!tryLock(watchLockPath)) {
      out.writeln('jtabs watch is already running.');
      return 0;
    }
    final misses = <String, int>{};
    for (var i = 0; maxIterations == null || i < maxIterations; i++) {
      await sleep(interval);
      try {
        final saved = await _watchSnapshot(misses);
        if (saved != null) {
          out.writeln('Saved ${saved.length} tab(s) to $manifestPath.');
        }
      } on Exception catch (e) {
        err.writeln('jtabs watch: snapshot failed: $e');
      }
    }
    return 0;
  }

  /// Snapshots the live tabs, keeping recently missing saved tabs. Returns
  /// the saved tabs, or null when the manifest did not change.
  Future<List<TabSpec>?> _watchSnapshot(Map<String, int> misses) async {
    final live = await _snapshotFromLiveTabs(loadHistory: _lazyHistory());
    if (live.isEmpty) return null;
    final liveIds = {for (final t in live) t.conversationId};
    misses.removeWhere((cid, _) => liveIds.contains(cid));
    final kept = <TabSpec>[];
    for (final saved in loadManifest()) {
      if (liveIds.contains(saved.conversationId)) continue;
      final count = misses.update(
        saved.conversationId,
        (n) => n + 1,
        ifAbsent: () => 1,
      );
      if (count < watchGraceSnapshots) kept.add(saved);
    }
    final tabs = [...live, ...kept];
    return saveManifest(tabs) ? tabs : null;
  }
}

String _defaultItermSqlitePath(String home) => p.join(
  home,
  'Library',
  'Application Support',
  'iTerm2',
  'SavedState',
  'restorable-state.sqlite',
);

/// AppleScript handler that types a command into the session on a tty.
const _resumeInTtyHandler = '''
on resumeInTty(targetTty, tabName, shellCommand)
  tell application "iTerm2"
    repeat with w in windows
      repeat with t in tabs of w
        repeat with s in sessions of t
          if (tty of s) is targetTty then
            tell s
              set name to tabName
              write text shellCommand
            end tell
            return
          end if
        end repeat
      end repeat
    end repeat
  end tell
end resumeInTty
''';

String _shellQuote(String value) => "'${value.replaceAll("'", r"'\''")}'";

String _escapeAppleScript(String value) =>
    value.replaceAll(r'\', r'\\').replaceAll('"', r'\"');

/// Entrypoint logic for the `jetski_tabs.dart` CLI.
Future<int> runJetskiTabsCli(
  List<String> args, {
  required FileSystem fs,
  String? homeDir,
  ProcessRunner? runner,
  StringSink? out,
  StringSink? err,
}) async {
  final stdoutSink = out ?? stdout;
  final stderrSink = err ?? stderr;
  final home = homeDir ?? Platform.environment['HOME'] ?? '';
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
    historyPath: opts.option('history')!,
    homeDir: home,
    runner: runner,
  );

  return _dispatchCommand(
    command: command,
    rest: opts.rest.skip(1).toList(),
    interval: opts.option('interval')!,
    historyFallback: opts.flag('history-fallback'),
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
  ..addOption(
    'interval',
    defaultsTo: '300',
    help: 'Seconds between snapshots for `watch`.',
  )
  ..addFlag(
    'history-fallback',
    negatable: false,
    help:
        'For `snapshot`: when no tab runs jetski, save running jetski '
        'processes or conversations from the last 24 hours of history.',
  )
  ..addFlag('help', abbr: 'h', negatable: false, help: 'Show usage.');

String _usageText(ArgParser parser) =>
    'Usage: dart run bin/jetski_tabs.dart '
    '<restore|snapshot|watch|list|color> [options]\n'
    'Colors: ${RgbColor.palette.keys.join(', ')}\n\n'
    '${parser.usage}';

Future<int> _dispatchCommand({
  required String command,
  required List<String> rest,
  required String interval,
  required bool historyFallback,
  required SessionManager manager,
  required StringSink out,
  required StringSink err,
}) async {
  switch (command) {
    case 'list':
      return _runList(manager, out);
    case 'snapshot':
      return _runSnapshot(manager, out, historyFallback: historyFallback);
    case 'restore':
      return _runRestore(manager, out);
    case 'watch':
      return _runWatch(manager, interval, out, err);
    case 'color':
      return _runColor(rest, out, err);
    default:
      err.writeln(
        'Unknown subcommand "$command". '
        'Expected restore|snapshot|watch|list|color.',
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
  StringSink out, {
  required bool historyFallback,
}) async {
  final saved = await manager.snapshot(historyFallback: historyFallback);
  out.writeln(
    saved.isEmpty
        ? 'No tab runs jetski; left ${manager.manifestPath} unchanged.'
        : 'Saved ${saved.length} tab(s) to ${manager.manifestPath}.',
  );
  return 0;
}

Future<int> _runRestore(SessionManager manager, StringSink out) async {
  final plan = await manager.restore();
  if (plan.reuse.isEmpty && plan.open.isEmpty) {
    out.writeln('All saved Mayor tabs are already open.');
    return 0;
  }
  String names(Iterable<TabSpec> tabs) => tabs.map((t) => t.name).join(', ');
  if (plan.reuse.isNotEmpty) {
    out.writeln(
      'Resumed ${plan.reuse.length} tab(s) in place: '
      '${names(plan.reuse.map((r) => r.$2))}.',
    );
  }
  if (plan.open.isNotEmpty) {
    out.writeln('Opened ${plan.open.length} new tab(s): ${names(plan.open)}.');
  }
  return 0;
}

Future<int> _runWatch(
  SessionManager manager,
  String rawInterval,
  StringSink out,
  StringSink err,
) {
  final seconds = int.tryParse(rawInterval);
  if (seconds == null || seconds <= 0) {
    err.writeln('--interval must be a positive number of seconds.');
    return Future.value(64);
  }
  return manager.watch(
    interval: Duration(seconds: seconds),
    out: out,
    err: err,
  );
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

final _memoryLocks = Expando<Set<String>>('jtabs_memory_locks');

/// Uses an OS file lock on [LocalFileSystem] and a filesystem-scoped in-memory
/// set for non-local test filesystems so tests never touch the host disk.
bool Function(String path) _defaultTryLock(FileSystem fs) {
  if (fs is LocalFileSystem) return tryHoldExclusiveLock;
  return (path) {
    final held = _memoryLocks[fs] ??= <String>{};
    return held.add(p.normalize(path));
  };
}
