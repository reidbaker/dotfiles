/// Clicks **Run tests now** on a `Flutter Roll on Borg / Google testing`
/// GitHub check run using a signed-in macOS Google Chrome window.
///
/// Usage:
/// `dart run_google_testing.dart [--dry-run] [--user <login>]`
/// `[--window-url <substring>] <flutter|packages> <pr> <check_run_id>`
///
/// By default, the script finds a Google Chrome window containing an open
/// `https://github.com/` tab signed in as `--user` (default `reidbaker`).
/// Pass `--window-url <substring>` (or set `CHROME_WINDOW_URL_MATCH`) to
/// select the target Chrome window by a tab URL substring instead.
///
/// It opens `https://github.com/flutter/<repo>/pull/<pr>/checks?check_run_id=<id>`
/// in a background tab, verifies the URL, signed-in user, waiting heading, and
/// exact `run_tests_now` submit button, clicks it (unless `--dry-run`), waits
/// for GitHub's confirmation flash banner, and closes only that tab on exit.
library;

import 'dart:convert';
import 'dart:io';

/// Exit code when the button was clicked and confirmed (or `--dry-run` passed).
const int exitSuccess = 0;

/// Exit code for `osascript`, Chrome permission, URL guard, or tab errors.
const int exitChromeError = 1;

/// Exit code when no matching Chrome window is open.
const int exitNoWindow = 2;

/// Exit code when the check run is not waiting or the button is unavailable.
const int exitNotReady = 3;

/// Exit code when GitHub is signed out or signed in as a different user.
const int exitWrongUser = 4;

/// Exit code when the button was clicked but confirmation was not observed.
const int exitUnconfirmed = 5;

/// Exit code for invalid command-line arguments.
const int exitUsage = 64;

/// Default GitHub login expected in the Chrome session.
const String defaultExpectedUser = 'reidbaker';

/// Optional environment variable specifying a tab URL substring for window
/// selection when `--window-url` is not passed.
const String windowUrlEnvVar = 'CHROME_WINDOW_URL_MATCH';

/// Check-run heading expected before clicking **Run tests now**.
const String waitingHeadingText = 'Waiting for PR approval by a Googler';

/// Submit button label for triggering Google testing.
const String runTestsButtonLabel = 'Run tests now';

/// Flash banner text rendered by GitHub after requesting the action.
const String confirmationBannerText =
    "You have successfully requested 'Run tests now' on Google testing.";

const _usage =
    'Usage: dart run_google_testing.dart [--dry-run] [--user <login>] '
    '[--window-url <substring>] <flutter|packages> <pr> <check_run_id>';
const _defaultPollCount = 8;
const _defaultConfirmPollCount = 10;
const _defaultPollInterval = Duration(seconds: 2);

final _positiveIntPattern = RegExp(r'^[1-9][0-9]*$');
final _githubLoginPattern = RegExp(
  r'^[A-Za-z0-9](?:[A-Za-z0-9-]{0,37}[A-Za-z0-9])?$',
);

/// Signature for invoking `osascript` with arguments.
typedef OsaRunner = Future<ProcessResult> Function(List<String> args);

/// Parsed and validated invocation parameters.
final class RunConfig {
  /// Creates a validated run configuration.
  const RunConfig({
    required this.repo,
    required this.pr,
    required this.checkRunId,
    this.expectedUser = defaultExpectedUser,
    this.windowUrlMatch,
    this.dryRun = false,
  });

  /// Repository short name under `flutter/` (`flutter` or `packages`).
  final String repo;

  /// Pull request number (positive decimal integer string).
  final String pr;

  /// GitHub check run ID (positive decimal integer string).
  final String checkRunId;

  /// Expected signed-in GitHub login in Chrome.
  final String expectedUser;

  /// Optional tab URL substring used to locate the Chrome window.
  final String? windowUrlMatch;

  /// When true, verifies all guards without clicking the submit button.
  final bool dryRun;

  /// Path portion of the PR checks page.
  String get checksPath => '/flutter/$repo/pull/$pr/checks';

  /// Full URL of the PR checks page for [checkRunId].
  Uri get checkRunUri =>
      Uri.https('github.com', checksPath, {'check_run_id': checkRunId});

  /// Prefix of the PR checks page URL without query parameters.
  String get checksPrefix => 'https://github.com$checksPath';

  /// Query parameter identifying [checkRunId].
  String get checkRunQuery => 'check_run_id=$checkRunId';

  /// Prefix of the direct check-run URL used for POST/redirect validation.
  String get runsPrefix => 'https://github.com/flutter/$repo/runs/$checkRunId';

  /// Expected `action` pathname on the `Run tests now` `<form>`.
  String get expectedActionPath =>
      '/flutter/$repo/runs/$checkRunId/request_action';
}

/// Failure mapped to a documented process exit code.
final class RunGoogleTestingException implements Exception {
  /// Creates an exception with [exitCode] and human-readable [message].
  const RunGoogleTestingException(this.exitCode, this.message);

  /// Process exit code to return.
  final int exitCode;

  /// Diagnostic error message.
  final String message;

  @override
  String toString() => message;
}

Future<void> main(List<String> args) async {
  final parsed = parseArgs(args);
  if (parsed.showHelp) {
    stdout.writeln(_usage);
    return;
  }
  if (parsed.error != null) {
    stderr
      ..writeln('Error: ${parsed.error}')
      ..writeln(_usage);
    exit(exitUsage);
  }
  try {
    await runGoogleTesting(parsed.config!);
  } on RunGoogleTestingException catch (e) {
    stderr.writeln('Error: ${e.message}');
    exit(e.exitCode);
  }
}

/// Parses and validates CLI [args], optionally reading [windowUrlEnvVar] from
/// [environment] (defaults to [Platform.environment]).
({RunConfig? config, String? error, bool showHelp}) parseArgs(
  List<String> args, {
  Map<String, String>? environment,
}) {
  final state = _ArgParseState();
  final flagError = _parseFlagTokens(args, state);
  if (state.showHelp) return (config: null, error: null, showHelp: true);
  if (flagError != null) {
    return (config: null, error: flagError, showHelp: false);
  }

  final posError = _validatePositionals(state.positionals);
  if (posError != null) {
    return (config: null, error: posError, showHelp: false);
  }

  if (!isValidGithubLogin(state.user)) {
    return (
      config: null,
      error: 'invalid GitHub login for --user: "${state.user}".',
      showHelp: false,
    );
  }

  final windowUrl =
      state.windowUrl ?? _envWindowUrl(environment ?? Platform.environment);
  final [repo, pr, checkRunId] = state.positionals;
  return (
    config: RunConfig(
      repo: repo,
      pr: pr,
      checkRunId: checkRunId,
      expectedUser: state.user,
      windowUrlMatch: windowUrl,
      dryRun: state.dryRun,
    ),
    error: null,
    showHelp: false,
  );
}

/// Returns whether [login] is a valid GitHub username.
bool isValidGithubLogin(String login) =>
    _githubLoginPattern.hasMatch(login) && !login.contains('--');

final class _ArgParseState {
  bool showHelp = false;
  bool dryRun = false;
  String user = defaultExpectedUser;
  String? windowUrl;
  final List<String> positionals = [];
}

String? _parseFlagTokens(List<String> args, _ArgParseState state) {
  var stopFlags = false;
  for (var i = 0; i < args.length; i++) {
    final arg = args[i];
    if (stopFlags || !arg.startsWith('-') || arg == '-') {
      state.positionals.add(arg);
      continue;
    }
    if (arg == '--') {
      stopFlags = true;
      continue;
    }
    final consumed = _consumeOption(args, i, state);
    if (state.showHelp || consumed.error != null) return consumed.error;
    i = consumed.nextIndex;
  }
  return null;
}

({int nextIndex, String? error}) _consumeOption(
  List<String> args,
  int index,
  _ArgParseState state,
) {
  final arg = args[index];
  if (arg == '-h' || arg == '--help') {
    state.showHelp = true;
    return (nextIndex: index, error: null);
  }
  if (arg == '--dry-run') {
    state.dryRun = true;
    return (nextIndex: index, error: null);
  }
  final option = _readValueOption(args, index, '--user');
  if (option != null) {
    if (option.error != null) return (nextIndex: index, error: option.error);
    state.user = option.value!;
    return (nextIndex: option.nextIndex, error: null);
  }
  final windowOpt = _readValueOption(args, index, '--window-url');
  if (windowOpt != null) {
    if (windowOpt.error != null) {
      return (nextIndex: index, error: windowOpt.error);
    }
    state.windowUrl = windowOpt.value!;
    return (nextIndex: windowOpt.nextIndex, error: null);
  }
  return (nextIndex: index, error: 'unknown option "$arg".');
}

({String? value, int nextIndex, String? error})? _readValueOption(
  List<String> args,
  int index,
  String name,
) {
  final arg = args[index];
  String raw;
  var nextIndex = index;
  if (arg == name) {
    if (index + 1 >= args.length) {
      return (value: null, nextIndex: index, error: 'missing value for $name.');
    }
    raw = args[++nextIndex];
  } else if (arg.startsWith('$name=')) {
    raw = arg.substring(name.length + 1);
  } else {
    return null;
  }
  final trimmed = raw.trim();
  if (trimmed.isEmpty) {
    return (value: null, nextIndex: nextIndex, error: '$name cannot be empty.');
  }
  return (value: trimmed, nextIndex: nextIndex, error: null);
}

String? _validatePositionals(List<String> positionals) {
  if (positionals.length != 3) {
    return 'expected 3 positional arguments (<repo> <pr> <check_run_id>), '
        'got ${positionals.length}.';
  }
  final [repo, pr, checkRunId] = positionals;
  if (repo != 'flutter' && repo != 'packages') {
    return 'repo must be "flutter" or "packages", got "$repo".';
  }
  if (!_positiveIntPattern.hasMatch(pr)) {
    return 'pr must be a positive number, got "$pr".';
  }
  if (!_positiveIntPattern.hasMatch(checkRunId)) {
    return 'check_run_id must be a positive number, got "$checkRunId".';
  }
  return null;
}

String? _envWindowUrl(Map<String, String> env) {
  final value = env[windowUrlEnvVar]?.trim();
  return (value == null || value.isEmpty) ? null : value;
}

/// Runs the check-run inspection and click workflow for [config].
Future<void> runGoogleTesting(
  RunConfig config, {
  OsaRunner? osaRunner,
  Duration pollInterval = _defaultPollInterval,
  int pollCount = _defaultPollCount,
  int confirmPollCount = _defaultConfirmPollCount,
  StringSink? out,
}) async {
  final runner = osaRunner ?? _defaultOsaRunner;
  final sink = out ?? stdout;
  final tab = await _openTab(config, runner);
  sink.writeln(
    'Opened tab win=${tab.winId} tab=${tab.tabId} origIdx=${tab.origIdx}',
  );
  try {
    final inspectResult = await _pollAndInspect(
      tab,
      config,
      runner,
      pollInterval: pollInterval,
      pollCount: pollCount,
    );
    sink.writeln('Inspect/click result: $inspectResult');
    if (config.dryRun && inspectResult.startsWith('DRY_RUN_READY:')) return;
    if (!inspectResult.startsWith('CLICKED:')) {
      throw _exceptionForInspectResult(
        inspectResult,
        config,
        pollCount,
        pollInterval,
      );
    }
    final confirmResult = await _pollForConfirmation(
      tab,
      config,
      runner,
      pollInterval: pollInterval,
      pollCount: confirmPollCount,
    );
    sink.writeln('Confirmation result: $confirmResult');
    if (confirmResult == 'CONFIRMED') return;
    if (confirmResult == 'TAB_GONE') {
      throw const RunGoogleTestingException(
        exitUnconfirmed,
        'Clicked "$runTestsButtonLabel", but check-run tab closed before '
        'confirmation was observed. Check gh api before retrying.',
      );
    }
    throw RunGoogleTestingException(
      exitUnconfirmed,
      'Clicked "$runTestsButtonLabel", but confirmation banner was not '
      'observed after ${confirmPollCount * pollInterval.inSeconds}s '
      '(last state: $confirmResult). Check gh api before retrying.',
    );
  } finally {
    final closed = await _closeTab(tab, runner);
    sink.writeln('Cleanup tab: $closed');
  }
}

typedef _Tab = ({String winId, String tabId, String origIdx});

Future<_Tab> _openTab(RunConfig config, OsaRunner runner) async {
  final String ids;
  try {
    ids = config.windowUrlMatch != null
        ? await _osa(runner, openTabByUrlMatchScript, [
            config.checkRunUri.toString(),
            config.windowUrlMatch!,
          ])
        : await _osa(runner, openTabByGithubLoginScript, [
            config.checkRunUri.toString(),
            config.expectedUser,
            readGithubLoginJs,
          ]);
  } on RunGoogleTestingException catch (e) {
    if (e.message.contains('NO_WORK_WINDOW')) {
      throw RunGoogleTestingException(exitNoWindow, _noWindowMessage(config));
    }
    rethrow;
  }
  final parts = ids.split(',');
  if (parts.length != 3) {
    throw RunGoogleTestingException(
      exitChromeError,
      'Unexpected osascript output: "$ids".',
    );
  }
  return (winId: parts[0], tabId: parts[1], origIdx: parts[2]);
}

String _noWindowMessage(RunConfig config) {
  if (config.windowUrlMatch != null) {
    return 'No Google Chrome window with a tab URL containing '
        '"${config.windowUrlMatch}". Open the target Chrome profile and retry.';
  }
  return 'No Google Chrome window with an https://github.com/ tab signed in '
      'as "${config.expectedUser}". Open any github.com tab in that Chrome '
      'profile, or pass --window-url <substring> (or set $windowUrlEnvVar).';
}

Future<String> _pollAndInspect(
  _Tab tab,
  RunConfig config,
  OsaRunner runner, {
  required Duration pollInterval,
  required int pollCount,
}) async {
  final js = buildInspectJs(config);
  var result = 'LOADING';
  for (var i = 0; i < pollCount; i++) {
    await Future<void>.delayed(pollInterval);
    result = await _runJs(tab, config, js, runner, allowRunsRedirect: false);
    if (_isTerminalInspectResult(result)) return result;
  }
  return result;
}

bool _isTerminalInspectResult(String result) =>
    result.startsWith('CLICKED:') ||
    result.startsWith('DRY_RUN_READY:') ||
    result.startsWith('WRONG_USER:') ||
    result.startsWith('URL_MISMATCH:') ||
    result == 'DISABLED' ||
    result == 'TAB_GONE';

Future<String> _pollForConfirmation(
  _Tab tab,
  RunConfig config,
  OsaRunner runner, {
  required Duration pollInterval,
  required int pollCount,
}) async {
  final js = buildConfirmJs();
  var result = 'NAVIGATING';
  for (var i = 0; i < pollCount; i++) {
    await Future<void>.delayed(pollInterval);
    try {
      result = await _runJs(tab, config, js, runner, allowRunsRedirect: true);
    } on RunGoogleTestingException catch (e) {
      result = 'CHROME_ERROR: ${e.message}';
      continue;
    }
    if (result == 'CONFIRMED' || result == 'TAB_GONE') return result;
  }
  return result;
}

RunGoogleTestingException _exceptionForInspectResult(
  String result,
  RunConfig config,
  int pollCount,
  Duration pollInterval,
) {
  if (result.startsWith('WRONG_USER:')) {
    final actual = result.substring('WRONG_USER:'.length);
    final who = actual.isEmpty ? 'signed out' : 'signed in as "$actual"';
    return RunGoogleTestingException(
      exitWrongUser,
      'Expected Chrome GitHub session for "${config.expectedUser}", but tab '
      'is $who.',
    );
  }
  if (result == 'TAB_GONE') {
    return const RunGoogleTestingException(
      exitChromeError,
      'Check-run tab closed before the action completed.',
    );
  }
  if (result.startsWith('URL_MISMATCH:')) {
    return RunGoogleTestingException(
      exitChromeError,
      'Tab URL did not match expected check run ($result).',
    );
  }
  if (result == 'DISABLED') {
    return const RunGoogleTestingException(
      exitNotReady,
      '"$runTestsButtonLabel" button is disabled.',
    );
  }
  return RunGoogleTestingException(
    exitNotReady,
    'Check run did not show "$waitingHeadingText" with an enabled '
    '"$runTestsButtonLabel" button after '
    '${pollCount * pollInterval.inSeconds}s (last state: $result).',
  );
}

Future<String> _runJs(
  _Tab tab,
  RunConfig config,
  String js,
  OsaRunner runner, {
  required bool allowRunsRedirect,
}) => _osa(runner, runJsScript, [
  tab.winId,
  tab.tabId,
  config.checksPrefix,
  config.checkRunQuery,
  config.runsPrefix,
  allowRunsRedirect ? '1' : '0',
  js,
]);

Future<String> _closeTab(_Tab tab, OsaRunner runner) async {
  try {
    return await _osa(runner, closeTabScript, [
      tab.winId,
      tab.tabId,
      tab.origIdx,
    ]);
  } on RunGoogleTestingException catch (e) {
    return 'FAILED (${e.message})';
  }
}

Future<ProcessResult> _defaultOsaRunner(List<String> args) =>
    Process.run('osascript', args);

Future<String> _osa(OsaRunner runner, String script, List<String> args) async {
  final ProcessResult res;
  try {
    res = await runner(['-e', script, '--', ...args]);
  } on ProcessException catch (e) {
    throw RunGoogleTestingException(
      exitChromeError,
      'Could not run osascript: ${e.message}',
    );
  }
  if (res.exitCode == 0) return (res.stdout as String).trim();
  final err = (res.stderr as String).trim();
  throw RunGoogleTestingException(
    exitChromeError,
    'osascript failed (${res.exitCode}): $err${_hint(err)}',
  );
}

String _hint(String err) {
  if (err.contains('-1743') || err.contains('Not authorized')) {
    return '\nHint: allow your terminal to control Google Chrome in System '
        'Settings > Privacy & Security > Automation.';
  }
  if (err.contains('JavaScript')) {
    return '\nHint: in Chrome, turn on View > Developer > Allow JavaScript '
        'from Apple Events.';
  }
  return '';
}

/// JavaScript snippet that returns the signed-in GitHub login from the active
/// page's `<meta name="user-login">` tag, or an empty string when absent.
const String readGithubLoginJs = r'''
(function() {
  var m = document.querySelector('meta[name="user-login"]');
  return m ? (m.getAttribute('content') || '').trim() : '';
})()
''';

/// Builds the JavaScript snippet that validates the check-run DOM and either
/// clicks **Run tests now** or reports readiness in `--dry-run` mode.
String buildInspectJs(RunConfig config) {
  final actionSnippet = config.dryRun
      ? "return 'DRY_RUN_READY:' + (button.id || button.tagName);"
      : "window.__fgtClicked = true; button.click(); "
            "return 'CLICKED:' + (button.id || button.tagName);";
  return '''
(function() {
  if (document.readyState !== 'complete') return 'LOADING';
  var url = new URL(location.href);
  if (url.origin !== 'https://github.com' ||
      url.pathname !== ${jsonEncode(config.checksPath)} ||
      url.searchParams.get('check_run_id') !== ${jsonEncode(config.checkRunId)}) {
    return 'URL_MISMATCH:' + location.href;
  }
  var meta = document.querySelector('meta[name="user-login"]');
  var login = meta ? (meta.getAttribute('content') || '').trim() : '';
  if (login.toLowerCase() !== ${jsonEncode(config.expectedUser.toLowerCase())}) {
    return 'WRONG_USER:' + login;
  }
  var headings = document.querySelectorAll('h1, h2, h3, h4');
  var waiting = false;
  for (var i = 0; i < headings.length; i++) {
    if ((headings[i].textContent || '').trim() === ${jsonEncode(waitingHeadingText)}) {
      waiting = true;
      break;
    }
  }
  if (!waiting) return 'NOT_WAITING';
  var forms = document.querySelectorAll('form');
  var button = null;
  for (var j = 0; j < forms.length; j++) {
    var form = forms[j];
    var actionPath;
    try {
      actionPath = new URL(form.getAttribute('action') || '', location.origin).pathname;
    } catch (e) {
      continue;
    }
    if (actionPath !== ${jsonEncode(config.expectedActionPath)}) continue;
    if (!form.querySelector('input[name="identifier"][value="run_tests_now"]')) {
      continue;
    }
    var candidate = form.querySelector('button[type="submit"]');
    if (candidate && (candidate.textContent || '').trim() === ${jsonEncode(runTestsButtonLabel)}) {
      button = candidate;
      break;
    }
  }
  if (!button) return 'BUTTON_NOT_FOUND';
  if (button.disabled || button.getAttribute('aria-disabled') === 'true') {
    return 'DISABLED';
  }
  $actionSnippet
})()
''';
}

/// Builds the read-only JavaScript snippet that polls for GitHub's
/// confirmation flash banner after clicking **Run tests now**.
String buildConfirmJs() =>
    '''
(function() {
  var expected = ${jsonEncode(confirmationBannerText)};
  var alerts = document.querySelectorAll('#js-flash-container .js-flash-alert, #js-flash-container [role="alert"], .flash');
  for (var i = 0; i < alerts.length; i++) {
    var txt = (alerts[i].textContent || '').replace(/\\s+/g, ' ');
    if (txt.indexOf(expected) >= 0) return 'CONFIRMED';
  }
  var bodyText = document.body ? (document.body.innerText || '').replace(/\\s+/g, ' ') : '';
  if (bodyText.indexOf(expected) >= 0) return 'CONFIRMED';
  if (window.__fgtClicked) return 'NAVIGATING';
  if (document.readyState !== 'complete') return 'LOADING';
  return 'BANNER_NOT_FOUND';
})()
''';

/// AppleScript that locates a Chrome window signed in to GitHub as the
/// expected user and opens the target URL in a background tab there.
const String openTabByGithubLoginScript = '''
on run argv
  set targetUrl to item 1 of argv
  set expectedUser to item 2 of argv
  set loginJs to item 3 of argv
  tell application "Google Chrome"
    repeat with w in windows
      set wid to id of w
      repeat with t in tabs of window id wid
        if (URL of t) starts with "https://github.com/" then
          set login to ""
          try
            set login to execute t javascript loginJs
          on error errMsg number errNum
            if errNum is -1743 or errMsg contains "JavaScript" or errMsg contains "-1743" or errMsg contains "Not authorized" then
              error errMsg number errNum
            end if
          end try
          if login is expectedUser then
            set origIdx to active tab index of window id wid
            set newT to make new tab at end of tabs of window id wid with properties {URL:targetUrl}
            set active tab index of window id wid to origIdx
            return (wid as string) & "," & (id of newT as string) & "," & (origIdx as string)
          end if
        end if
      end repeat
    end repeat
    error "NO_WORK_WINDOW"
  end tell
end run''';

/// AppleScript that locates a Chrome window containing a tab matching an
/// explicit URL substring and opens the target URL in a background tab there.
const String openTabByUrlMatchScript = '''
on run argv
  set targetUrl to item 1 of argv
  set urlMatch to item 2 of argv
  tell application "Google Chrome"
    repeat with w in windows
      set wid to id of w
      repeat with t in tabs of window id wid
        if (URL of t) contains urlMatch then
          set origIdx to active tab index of window id wid
          set newT to make new tab at end of tabs of window id wid with properties {URL:targetUrl}
          set active tab index of window id wid to origIdx
          return (wid as string) & "," & (id of newT as string) & "," & (origIdx as string)
        end if
      end repeat
    end repeat
    error "NO_WORK_WINDOW"
  end tell
end run''';

/// AppleScript that verifies tab identity and URL guards before running JS.
const String runJsScript = '''
on run argv
  set winId to (item 1 of argv) as integer
  set tabId to item 2 of argv
  set checksPrefix to item 3 of argv
  set checkRunQuery to item 4 of argv
  set runsPrefix to item 5 of argv
  set allowRuns to (item 6 of argv) is "1"
  set jsCode to item 7 of argv
  tell application "Google Chrome"
    if not (exists window id winId) then return "TAB_GONE"
    set w to window id winId
    repeat with t in tabs of w
      if (id of t as string) is tabId then
        set u to URL of t
        if u is "" or u is "about:blank" then return "LOADING"
        if u starts with "https://github.com/login" or u starts with "https://github.com/session" then
          return "WRONG_USER:"
        end if
        set baseU to u
        if u contains "#" then
          set savedDelims to AppleScript's text item delimiters
          set AppleScript's text item delimiters to "#"
          set baseU to text item 1 of u
          set AppleScript's text item delimiters to savedDelims
        end if
        set hasCheckParam to (baseU ends with ("?" & checkRunQuery)) or (baseU ends with ("&" & checkRunQuery)) or (baseU contains ("?" & checkRunQuery & "&")) or (baseU contains ("&" & checkRunQuery & "&"))
        set onChecksPage to (baseU starts with (checksPrefix & "?")) and hasCheckParam
        set onRunsPage to allowRuns and (baseU is runsPrefix or baseU starts with (runsPrefix & "/") or baseU starts with (runsPrefix & "?") or baseU is checksPrefix)
        if (not onChecksPage) and (not onRunsPage) then
          error "URL guard failed: " & u
        end if
        return execute t javascript jsCode
      end if
    end repeat
    return "TAB_GONE"
  end tell
end run''';

/// AppleScript that closes only the temporary GitHub tab created by this run.
const String closeTabScript = '''
on run argv
  set winId to (item 1 of argv) as integer
  set tabId to item 2 of argv
  set origIdx to (item 3 of argv) as integer
  tell application "Google Chrome"
    if not (exists window id winId) then return "NOT_FOUND"
    set w to window id winId
    set activeIdx to active tab index of w
    set tabCount to count of tabs of w
    repeat with i from 1 to tabCount
      set t to tab i of w
      set u to URL of t
      if (id of t as string) is tabId and (u starts with "https://github.com/" or u is "" or u is "about:blank") then
        close t
        if activeIdx is i and (exists window id winId) then
          if origIdx <= (count of tabs of w) then
            set active tab index of w to origIdx
          end if
        end if
        return "CLOSED"
      end if
    end repeat
    return "NOT_FOUND"
  end tell
end run''';
