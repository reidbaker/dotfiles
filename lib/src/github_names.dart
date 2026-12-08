/// Pure GitHub name and identity helpers shared across tooling.
library;

final _loginPattern = RegExp(
  r'^[A-Za-z0-9](?:[A-Za-z0-9-]{0,37}[A-Za-z0-9])?$',
);
final _repoPattern = RegExp(r'^[A-Za-z0-9-]+/[A-Za-z0-9_.-]+$');
final _fullShaPattern = RegExp(r'^[0-9a-f]{40}$');
final _prNumberPattern = RegExp(r'^[1-9][0-9]{0,9}$');

/// Known automated GitHub logins (lowercase), including User-type bot accounts
/// that carry neither a `[bot]` suffix nor a GraphQL `Bot` `__typename`.
///
/// Operator-controlled agent accounts such as `reidbaker-agent` are
/// deliberately excluded.
const Set<String> _kKnownBotLogins = {
  'gemini-code-assist',
  'github-actions',
  'dependabot',
  'auto-submit',
  'flutter-dashboard',
  'copilot-pull-request-reviewer',
  'fluttergithubbot',
  'flutteractionsbot',
};

/// Whether [value] is a well-formed GitHub login.
bool isGitHubLogin(String value) => _loginPattern.hasMatch(value);

/// Whether [value] is a well-formed `owner/repo` name. `.` and `..` are not
/// repository names.
bool isRepoName(String value) =>
    _repoPattern.hasMatch(value) &&
    !value.endsWith('/.') &&
    !value.endsWith('/..');

/// Whether [value] is a full 40-character lowercase commit SHA.
bool isFullSha(String value) => _fullShaPattern.hasMatch(value);

/// Whether [value] is a positive GitHub pull request or issue number (1..10
/// digits, no leading zero).
bool isPrNumber(String value) => _prNumberPattern.hasMatch(value);

/// Whether [login] is a known automated account by `[bot]` suffix or
/// [_kKnownBotLogins].
bool isKnownBotLogin(String login) {
  final lower = login.toLowerCase();
  return lower.endsWith('[bot]') || _kKnownBotLogins.contains(lower);
}

/// Whether a GitHub account is a bot, from its login and its type (REST `type`
/// or GraphQL `__typename`). GraphQL bot logins have no `[bot]` suffix, and
/// User-type bots have `typeName == 'User'`, so both signals are checked.
bool isBotAccount(String login, String? typeName) =>
    typeName == 'Bot' || isKnownBotLogin(login);

/// The `login` of a GitHub user object. A deleted account has no user object;
/// GitHub shows it as `ghost`.
String loginOf(Object? user) =>
    (user is Map ? user['login'] as String? : null) ?? 'ghost';
