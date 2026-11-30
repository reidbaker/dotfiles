/// Checks for GitHub names, shared by the gh wrappers and trust_check.
library;

final _loginPattern = RegExp(
  r'^[A-Za-z0-9](?:[A-Za-z0-9-]{0,37}[A-Za-z0-9])?$',
);
final _repoPattern = RegExp(r'^[A-Za-z0-9-]+/[A-Za-z0-9_.-]+$');
final _fullShaPattern = RegExp(r'^[0-9a-f]{40}$');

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
