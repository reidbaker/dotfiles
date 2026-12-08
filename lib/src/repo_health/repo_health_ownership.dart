/// Ownership per piece of a repository: who changes and who reviews each
/// directory, and which ones nobody has touched.
library;

import 'repo_health_stats.dart';

/// One commit from `git log --name-only`.
typedef GitCommit = ({
  String author,
  String email,
  DateTime date,
  String subject,
  List<String> files,
});

/// Matches the PR number in a squash-merge subject (`Fix x (#123)`) or a
/// merge commit subject (`Merge pull request #123 from ...`).
final RegExp _prNumber = RegExp(r'\(#(\d+)\)\s*$|^Merge pull request #(\d+)');

/// The PR number a commit subject refers to, or null.
int? prNumberOf(String subject) {
  final m = _prNumber.firstMatch(subject);
  return m == null ? null : int.parse(m[1] ?? m[2]!);
}

/// Minimum PRs behind a piece before its busiest-reviewer share is
/// reported; below this one or two PRs swing the share to 0.5 or 1.0.
const int _kMinPrsForShare = 5;

/// The `git log` format [parseGitLog] reads.
const String kGitLogFormat = '%x1e%an%x1f%ae%x1f%cI%x1f%s';

/// Parses `git log --format=<kGitLogFormat> --name-only` output.
List<GitCommit> parseGitLog(String output) => [
  for (final record in output.split('\x1e').skip(1)) ?_parseCommit(record),
];

GitCommit? _parseCommit(String record) {
  final lines = record.split('\n');
  final header = lines.first.split('\x1f');
  if (header.length != 4) return null;
  final date = DateTime.tryParse(header[2]);
  if (date == null) return null;
  return (
    author: header[0],
    email: header[1],
    date: date,
    subject: header[3],
    files: [
      for (final l in lines.skip(1))
        if (l.trim().isNotEmpty) l.trim(),
    ],
  );
}

/// Whether repo-relative [file] belongs to [piece]. A piece is a directory,
/// a submodule, or `<dir>/*` (or `*` at the top level) for the files directly
/// in `<dir>`. Paths in [submodules] are excluded from loose-file pieces so
/// submodule bumps belong only to their own submodule piece.
bool inPiece(String file, String piece, {Set<String> submodules = const {}}) {
  if (piece == '*') return !file.contains('/') && !submodules.contains(file);
  if (piece.endsWith('/*')) {
    final dir = piece.substring(0, piece.length - 2);
    return file.startsWith('$dir/') &&
        !file.substring(dir.length + 1).contains('/') &&
        !submodules.contains(file);
  }
  return file == piece || file.startsWith('$piece/');
}

/// Parses a CODEOWNERS file into `(pattern, owners)` rules, in file order.
List<(String, List<String>)> parseCodeowners(String text) => [
  for (final raw in text.split('\n'))
    if (raw.split('#').first.trim().split(RegExp(r'\s+'))
        case [final pattern, ...final owners] when pattern.isNotEmpty)
      (pattern, owners),
];

/// The owners CODEOWNERS assigns to [piece], using the last matching rule as
/// GitHub does.
///
/// This approximates GitHub's glob rules at directory granularity:
/// `*` matches everything; `dir/`, `dir/**` and a bare `dir` match the
/// directory recursively (anchored when the pattern starts with `/` or has an
/// inner `/`, otherwise at any depth); `dir/*` matches only the `dir/*`
/// piece. Rules with other wildcards (`*.md`, `**/foo`) are skipped, so
/// owners can be missing but are not invented.
List<String> ownersOf(String piece, List<(String, List<String>)> rules) {
  var owners = const <String>[];
  for (final (pattern, who) in rules) {
    if (_ruleMatches(pattern, piece)) owners = who;
  }
  return owners;
}

const Set<String> _matchAllPatterns = {'*', '**', '/**', '/**/*'};

bool _ruleMatches(String pattern, String piece) {
  if (_matchAllPatterns.contains(pattern)) return true;
  final recursiveGlob = pattern.endsWith('/**/*') || pattern.endsWith('/**');
  final shallow = !recursiveGlob && pattern.endsWith('/*');
  final body = pattern.replaceFirst(RegExp(r'(/\*\*/\*|/\*\*?|/)$'), '');
  if (body.contains('*')) return false;
  final anchored = body.startsWith('/') || body.contains('/');
  final dir = body.replaceFirst(RegExp(r'^/'), '');
  if (shallow) return piece == (dir.isEmpty ? '*' : '$dir/*');
  bool under(String d) => piece == d || piece.startsWith('$d/');
  if (anchored) return under(dir);
  return under(dir) || piece.contains('/$dir/') || piece.endsWith('/$dir');
}

/// Ownership of one piece (a directory) over the window.
final class PieceOwnership {
  /// Creates the record for [piece].
  const PieceOwnership({
    required this.piece,
    required this.commits,
    required this.botCommits,
    required this.authors,
    required this.reviewers,
    required this.topReviewerShare,
    required this.lastTouchedDays,
    required this.codeowners,
  });

  /// Repository-relative directory, or `<dir>/*` for the files directly in
  /// `<dir>`.
  final String piece;

  /// Commits in the window that touched it.
  final int commits;

  /// Of [commits], how many bots made (autorollers, dependency bumps).
  final int botCommits;

  /// Commit count per human author name.
  final Map<String, int> authors;

  /// Count of those commits' PRs per human reviewer login.
  final Map<String, int> reviewers;

  /// Share of this piece's known human-authored PRs the busiest reviewer
  /// reviewed, or null below [_kMinPrsForShare] PRs.
  final double? topReviewerShare;

  /// Days since any commit touched it, ever; null if never.
  final int? lastTouchedDays;

  /// CODEOWNERS owners, or null when the repo has no CODEOWNERS file.
  final List<String>? codeowners;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'piece': piece,
    'commits': commits,
    'bot_commits': botCommits,
    'authors': authors,
    'reviewers': reviewers,
    'top_reviewer_share': topReviewerShare,
    'last_touched_days': lastTouchedDays,
    'codeowners': codeowners,
  };
}

/// Builds ownership for each of [pieces] from window [commits].
///
/// [reviewersByPr] maps the PRs fetched for the window to their human
/// reviewers, and [botPrs] lists those a bot opened. Commits whose PR was
/// not fetched (opened before the window) don't count toward reviewer
/// shares.
/// [lastTouched] maps each piece to its most recent commit date ever.
/// Pieces with no commits in the window are kept: they are the ones most
/// likely to be unowned. Results are sorted by commits, busiest first.
List<PieceOwnership> ownershipOf(
  List<String> pieces, {
  required List<GitCommit> commits,
  required Map<int, Set<String>> reviewersByPr,
  required Set<int> botPrs,
  required Map<String, DateTime?> lastTouched,
  required List<(String, List<String>)>? codeowners,
  required DateTime now,
  Set<String> submodules = const {},
}) {
  bool isBot(GitCommit c) =>
      botPrs.contains(prNumberOf(c.subject)) || isBotCommitter(c);
  final result = [
    for (final piece in pieces)
      _pieceOwnership(
        piece,
        [
          for (final c in commits)
            if (c.files.any((f) => inPiece(f, piece, submodules: submodules)))
              c,
        ],
        reviewersByPr: reviewersByPr,
        isBot: isBot,
        lastTouched: lastTouched[piece],
        codeowners: codeowners,
        now: now,
      ),
  ]..sort((a, b) => b.commits.compareTo(a.commits));
  return result;
}

/// Whether a commit's git identity looks automated: a bot login as the
/// name or email local-part, or a noreply `[bot]` address.
bool isBotCommitter(GitCommit c) {
  final email = c.email.toLowerCase();
  final localPart = email.split('@').first;
  return isBotLogin(c.author) ||
      email.contains('[bot]@') ||
      isBotLogin(localPart);
}

PieceOwnership _pieceOwnership(
  String piece,
  List<GitCommit> touching, {
  required Map<int, Set<String>> reviewersByPr,
  required bool Function(GitCommit) isBot,
  required DateTime? lastTouched,
  required List<(String, List<String>)>? codeowners,
  required DateTime now,
}) {
  final human = [
    for (final c in touching)
      if (!isBot(c)) c,
  ];
  final prs = {
    for (final c in human)
      if (prNumberOf(c.subject) case final n? when reviewersByPr.containsKey(n))
        n,
  };
  final reviewers = countBy([for (final n in prs) ...reviewersByPr[n]!]);
  return PieceOwnership(
    piece: piece,
    commits: touching.length,
    botCommits: touching.length - human.length,
    authors: countBy(human.map((c) => c.author)),
    reviewers: reviewers,
    topReviewerShare: prs.length < _kMinPrsForShare || reviewers.isEmpty
        ? null
        : reviewers.values.first / prs.length,
    lastTouchedDays: lastTouched == null ? null : daysBetween(lastTouched, now),
    codeowners: codeowners == null ? null : ownersOf(piece, codeowners),
  );
}
