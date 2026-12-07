/// Ownership per piece of a repository: who changes and who reviews each
/// directory, and which ones nobody has touched.
library;

import 'repo_health_stats.dart';

/// One commit from `git log --name-only`.
typedef GitCommit = ({
  String author,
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

/// Parses `git log --format=%x1e%an%x1f%cI%x1f%s --name-only` output.
List<GitCommit> parseGitLog(String output) => [
  for (final record in output.split('\x1e').skip(1)) ?_parseCommit(record),
];

GitCommit? _parseCommit(String record) {
  final lines = record.split('\n');
  final header = lines.first.split('\x1f');
  if (header.length != 3) return null;
  final date = DateTime.tryParse(header[1]);
  if (date == null) return null;
  return (
    author: header[0],
    date: date,
    subject: header[2],
    files: [
      for (final l in lines.skip(1))
        if (l.trim().isNotEmpty) l.trim(),
    ],
  );
}

/// Whether repo-relative [file] belongs to [piece]. A piece is a directory,
/// or `<dir>/*` (or `*` at the top level) for the files directly in `<dir>`.
bool inPiece(String file, String piece) {
  if (piece == '*') return !file.contains('/');
  if (piece.endsWith('/*')) {
    final dir = piece.substring(0, piece.length - 2);
    return file.startsWith('$dir/') &&
        !file.substring(dir.length + 1).contains('/');
  }
  return file.startsWith('$piece/');
}

/// Parses a CODEOWNERS file into `(pattern, owners)` rules, in file order.
List<(String, List<String>)> parseCodeowners(String text) => [
  for (final raw in text.split('\n'))
    if (raw.split('#').first.trim().split(RegExp(r'\s+'))
        case [final pattern, ...final owners] when pattern.isNotEmpty)
      (pattern, owners),
];

/// The owners CODEOWNERS assigns to [piece], using the last matching rule as
/// GitHub does. Patterns are matched as path prefixes; `*` matches all.
List<String> ownersOf(String piece, List<(String, List<String>)> rules) {
  var owners = const <String>[];
  for (final (pattern, who) in rules) {
    final prefix = pattern
        .replaceFirst(RegExp(r'^/'), '')
        .replaceFirst(RegExp(r'/?\*\*?$'), '')
        .replaceFirst(RegExp(r'/$'), '');
    if (prefix.isEmpty || piece == prefix || piece.startsWith('$prefix/')) {
      owners = who;
    }
  }
  return owners;
}

/// Ownership of one piece (a directory) over the window.
final class PieceOwnership {
  /// Creates the record for [piece].
  const PieceOwnership({
    required this.piece,
    required this.commits,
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

  /// Commit count per human author name.
  final Map<String, int> authors;

  /// Count of those commits' PRs per human reviewer login.
  final Map<String, int> reviewers;

  /// Share of this piece's PR-linked commits the busiest reviewer reviewed.
  final double? topReviewerShare;

  /// Days since any commit touched it, ever; null if never.
  final int? lastTouchedDays;

  /// CODEOWNERS owners, or null when the repo has no CODEOWNERS file.
  final List<String>? codeowners;

  /// JSON form for the CLI.
  Map<String, Object?> toJson() => {
    'piece': piece,
    'commits': commits,
    'authors': authors,
    'reviewers': reviewers,
    'top_reviewer_share': topReviewerShare,
    'last_touched_days': lastTouchedDays,
    'codeowners': codeowners,
  };
}

/// Builds ownership for each of [pieces] from window [commits].
///
/// [reviewersByPr] maps PR numbers to their human reviewers;
/// [lastTouched] maps each piece to its most recent commit date ever.
/// Pieces with no commits in the window are kept: they are the ones most
/// likely to be unowned. Results are sorted by commits, busiest first.
List<PieceOwnership> ownershipOf(
  List<String> pieces, {
  required List<GitCommit> commits,
  required Map<int, Set<String>> reviewersByPr,
  required Map<String, DateTime?> lastTouched,
  required List<(String, List<String>)>? codeowners,
  required DateTime now,
}) {
  final result = [
    for (final piece in pieces)
      _pieceOwnership(
        piece,
        [
          for (final c in commits)
            if (c.files.any((f) => inPiece(f, piece))) c,
        ],
        reviewersByPr: reviewersByPr,
        lastTouched: lastTouched[piece],
        codeowners: codeowners,
        now: now,
      ),
  ]..sort((a, b) => b.commits.compareTo(a.commits));
  return result;
}

PieceOwnership _pieceOwnership(
  String piece,
  List<GitCommit> touching, {
  required Map<int, Set<String>> reviewersByPr,
  required DateTime? lastTouched,
  required List<(String, List<String>)>? codeowners,
  required DateTime now,
}) {
  final prs = {for (final c in touching) ?prNumberOf(c.subject)};
  final reviewers = countBy([for (final n in prs) ...?reviewersByPr[n]]);
  return PieceOwnership(
    piece: piece,
    commits: touching.length,
    authors: countBy([
      for (final c in touching)
        if (!isBotLogin(c.author)) c.author,
    ]),
    reviewers: reviewers,
    topReviewerShare: prs.isEmpty || reviewers.isEmpty
        ? null
        : reviewers.values.first / prs.length,
    lastTouchedDays: lastTouched == null ? null : daysBetween(lastTouched, now),
    codeowners: codeowners == null ? null : ownersOf(piece, codeowners),
  );
}
