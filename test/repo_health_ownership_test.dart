import 'package:dotfiles/src/repo_health/repo_health_ownership.dart';
import 'package:test/test.dart';

final _now = DateTime.utc(2026, 12, 1);

GitCommit _commit(
  String author,
  String subject,
  List<String> files, {
  String email = 'dev@example.com',
}) => (
  author: author,
  email: email,
  date: DateTime.utc(2026, 11, 20),
  subject: subject,
  files: files,
);

void main() {
  test('prNumberOf reads squash and merge-commit subjects', () {
    expect(prNumberOf('Fix links (#106)'), 106);
    expect(prNumberOf('Merge pull request #14 from a/b'), 14);
    expect(prNumberOf('Bump version'), isNull);
  });

  test('parseGitLog splits records, headers and file lists', () {
    const out =
        '\x1eReid\x1fr@x.com\x1f2026-11-20T10:00:00-05:00\x1fFix x (#1)\n\n'
        'lib/a.dart\nlib/b/c.dart\n'
        '\x1eBot[bot]\x1fb@x.com\x1f2026-11-21T00:00:00Z\x1fBump\n\n'
        'README.md\n';

    final commits = parseGitLog(out);

    expect(commits, hasLength(2));
    expect(commits.first.author, 'Reid');
    expect(commits.first.email, 'r@x.com');
    expect(commits.first.files, ['lib/a.dart', 'lib/b/c.dart']);
    expect(commits.last.date, DateTime.utc(2026, 11, 21));
  });

  test('inPiece matches directories, submodules and loose-file pieces', () {
    expect(inPiece('lib/src/rules/a.dart', 'lib/src/rules'), isTrue);
    expect(inPiece('lib/src/rulesx/a.dart', 'lib/src/rules'), isFalse);
    expect(inPiece('lib/src/a.dart', 'lib/src/*'), isTrue);
    expect(inPiece('lib/src/rules/a.dart', 'lib/src/*'), isFalse);
    expect(inPiece('README.md', '*'), isTrue);
    expect(inPiece('lib/a.dart', '*'), isFalse);
    expect(inPiece('sub', 'sub'), isTrue);
    expect(inPiece('deps/sub', 'deps/sub'), isTrue);
    expect(inPiece('sub', '*', submodules: {'sub'}), isFalse);
    expect(inPiece('deps/sub', 'deps/*', submodules: {'deps/sub'}), isFalse);
  });

  test('ownersOf uses the last matching CODEOWNERS rule', () {
    final rules = parseCodeowners('''
# comment
*            @everyone
/lib/        @lib-team  @alice
lib/rules/** @rules
''');

    expect(ownersOf('docs', rules), ['@everyone']);
    expect(ownersOf('lib/src', rules), ['@lib-team', '@alice']);
    expect(ownersOf('lib/rules', rules), ['@rules']);
  });

  test('ownersOf approximates GitHub glob semantics per directory', () {
    List<String> owner(String pattern, String piece) => ownersOf(piece, [
      (pattern, ['@o']),
    ]);

    expect(owner('docs/*', 'docs/*'), ['@o']);
    expect(owner('docs/*', 'docs/sub'), isEmpty, reason: 'not recursive');
    expect(owner('/*', '*'), ['@o']);
    expect(owner('**', 'docs/sub'), ['@o']);
    expect(owner('/**', 'docs/sub'), ['@o']);
    expect(owner('/**/*', 'docs/sub'), ['@o']);
    expect(owner('/engine/src/linux/**/*', 'engine/src/linux'), ['@o']);
    expect(owner('/engine/src/linux/**/*', 'engine/src/linux/x'), ['@o']);
    expect(owner('build/', 'tools/build'), ['@o'], reason: 'unanchored');
    expect(owner('/build/', 'tools/build'), isEmpty, reason: 'anchored');
    expect(owner('*.md', 'docs'), isEmpty, reason: 'file globs skipped');
    expect(owner('**/android', 'x/android'), isEmpty);
  });

  test('isBotCommitter spots autorollers and noreply bots', () {
    expect(
      isBotCommitter(
        _commit(
          'engine-flutter-autoroll',
          's',
          [],
          email: 'engine-flutter-autoroll@skia.org',
        ),
      ),
      isTrue,
    );
    expect(
      isBotCommitter(
        _commit(
          'x',
          's',
          [],
          email: '49699333+dependabot[bot]@users.noreply.github.com',
        ),
      ),
      isTrue,
    );
    expect(
      isBotCommitter(
        _commit(
          'flutter-pub-roller-bot',
          's',
          [],
          email: 'flutter-pub-roller-bot@google.com',
        ),
      ),
      isTrue,
    );
    expect(
      isBotCommitter(_commit('Reid', 's', [], email: 'r@google.com')),
      isFalse,
    );
    expect(
      isBotCommitter(_commit('Talbot', 's', [], email: 'talbot@google.com')),
      isFalse,
    );
  });

  test('ownershipOf attributes commits, reviewers and idle pieces', () {
    final result = ownershipOf(
      ['lib/rules', 'lib/models', 'lib/*'],
      commits: [
        for (var n = 1; n <= 5; n++)
          _commit('Agent', 'Add rule (#$n)', ['lib/rules/a$n.dart']),
        _commit('Pat', 'Fix rule (#6)', ['lib/rules/b.dart', 'lib/x.dart']),
        _commit('Roller', 'Roll deps (#7)', ['lib/rules/c.dart']),
        _commit('Old', 'Fix (#90)', ['lib/rules/d.dart']),
      ],
      reviewersByPr: {
        for (var n = 1; n <= 5; n++) n: {'reid'},
        6: {'sam'},
        7: <String>{},
      },
      botPrs: {7},
      lastTouched: {
        'lib/rules': DateTime.utc(2026, 11, 20),
        'lib/models': DateTime.utc(2026, 6, 1),
        'lib/*': DateTime.utc(2026, 11, 20),
      },
      codeowners: null,
      now: _now,
    );

    expect(result.map((o) => o.piece), ['lib/rules', 'lib/*', 'lib/models']);
    final rules = result.first;
    expect(rules.commits, 8);
    expect(rules.botCommits, 1);
    expect(rules.authors, {'Agent': 5, 'Pat': 1, 'Old': 1});
    expect(rules.reviewers, {'reid': 5, 'sam': 1});
    expect(
      rules.topReviewerShare,
      closeTo(5 / 6, 1e-9),
      reason: 'PR #90 predates the window and is left out',
    );
    final files = result[1];
    expect(files.piece, 'lib/*');
    expect(files.topReviewerShare, isNull, reason: 'below kMinPrsForShare');
    expect(rules.codeowners, isNull);
    final models = result.last;
    expect(models.commits, 0);
    expect(models.lastTouchedDays, 183);
    expect(models.topReviewerShare, isNull);
  });
}
