import 'package:dotfiles/src/repo_health/repo_health_ownership.dart';
import 'package:test/test.dart';

final _now = DateTime.utc(2026, 12, 1);

GitCommit _commit(String author, String subject, List<String> files) => (
  author: author,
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
        '\x1eReid\x1f2026-11-20T10:00:00-05:00\x1fFix x (#1)\n\n'
        'lib/a.dart\nlib/b/c.dart\n'
        '\x1eBot[bot]\x1f2026-11-21T00:00:00Z\x1fBump\n\nREADME.md\n';

    final commits = parseGitLog(out);

    expect(commits, hasLength(2));
    expect(commits.first.author, 'Reid');
    expect(commits.first.files, ['lib/a.dart', 'lib/b/c.dart']);
    expect(commits.last.date, DateTime.utc(2026, 11, 21));
  });

  test('inPiece matches directories and loose-file pieces', () {
    expect(inPiece('lib/src/rules/a.dart', 'lib/src/rules'), isTrue);
    expect(inPiece('lib/src/rulesx/a.dart', 'lib/src/rules'), isFalse);
    expect(inPiece('lib/src/a.dart', 'lib/src/*'), isTrue);
    expect(inPiece('lib/src/rules/a.dart', 'lib/src/*'), isFalse);
    expect(inPiece('README.md', '*'), isTrue);
    expect(inPiece('lib/a.dart', '*'), isFalse);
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

  test('ownershipOf attributes commits, reviewers and idle pieces', () {
    final result = ownershipOf(
      ['lib/rules', 'lib/models', 'lib/*'],
      commits: [
        _commit('Agent', 'Add rule (#1)', ['lib/rules/a.dart']),
        _commit('Pat', 'Fix rule (#2)', ['lib/rules/b.dart', 'lib/x.dart']),
        _commit('dependabot[bot]', 'Bump', ['lib/rules/c.dart']),
      ],
      reviewersByPr: {
        1: {'reid'},
        2: {'reid', 'sam'},
      },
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
    expect(rules.commits, 3);
    expect(rules.authors, {'Agent': 1, 'Pat': 1});
    expect(rules.reviewers, {'reid': 2, 'sam': 1});
    expect(rules.topReviewerShare, 1.0);
    expect(rules.codeowners, isNull);
    final models = result.last;
    expect(models.commits, 0);
    expect(models.lastTouchedDays, 183);
    expect(models.topReviewerShare, isNull);
  });
}
