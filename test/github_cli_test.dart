import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/github_cli.dart';
import 'package:test/test.dart';

void main() {
  group('ghGraphql', () {
    test('maps String variables to -f and int/bool variables to -F', () async {
      late List<String> seenArgs;
      final payload = await ghGraphql(
        (exe, args) async {
          expect(exe, 'gh');
          seenArgs = args;
          return ProcessResult(
            0,
            0,
            jsonEncode({
              'data': {'ok': true},
            }),
            '',
          );
        },
        'query { viewer { login } }',
        variables: {'owner': 'flutter', 'limit': 10, 'draft': false},
      );
      expect(seenArgs, [
        'api',
        'graphql',
        '-f',
        'query=query { viewer { login } }',
        '-f',
        'owner=flutter',
        '-F',
        'limit=10',
        '-F',
        'draft=false',
      ]);
      expect(payload['data'], {'ok': true});
    });

    test('rejects unsupported variable types before invoking gh', () async {
      var ran = false;
      await expectLater(
        ghGraphql(
          (exe, args) async {
            ran = true;
            return ProcessResult(0, 0, '{}', '');
          },
          'query {}',
          variables: {
            'bad': ['a'],
          },
        ),
        throwsArgumentError,
      );
      expect(ran, isFalse);
    });

    test('throws FormatException when GraphQL returns errors', () async {
      await expectLater(
        ghGraphql(
          (exe, args) async => ProcessResult(
            0,
            0,
            jsonEncode({
              'errors': [
                {'message': 'Could not resolve'},
              ],
            }),
            '',
          ),
          'query {}',
        ),
        throwsA(
          isA<FormatException>().having(
            (e) => e.message,
            'message',
            contains('Could not resolve'),
          ),
        ),
      );
    });

    test('throws FormatException on non-object JSON payload', () async {
      await expectLater(
        ghGraphql(
          (exe, args) async => ProcessResult(0, 0, '[]', ''),
          'query {}',
        ),
        throwsFormatException,
      );
    });
  });

  group('nextPageCursor', () {
    test('returns endCursor only when hasNextPage is true and non-empty', () {
      expect(nextPageCursor({'hasNextPage': true, 'endCursor': 'c1'}), 'c1');
      expect(nextPageCursor({'hasNextPage': false, 'endCursor': 'c1'}), isNull);
      expect(nextPageCursor({'hasNextPage': true, 'endCursor': ''}), isNull);
      expect(nextPageCursor({'hasNextPage': true}), isNull);
      expect(nextPageCursor(null), isNull);
    });
  });

  group('flattenSlurpedPages', () {
    test('flattens slurped page arrays and accepts flat lists', () {
      expect(
        flattenSlurpedPages([
          [
            {'id': 1},
            {'id': 2},
          ],
          [
            {'id': 3},
          ],
        ]),
        [
          {'id': 1},
          {'id': 2},
          {'id': 3},
        ],
      );
      expect(
        flattenSlurpedPages([
          {'id': 1},
        ]),
        [
          {'id': 1},
        ],
      );
      expect(flattenSlurpedPages(<Object?>[]), isEmpty);
    });

    test('rejects non-list or non-map entries', () {
      expect(() => flattenSlurpedPages({'id': 1}), throwsFormatException);
      expect(() => flattenSlurpedPages(['not-a-map']), throwsFormatException);
      expect(
        () => flattenSlurpedPages([
          ['not-a-map'],
        ]),
        throwsFormatException,
      );
    });
  });
}
