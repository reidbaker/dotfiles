import 'package:dotfiles/src/github_names.dart';
import 'package:test/test.dart';

void main() {
  group('isPrNumber', () {
    test('accepts positive 1..10 digit numbers without leading zero', () {
      expect(isPrNumber('1'), isTrue);
      expect(isPrNumber('42'), isTrue);
      expect(isPrNumber('1234567890'), isTrue);
    });

    test('rejects zero, negative, leading-zero, non-numeric, or huge', () {
      for (final bad in ['', '0', '01', '-1', '7a', '12345678901', ' 7']) {
        expect(isPrNumber(bad), isFalse, reason: bad);
      }
    });
  });

  group('bot identity', () {
    test('recognizes suffix, GraphQL type, and known User-type bots', () {
      expect(isKnownBotLogin('dependabot[bot]'), isTrue);
      expect(isKnownBotLogin('FlutterGitHubBot'), isTrue);
      expect(isKnownBotLogin('flutteractionsbot'), isTrue);
      expect(isKnownBotLogin('reidbaker-agent'), isFalse);

      expect(isBotAccount('custom-app', 'Bot'), isTrue);
      expect(isBotAccount('fluttergithubbot', 'User'), isTrue);
      expect(isBotAccount('reidbaker-agent', 'User'), isFalse);
      expect(isBotAccount('matt561', 'User'), isFalse);
    });

    test('loginOf defaults missing or deleted accounts to ghost', () {
      expect(loginOf({'login': 'alice'}), 'alice');
      expect(loginOf({'login': null}), 'ghost');
      expect(loginOf(null), 'ghost');
      expect(loginOf('not-a-map'), 'ghost');
    });
  });
}
