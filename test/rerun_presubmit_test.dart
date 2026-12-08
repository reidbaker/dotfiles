import 'package:test/test.dart';

import '../.agents/skills/flutter-presubmit-rerun/bin/rerun_presubmit.dart';

void main() {
  const validSha = '0123456789abcdef0123456789abcdef01234567';

  group('rerun_presubmit validateArgs', () {
    test('accepts valid flutter and packages arguments', () {
      expect(validateArgs(['flutter', '12345', validSha]), isNull);
      expect(validateArgs(['packages', '1', validSha]), isNull);
    });

    test('rejects wrong argument count', () {
      expect(validateArgs([]), contains('expected 3 arguments'));
      expect(
        validateArgs(['flutter', '123']),
        contains('expected 3 arguments'),
      );
      expect(
        validateArgs(['flutter', '123', validSha, 'extra']),
        contains('expected 3 arguments'),
      );
    });

    test('rejects unsupported repository names', () {
      expect(
        validateArgs(['engine', '123', validSha]),
        contains('repo must be'),
      );
      expect(
        validateArgs(['flutter/flutter', '123', validSha]),
        contains('repo must be'),
      );
    });

    test('rejects non-positive or malformed PR numbers', () {
      for (final badPr in ['0', '-1', '01', 'abc', '']) {
        expect(
          validateArgs(['flutter', badPr, validSha]),
          contains('pr must be'),
          reason: 'pr="$badPr"',
        );
      }
    });

    test('rejects non-40-char or non-lowercase-hex SHAs', () {
      for (final badSha in [
        validSha.substring(0, 39),
        '${validSha}a',
        validSha.toUpperCase(),
        'g${validSha.substring(1)}',
      ]) {
        expect(
          validateArgs(['flutter', '42', badSha]),
          contains('sha must be'),
          reason: 'sha="$badSha"',
        );
      }
    });
  });
}
