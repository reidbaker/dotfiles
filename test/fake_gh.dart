import 'dart:io';

import 'package:test/test.dart';

/// A token value that must never appear in any output or file.
const sentinelToken = 'gho_SENTINEL_TOKEN_must_not_leak';

/// Writes a fake `gh` into [dir] and returns an environment with [dir] first
/// on PATH.
///
/// `gh auth token` prints [sentinelToken], or fails while echoing it to
/// stdout and stderr when `<dir>/no-token` exists. Every call appends
/// `token=yes|no <args>` to `<dir>/calls.log`, where `yes` means the call's
/// `GH_TOKEN` was the sentinel. [cases] maps a quoted `"$1 $2"` pattern to
/// the shell commands that answer it; any other call fails.
Map<String, String> fakeGh(Directory dir, Map<String, String> cases) {
  final d = dir.path;
  final gh = File('$d/gh')
    ..writeAsStringSync(
      '#!/bin/sh\n'
      'tok=no; [ "\$GH_TOKEN" = "$sentinelToken" ] && tok=yes\n'
      'echo "token=\$tok \$*" >> "$d/calls.log"\n'
      'case "\$1 \$2" in\n'
      '  "auth token")\n'
      '    if [ -f "$d/no-token" ]; then\n'
      '      echo $sentinelToken; echo $sentinelToken >&2; exit 1\n'
      '    fi\n'
      '    echo $sentinelToken ;;\n'
      '${cases.entries.map((e) => '  ${e.key}) ${e.value} ;;\n').join()}'
      '  *) echo "unexpected: \$*" >&2; exit 1 ;;\n'
      'esac\n',
    );
  Process.runSync('chmod', ['+x', gh.path]);
  return {'PATH': '$d:${Platform.environment['PATH']}'};
}

/// The lines of `<dir>/calls.log`, or none.
List<String> fakeGhCalls(Directory dir) {
  final log = File('${dir.path}/calls.log');
  return log.existsSync() ? log.readAsLinesSync() : const [];
}

/// Expects [sentinelToken] in neither output of [res] nor any file in [dir]
/// other than the fake `gh` itself.
void expectNoToken(Directory dir, ProcessResult res) {
  expect(res.stdout, isNot(contains(sentinelToken)));
  expect(res.stderr, isNot(contains(sentinelToken)));
  for (final f in dir.listSync().whereType<File>()) {
    if (f.path.endsWith('/gh')) continue;
    expect(
      f.readAsStringSync(),
      isNot(contains(sentinelToken)),
      reason: f.path,
    );
  }
}
