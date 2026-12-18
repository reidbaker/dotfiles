import 'dart:io';

import 'package:dotfiles/src/agent_log_backup/remote_sync.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:test/test.dart';

void main() {
  late List<List<String>> calls;

  /// Records every command and fails the one at index [failAt].
  ProcessRunner recorder({int? failAt}) => (executable, arguments) async {
    calls.add([executable, ...arguments]);
    final failed = calls.length - 1 == failAt;
    return ProcessResult(0, failed ? 255 : 0, '', failed ? 'no route' : '');
  };

  RemoteSync sync(ProcessRunner runProcess) => RemoteSync(
    runProcess: runProcess,
    host: 'workstation',
    remoteArchive: 'agent-log-archive',
  );

  setUp(() => calls = []);

  test('pushes this machine and pulls the others', () async {
    final failures = await sync(recorder())
        .exchange(Directory('/home/me/agent-log-archive'), 'mac');

    expect(failures, isEmpty);
    expect(calls, [
      [
        'ssh',
        '-o',
        'BatchMode=yes',
        '-o',
        'ConnectTimeout=20',
        'workstation',
        "mkdir -p 'agent-log-archive' && chmod 700 'agent-log-archive'",
      ],
      [
        'rsync',
        '-a',
        '--timeout=600',
        '-e',
        'ssh -o BatchMode=yes -o ConnectTimeout=20',
        '--exclude=*.tmp-*',
        '/home/me/agent-log-archive/mac/',
        'workstation:agent-log-archive/mac/',
      ],
      [
        'rsync',
        '-a',
        '--timeout=600',
        '-e',
        'ssh -o BatchMode=yes -o ConnectTimeout=20',
        '--exclude=*.tmp-*',
        '--exclude=/mac/',
        'workstation:agent-log-archive/',
        '/home/me/agent-log-archive/',
      ],
    ]);
  });

  test('never copies snapshot temp files in either direction', () async {
    await sync(recorder()).exchange(Directory('/a'), 'mac');

    final rsyncCalls = calls.where((call) => call.first == 'rsync');
    expect(rsyncCalls, hasLength(2));
    expect(rsyncCalls, everyElement(contains('--exclude=*.tmp-*')));
  });

  test('never asks rsync to delete', () async {
    await sync(recorder()).exchange(Directory('/a'), 'mac');

    expect(calls.expand((call) => call), isNot(contains(startsWith('--del'))));
  });

  test('stops and reports when the remote is unreachable', () async {
    final failures = await sync(recorder(failAt: 0))
        .exchange(Directory('/a'), 'mac');

    expect(calls, hasLength(1));
    expect(failures.single, contains('no route'));
  });

  test('still pulls when the push fails', () async {
    final failures = await sync(recorder(failAt: 1))
        .exchange(Directory('/a'), 'mac');

    expect(calls, hasLength(3));
    expect(failures.single, contains('no route'));
  });
}
