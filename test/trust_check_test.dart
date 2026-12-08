import 'dart:convert';
import 'dart:io';

import 'package:dotfiles/src/gh_as/gh_as_policy.dart';
import 'package:dotfiles/src/trust_check/trust_checker.dart';
import 'package:dotfiles/src/trust_check/trust_config.dart';
import 'package:test/test.dart';

import 'fake_gh.dart';

/// Path the tests pass as `bin/gh_read_as`.
const readAs = '/fake/bin/gh_read_as';

/// Fake `gh` and `gh_read_as` that answer from a small in-memory model of
/// GitHub.
class FakeGitHub {
  FakeGitHub({
    required this.prAuthor,
    this.commits = const [],
    this.orgMembers = const {},
    this.privateOrgMembers = const {},
    this.teamMembers = const {},
    this.loggedIn = const {},
    this.readAsError,
    this.failPr = false,
  });

  final String prAuthor;
  final List<Map<String, dynamic>> commits;
  final Map<String, Set<String>> orgMembers;

  /// Org members visible only to a lookup run as an account in [loggedIn].
  final Map<String, Set<String>> privateOrgMembers;
  final Map<String, Set<String>> teamMembers;

  /// Accounts whose token `gh_read_as` can read.
  final Set<String> loggedIn;

  /// When set, every `gh_read_as` call fails with this exit code and stderr.
  final (int, String)? readAsError;
  final bool failPr;

  /// The `gh` arguments of each call.
  final calls = <List<String>>[];

  /// The account each call in [calls] ran as through `gh_read_as`, or null
  /// for the active account.
  final runAs = <String?>[];

  /// The [runAs] value of each call whose arguments contain [fragment].
  List<String?> runAsFor(String fragment) => [
    for (var i = 0; i < calls.length; i++)
      if (calls[i].join(' ').contains(fragment)) runAs[i],
  ];

  Future<ProcessResult> run(String exe, List<String> args) async {
    final viaReadAs = exe == readAs;
    final as = viaReadAs ? args.first : null;
    final ghArgs = viaReadAs ? args.sublist(1) : args;
    final error = as == null ? null : readAsError;
    if (error != null) return ProcessResult(0, error.$1, '', error.$2);
    if (as != null && !loggedIn.contains(as)) {
      return ProcessResult(0, kTokenUnavailableExitCode, '', 'no token');
    }
    calls.add(ghArgs);
    runAs.add(as);
    ProcessResult ok(String out) => ProcessResult(0, 0, out, '');
    final fail = ProcessResult(0, 1, '', 'gh: Not Found (HTTP 404)');

    if (ghArgs.first == 'pr') return failPr ? fail : ok('$prAuthor\n');
    final path = ghArgs.firstWhere((a) => a.contains('/'));
    if (path.endsWith('/commits')) return ok(jsonEncode([commits]));

    return _lookup(path, as) ?? (throw StateError('unexpected gh: $args'));
  }

  /// Answers an org or team lookup run as [as], or null for another path.
  ProcessResult? _lookup(String path, String? as) {
    ProcessResult answer(bool member, String out) => member
        ? ProcessResult(0, 0, out, '')
        : ProcessResult(0, 1, '', 'gh: Not Found (HTTP 404)');
    final org = RegExp(r'^orgs/([^/]+)/members/(.+)$').firstMatch(path);
    if (org != null) {
      final private = as != null ? privateOrgMembers[org[1]] : null;
      final member =
          (private ?? {}).contains(org[2]) ||
          (orgMembers[org[1]] ?? {}).contains(org[2]);
      return answer(member, '');
    }
    final team = RegExp(r'^orgs/([^/]+)/teams/([^/]+)/memberships/(.+)$')
        .firstMatch(path);
    if (team != null) {
      final members = teamMembers['${team[1]}/${team[2]}'] ?? {};
      return answer(members.contains(team[3]), '{"state":"active"}');
    }
    return null;
  }
}

Map<String, dynamic> commit(String? author, {String? committer = 'web-flow'}) =>
    {
      'author': author == null ? null : {'login': author},
      'committer': committer == null ? null : {'login': committer},
      'commit': {
        'author': {'email': '${author ?? 'ghost'}@example.com'},
        'committer': {'email': 'noreply@github.com'},
      },
    };

Future<TrustReport> check(
  FakeGitHub gh, [
  TrustConfig? config,
  List<String>? warnings,
]) =>
    TrustChecker(
      runner: gh.run,
      readAsExecutable: readAs,
      warn: warnings?.add,
    ).check(
      repo: 'flutter/flutter',
      number: 1,
      config: config ?? const TrustConfig(),
    );

/// Checks membership as `reidbaker`, with only the flutter org trusted.
const membershipConfig = TrustConfig(
  trustedOrgs: ['flutter'],
  membershipAccount: 'reidbaker',
);

Future<ProcessResult> _prAndCommitsRunner(
  String commitsStdout,
  String exe,
  List<String> args,
) async => args.first == 'pr'
    ? ProcessResult(0, 0, 'member\n', '')
    : ProcessResult(0, 0, commitsStdout, '');

void main() {
  group('TrustConfig', () {
    test('an empty file gives the defaults', () {
      final c = TrustConfig.fromYamlString('');
      expect(c.trustedOrgs, ['flutter', 'dart-lang']);
      expect(c.trustedTeams, ['flutter/flutter-hackers']);
      expect(c.ignoredLogins, ['web-flow']);
    });

    test('an explicit empty list is honored, not defaulted', () {
      final c = TrustConfig.fromYamlString('trusted_orgs: []');
      expect(c.trustedOrgs, isEmpty);
      expect(c.trustedTeams, ['flutter/flutter-hackers']);
    });

    test('reads every key', () {
      final c = TrustConfig.fromYamlString('''
trusted_orgs: [google]
trusted_teams: [google/reviewers]
trusted_users: [Alice]
ignored_logins: [bot]
''');
      expect(c.trustedOrgs, ['google']);
      expect(c.trustedTeams, ['google/reviewers']);
      expect(c.isTrustedUser('alice'), isTrue);
      expect(c.isIgnored('BOT'), isTrue);
    });

    test('rejects a team without an org', () {
      expect(
        () => TrustConfig.fromYamlString('trusted_teams: [flutter-hackers]'),
        throwsFormatException,
      );
    });

    test('rejects a scalar where a list is expected', () {
      expect(
        () => TrustConfig.fromYamlString('trusted_orgs: flutter'),
        throwsFormatException,
      );
    });

    test('membership_account is unset when the key is absent', () {
      expect(TrustConfig.fromYamlString('').membershipAccount, isNull);
      expect(
        TrustConfig.fromYamlString('trusted_orgs: [flutter]').membershipAccount,
        isNull,
      );
    });

    test('reads membership_account', () {
      final c = TrustConfig.fromYamlString('membership_account: reidbaker');
      expect(c.membershipAccount, 'reidbaker');
    });

    test('rejects a membership_account that is not a GitHub login', () {
      for (final value in ['--hostname', 'two words', '[reidbaker]', '42']) {
        expect(
          () => TrustConfig.fromYamlString('membership_account: $value'),
          throwsFormatException,
          reason: value,
        );
      }
    });
  });

  group('TrustChecker membership_account', () {
    test('org and team lookups run as the account', () async {
      final gh = FakeGitHub(
        prAuthor: 'hacker',
        commits: [commit('hacker')],
        teamMembers: {
          'flutter/flutter-hackers': {'hacker'},
        },
        loggedIn: {'reidbaker'},
      );
      final report = await check(
        gh,
        const TrustConfig(membershipAccount: 'reidbaker'),
      );
      expect(report.allTrusted, isTrue);
      expect(gh.runAsFor('/members/'), ['reidbaker', 'reidbaker']);
      expect(gh.runAsFor('/memberships/'), ['reidbaker']);
    });

    test('PR and commit reads run as the active account', () async {
      final gh = FakeGitHub(
        prAuthor: 'member',
        commits: [commit('member')],
        privateOrgMembers: {
          'flutter': {'member'},
        },
        loggedIn: {'reidbaker'},
      );
      await check(gh, membershipConfig);
      expect(gh.runAsFor('pr view'), [isNull]);
      expect(gh.runAsFor('/commits'), [isNull]);
    });

    test('a private org member is trusted through the account', () async {
      final report = await check(
        FakeGitHub(
          prAuthor: 'bkonyi',
          commits: [commit('bkonyi')],
          privateOrgMembers: {
            'flutter': {'bkonyi'},
          },
          loggedIn: {'reidbaker'},
        ),
        membershipConfig,
      );
      expect(report.allTrusted, isTrue);
      expect(report.verdicts.single.via, 'org:flutter');
    });

    test('without the key, every call runs as the active account', () async {
      final gh = FakeGitHub(
        prAuthor: 'bkonyi',
        commits: [commit('bkonyi')],
        privateOrgMembers: {
          'flutter': {'bkonyi'},
        },
        loggedIn: {'reidbaker'},
      );
      final warnings = <String>[];
      final report = await check(
        gh,
        const TrustConfig(trustedOrgs: ['flutter']),
        warnings,
      );
      expect(report.untrusted, ['bkonyi']);
      expect(gh.runAs, everyElement(isNull));
      expect(warnings.single, contains('set membership_account'));
    });

    test('without the key, no note when everyone is trusted', () async {
      final warnings = <String>[];
      await check(
        FakeGitHub(
          prAuthor: 'm',
          commits: [commit('m')],
          orgMembers: {
            'flutter': {'m'},
          },
        ),
        null,
        warnings,
      );
      expect(warnings, isEmpty);
    });

    test('with the key, no note about setting it', () async {
      final warnings = <String>[];
      await check(
        FakeGitHub(
          prAuthor: 'stranger',
          commits: [commit('stranger')],
          loggedIn: {'reidbaker'},
        ),
        membershipConfig,
        warnings,
      );
      expect(warnings, isEmpty);
    });

    for (final (name, code, error) in [
      ('a missing dart', 127, 'gh_as: dart: not found\nmore'),
      ('bad credentials', 1, 'gh: Bad credentials (HTTP 401)'),
      ('an SSO block', 1, 'gh: Resource protected by SAML (HTTP 403)'),
      ('a network error', 1, 'error connecting to api.github.com'),
    ]) {
      test(
        '$name in the wrapper warns with its error and falls back',
        () async {
          final gh = FakeGitHub(
            prAuthor: 'm',
            commits: [commit('m')],
            orgMembers: {
              'flutter': {'m'},
            },
            loggedIn: {'reidbaker'},
            readAsError: (code, error),
          );
          final warnings = <String>[];
          final report = await check(gh, membershipConfig, warnings);
          expect(report.allTrusted, isTrue);
          expect(gh.runAs, everyElement(isNull));
          expect(
            warnings.single,
            contains('(gh_read_as exited $code: ${error.split('\n').first})'),
          );
        },
      );
    }

    test('a 404 from the wrapper is a "not a member" answer', () async {
      final gh = FakeGitHub(
        prAuthor: 'stranger',
        commits: [commit('stranger')],
        loggedIn: {'reidbaker'},
      );
      final warnings = <String>[];
      final report = await check(gh, membershipConfig, warnings);
      expect(report.verdicts.single.via, 'not a member');
      expect(gh.runAsFor('/members/'), ['reidbaker']);
      expect(warnings, isEmpty);
    });
  });

  group('trust_check CLI with membership_account', () {
    late Directory dir;
    late Map<String, String> env;

    setUp(() async {
      dir = await Directory.systemTemp.createTemp('fake_gh_trust');
      File('${dir.path}/commits.json').writeAsStringSync(
        jsonEncode([
          [commit('bkonyi')],
        ]),
      );
      File('${dir.path}/config.yaml').writeAsStringSync(
        'trusted_orgs: [flutter]\n'
        'trusted_teams: []\n'
        'membership_account: reidbaker\n',
      );
      env = fakeGh(dir, {
        '"pr view"': 'echo bkonyi',
        '"api --paginate"': 'cat "${dir.path}/commits.json"',
        // Org membership is visible only with the sentinel token.
        '"api --silent"': '[ "\$GH_TOKEN" = "$sentinelToken" ]',
      });
    });
    tearDown(() => dir.delete(recursive: true));

    Future<ProcessResult> run(List<String> extra) =>
        Process.run(Platform.resolvedExecutable, [
          'run',
          'bin/trust_check.dart',
          '--repo',
          'flutter/flutter',
          '--pr',
          '1',
          '--config',
          '${dir.path}/config.yaml',
          ...extra,
        ], environment: env);

    test('trusts a private member and never prints the token', () async {
      final text = await run([]);
      expect(text.exitCode, 0, reason: '${text.stdout}\n${text.stderr}');
      expect(text.stdout, 'TRUSTED   bkonyi (org:flutter)\n');
      expectNoToken(dir, text);
      expect(fakeGhCalls(dir), [
        startsWith('token=no pr view 1'),
        startsWith('token=no api --paginate'),
        'token=no auth token --hostname github.com --user reidbaker',
        'token=yes api --silent orgs/flutter/members/bkonyi',
      ]);

      final json = await run(['--json']);
      expect(json.exitCode, 0, reason: '${json.stdout}\n${json.stderr}');
      expect(jsonDecode(json.stdout as String)['all_trusted'], isTrue);
      expectNoToken(dir, json);
    });

    test('warns and fails closed when the token cannot be read', () async {
      File('${dir.path}/no-token').createSync();
      final res = await run(['--json']);
      expect(res.exitCode, 1, reason: '${res.stdout}\n${res.stderr}');
      expect(res.stderr, contains('membership_account "reidbaker"'));
      expect(jsonDecode(res.stdout as String)['untrusted'], ['bkonyi']);
      expectNoToken(dir, res);
    });
  }, testOn: 'posix');

  group('TrustChecker', () {
    test('an org member with their own commits is trusted', () async {
      final report = await check(
        FakeGitHub(
          prAuthor: 'LouiseHsu',
          commits: [commit('LouiseHsu')],
          orgMembers: {
            'flutter': {'LouiseHsu'},
          },
        ),
      );
      expect(report.allTrusted, isTrue);
      expect(report.verdicts.single.via, 'org:flutter');
    });

    test('web-flow is skipped', () async {
      final gh = FakeGitHub(
        prAuthor: 'a',
        commits: [commit('a')],
        orgMembers: {
          'flutter': {'a'},
        },
      );
      final report = await check(gh);
      expect(report.verdicts.map((v) => v.login), ['a']);
      expect(gh.calls.any((c) => c.join(' ').contains('web-flow')), isFalse);
    });

    test('a team member is trusted through the team', () async {
      final report = await check(
        FakeGitHub(
          prAuthor: 'hacker',
          commits: [commit('hacker')],
          teamMembers: {
            'flutter/flutter-hackers': {'hacker'},
          },
        ),
      );
      expect(report.allTrusted, isTrue);
      expect(report.verdicts.single.via, 'team:flutter/flutter-hackers');
    });

    test('an outsider author is untrusted', () async {
      final report = await check(
        FakeGitHub(prAuthor: 'stranger', commits: [commit('stranger')]),
      );
      expect(report.allTrusted, isFalse);
      expect(report.untrusted, ['stranger']);
    });

    test('a trusted author with an untrusted committer is untrusted', () async {
      // The last editor matters: someone else can push to the PR branch.
      final report = await check(
        FakeGitHub(
          prAuthor: 'member',
          commits: [
            commit('member'),
            commit('member', committer: 'stranger'),
          ],
          orgMembers: {
            'flutter': {'member'},
          },
        ),
      );
      expect(report.untrusted, ['stranger']);
    });

    test('a commit with no linked account is untrusted', () async {
      final report = await check(
        FakeGitHub(
          prAuthor: 'member',
          commits: [commit(null)],
          orgMembers: {
            'flutter': {'member'},
          },
        ),
      );
      expect(report.allTrusted, isFalse);
      expect(report.untrusted.single, startsWith('<unlinked:'));
    });

    test('trusted_users needs no API call', () async {
      final gh = FakeGitHub(prAuthor: 'friend', commits: [commit('friend')]);
      final report = await check(
        gh,
        const TrustConfig(trustedUsers: ['friend']),
      );
      expect(report.allTrusted, isTrue);
      expect(gh.calls.where((c) => c.join(' ').contains('members')), isEmpty);
    });

    test('configured orgs replace the defaults', () async {
      final report = await check(
        FakeGitHub(
          prAuthor: 'm',
          commits: [commit('m')],
          orgMembers: {
            'flutter': {'m'},
          },
        ),
        const TrustConfig(trustedOrgs: ['google'], trustedTeams: []),
      );
      expect(report.allTrusted, isFalse);
    });

    test('a login is checked once despite case differences', () async {
      final gh = FakeGitHub(
        prAuthor: 'Alice',
        commits: [commit('alice', committer: 'ALICE')],
        orgMembers: {
          'flutter': {'Alice'},
        },
      );
      final report = await check(gh);
      expect(report.verdicts, hasLength(1));
    });

    test('an unreadable PR throws instead of reporting trusted', () async {
      expect(
        check(FakeGitHub(prAuthor: 'x', failPr: true)),
        throwsA(isA<TrustCheckException>()),
      );
    });

    test('malformed commits JSON maps to TrustCheckException', () async {
      await expectLater(
        TrustChecker(
          runner: (exe, args) =>
              _prAndCommitsRunner('{not valid json', exe, args),
        ).check(
          repo: 'flutter/flutter',
          number: 1,
          config: const TrustConfig(),
        ),
        throwsA(isA<TrustCheckException>()),
      );
    });

    test('non-array commits JSON maps to TrustCheckException', () async {
      await expectLater(
        TrustChecker(
          runner: (exe, args) =>
              _prAndCommitsRunner('{"message":"unexpected"}', exe, args),
        ).check(
          repo: 'flutter/flutter',
          number: 1,
          config: const TrustConfig(),
        ),
        throwsA(isA<TrustCheckException>()),
      );
    });

    test('nothing checked is not "all trusted"', () {
      const report = TrustReport(repo: 'r/r', number: 1, verdicts: []);
      expect(report.allTrusted, isFalse);
    });
  });
}
