/// Stateless GitHub CLI (`gh`) helpers shared across tooling.
library;

import 'dart:convert';

import 'process_runner.dart';

/// Runs `gh` with [args] through [runner] and decodes its JSON output.
/// Throws [FormatException] when `gh` exits non-zero or returns invalid JSON.
Future<Object?> ghJson(ProcessRunner runner, List<String> args) async {
  final res = await runner('gh', args);
  if (res.exitCode != 0) {
    throw FormatException(
      '`gh ${args.take(3).join(' ')}` exited ${res.exitCode}: '
      '${res.stderr.toString().trim()}',
    );
  }
  return jsonDecode(res.stdout.toString());
}

/// Runs a `gh api graphql` query with typed [variables] (`-f` for [String],
/// `-F` for [int] and [bool]), verifies the decoded payload is a JSON object,
/// and throws [FormatException] when `errors` is non-empty.
Future<Map<String, dynamic>> ghGraphql(
  ProcessRunner runner,
  String query, {
  Map<String, Object> variables = const {},
}) async {
  final decoded = await ghJson(runner, [
    'api',
    'graphql',
    '-f',
    'query=$query',
    ..._graphqlVariableArgs(variables),
  ]);
  if (decoded is! Map<String, dynamic>) {
    throw const FormatException('Expected a JSON object from GraphQL.');
  }
  if (decoded['errors'] case final List errors when errors.isNotEmpty) {
    final messages = errors
        .map((e) => (e is Map ? e['message'] : e).toString())
        .join('; ');
    throw FormatException('GitHub GraphQL errors: $messages');
  }
  return decoded;
}

List<String> _graphqlVariableArgs(Map<String, Object> variables) => [
  for (final MapEntry(:key, :value) in variables.entries) ...[
    switch (value) {
      String() => '-f',
      int() || bool() => '-F',
      _ => throw ArgumentError.value(
        value,
        'variables[$key]',
        'Expected String, int, or bool',
      ),
    },
    '$key=$value',
  ],
];

/// Returns the `endCursor` for the next GraphQL page, or `null` when
/// `hasNextPage` is not true or `endCursor` is missing/empty.
String? nextPageCursor(Object? pageInfo) {
  if (pageInfo is! Map || pageInfo['hasNextPage'] != true) return null;
  final cursor = pageInfo['endCursor']?.toString();
  return (cursor == null || cursor.isEmpty) ? null : cursor;
}

/// Flattens the decoded JSON output of `gh api --paginate --slurp`, which
/// wraps each REST page in an outer array, into a single list of row objects.
///
/// Also accepts an already-flat list of row objects (e.g. a single unslurped
/// page). Throws [FormatException] when [decoded] is not a list or contains
/// non-map entries.
List<Map<String, dynamic>> flattenSlurpedPages(Object? decoded) {
  if (decoded is! List) {
    throw const FormatException('Expected a JSON array of pages.');
  }
  return [
    for (final entry in decoded)
      if (entry is List)
        for (final row in entry) _requireMap(row)
      else
        _requireMap(entry),
  ];
}

Map<String, dynamic> _requireMap(Object? value) {
  if (value is Map<String, dynamic>) return value;
  throw const FormatException('Expected JSON objects in paginated response.');
}
