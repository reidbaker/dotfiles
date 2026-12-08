import 'dart:convert';

import 'package:dotfiles/src/iterm_sessions/models.dart';
import 'package:file/file.dart';

/// Reads Jetski's CLI `history.jsonl` and summarizes it per conversation.
///
/// Each line records one prompt with its `conversationId`, `workspace` and
/// `timestamp`. Lines are appended in time order, so the first line seen for
/// a conversation is its first prompt.
Map<String, DiscoveredSession> summarizeHistory({
  required FileSystem fs,
  required String historyPath,
}) {
  final file = fs.file(historyPath);
  if (!file.existsSync()) return const {};

  final grouped = <String, DiscoveredSession>{};
  for (final line in file.readAsLinesSync()) {
    final parsed = _parseHistoryLine(line);
    if (parsed == null) continue;
    final prev = grouped[parsed.conversationId];
    grouped[parsed.conversationId] = prev == null
        ? parsed
        : DiscoveredSession(
            conversationId: parsed.conversationId,
            workspace: parsed.workspace.isNotEmpty
                ? parsed.workspace
                : prev.workspace,
            firstTimestampMs: prev.firstTimestampMs,
            lastTimestampMs: parsed.lastTimestampMs,
            firstPrompt: prev.firstPrompt,
            lastPrompt: parsed.lastPrompt,
          );
  }
  return grouped;
}

/// Filters [sessions] to those active within [maxAge] of [now], newest first.
List<DiscoveredSession> recentSessions(
  Iterable<DiscoveredSession> sessions, {
  required DateTime now,
  required Duration maxAge,
}) {
  final cutoffMs = now.subtract(maxAge).millisecondsSinceEpoch;
  return sessions.where((s) => s.lastTimestampMs >= cutoffMs).toList()
    ..sort((a, b) => b.lastTimestampMs.compareTo(a.lastTimestampMs));
}

/// Returns conversations active within [maxAge] of [now], newest first.
List<DiscoveredSession> discoverRecentSessions({
  required FileSystem fs,
  required String historyPath,
  required DateTime now,
  required Duration maxAge,
}) => recentSessions(
  summarizeHistory(fs: fs, historyPath: historyPath).values,
  now: now,
  maxAge: maxAge,
);

DiscoveredSession? _parseHistoryLine(String line) {
  if (line.trim().isEmpty) return null;
  final Object? decoded;
  try {
    decoded = jsonDecode(line);
  } on FormatException {
    return null;
  }
  if (decoded is! Map<String, dynamic>) return null;
  final cid = decoded['conversationId'];
  final ts = decoded['timestamp'];
  if (cid is! String || cid.isEmpty || ts is! int) return null;
  final ws = switch (decoded['workspace']) {
    final String s => s,
    _ => '',
  };
  final display = switch (decoded['display']) {
    final String s => s,
    _ => '',
  };
  return DiscoveredSession(
    conversationId: cid,
    workspace: ws,
    lastTimestampMs: ts,
    firstPrompt: display,
    lastPrompt: display,
  );
}
