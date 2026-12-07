import 'package:path/path.dart' as p;

import 'package:dotfiles/src/iterm_sessions/live_tabs.dart';
import 'package:dotfiles/src/iterm_sessions/models.dart';

/// What `restore` will do with each saved tab.
class RestorePlan {
  const RestorePlan({
    required this.reuse,
    required this.open,
    required this.alreadyRunning,
  });

  /// Saved tabs to resume inside an existing idle shell tab.
  final List<(LiveTab, TabSpec)> reuse;

  /// Saved tabs with no matching idle tab; each gets a new iTerm2 tab.
  final List<TabSpec> open;

  /// Saved tabs whose conversation already runs somewhere, or that repeat an
  /// earlier entry's conversation.
  final List<TabSpec> alreadyRunning;
}

/// Matches saved [manifest] entries to the live [tabs].
///
/// After a reboot iTerm2 restores its tabs (folders, colors, scrollback) as
/// plain shells. Each saved entry, in manifest order, takes the first unused
/// idle shell tab whose working folder equals the entry's workspace. Both
/// lists are in tab order, so entries that share a folder fill those tabs in
/// order. Tabs running `jetski` or another program are never chosen.
RestorePlan planRestore({
  required List<TabSpec> manifest,
  required List<LiveTab> tabs,
  required Set<String> runningConversationIds,
}) {
  // Conversations already running, plus those this plan has handed out.
  final claimed = {
    ...runningConversationIds,
    for (final t in tabs) ?t.conversationId,
  };
  final free = tabs.where((t) => t.activity == TabActivity.idleShell).toList();
  final reuse = <(LiveTab, TabSpec)>[];
  final open = <TabSpec>[];
  final alreadyRunning = <TabSpec>[];

  for (final spec in manifest) {
    if (!claimed.add(spec.conversationId)) {
      alreadyRunning.add(spec);
      continue;
    }
    final match = free
        .where((t) => t.cwd != null && p.equals(t.cwd!, spec.workspace))
        .firstOrNull;
    if (match == null) {
      open.add(spec);
    } else {
      free.remove(match);
      reuse.add((match, spec));
    }
  }
  return RestorePlan(reuse: reuse, open: open, alreadyRunning: alreadyRunning);
}
