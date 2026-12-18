import 'dart:io';

import 'package:path/path.dart' as p;

import '../process_runner.dart';
import 'database_snapshot.dart';
import 'sqlite_library.dart';

/// rsync's exit code when some source files vanished before they could be
/// copied, which is normal while agents are running.
const _rsyncFilesVanished = 24;

/// rsync's exit code for a partial transfer. The macOS rsync (openrsync)
/// reports a file that vanished mid-copy this way, so it gets one retry.
const _rsyncPartialTransfer = 23;

/// Per-conversation folders that are too big and too easy to recreate to
/// archive, such as cloned repos in `scratch/`.
const _brainExcludes = ['/*/scratch/', '/tempmediaStorage/', '.DS_Store'];

/// SQLite files that [snapshotDatabase] copies instead of rsync.
const _databaseExcludes = ['*.db', '*.db-wal', '*.db-shm'];

/// What happened while archiving one app folder, such as `~/.gemini/jetski`.
class AppArchiveResult {
  AppArchiveResult(this.app);

  final String app;
  int databasesCopied = 0;
  int databasesUnchanged = 0;
  final List<String> failures = [];
}

/// Copies agent logs from a `~/.gemini` folder into an archive folder.
///
/// For every app folder that has a `conversations` folder, it copies the
/// `brain` folder (transcripts and artifacts, without `scratch`), a
/// consistent snapshot of every conversation database, and the conversation
/// summary database. It never deletes anything from the archive, so
/// conversations stay there after the agent prunes them.
class LogArchiver {
  LogArchiver({required this.sqlite, required this.runProcess});

  final SqliteLibrary sqlite;
  final ProcessRunner runProcess;

  /// Archives each app folder in [geminiDir] into a folder of the same name
  /// in [machineArchive].
  Future<List<AppArchiveResult>> archive(
    Directory geminiDir,
    Directory machineArchive,
  ) async {
    final results = <AppArchiveResult>[];
    for (final appDir in _appDirectories(geminiDir)) {
      final result = AppArchiveResult(p.basename(appDir.path));
      final destination = Directory(p.join(machineArchive.path, result.app));
      await _archiveApp(appDir, destination, result);
      results.add(result);
    }
    return results;
  }

  static List<Directory> _appDirectories(Directory geminiDir) => [
    for (final entity
        in geminiDir.listSync()..sort((a, b) => a.path.compareTo(b.path)))
      if (entity is Directory &&
          Directory(p.join(entity.path, 'conversations')).existsSync())
        entity,
  ];

  Future<void> _archiveApp(
    Directory source,
    Directory destination,
    AppArchiveResult result,
  ) async {
    final brain = Directory(p.join(source.path, 'brain'));
    if (brain.existsSync()) {
      await _rsync(result, brain, destination, _brainExcludes);
    }
    final conversations = Directory(p.join(source.path, 'conversations'));
    await _rsync(result, conversations, destination, _databaseExcludes);
    final databases = [
      for (final entity in conversations.listSync())
        if (entity is File && entity.path.endsWith('.db')) entity,
      File(p.join(source.path, 'conversation_summaries.db')),
    ];
    for (final database in databases.where((file) => file.existsSync())) {
      final relative = p.relative(database.path, from: source.path);
      final copy = File(p.join(destination.path, relative));
      _copyDatabase(result, database, copy);
    }
  }

  void _copyDatabase(AppArchiveResult result, File source, File copy) {
    try {
      if (!needsSnapshot(source, copy)) {
        result.databasesUnchanged++;
        return;
      }
      snapshotDatabase(sqlite, source, copy);
      result.databasesCopied++;
    } on SqliteException catch (e) {
      result.failures.add('${source.path}: ${e.message}');
    } on FileSystemException catch (e) {
      result.failures.add('${source.path}: ${e.message}');
    }
  }

  /// Copies the folder [source] into the same-named folder in [destination].
  Future<void> _rsync(
    AppArchiveResult result,
    Directory source,
    Directory destination,
    List<String> excludes,
  ) async {
    final target = Directory(p.join(destination.path, p.basename(source.path)))
      ..createSync(recursive: true);
    final arguments = [
      '-a',
      for (final pattern in excludes) '--exclude=$pattern',
      '${source.path}/',
      '${target.path}/',
    ];
    var outcome = await runProcess('rsync', arguments);
    if (outcome.exitCode == _rsyncPartialTransfer) {
      outcome = await runProcess('rsync', arguments);
    }
    if (outcome.exitCode != 0 && outcome.exitCode != _rsyncFilesVanished) {
      final message = '${outcome.stderr}'.trim();
      result.failures.add(
        'rsync ${source.path} exited ${outcome.exitCode}: $message',
      );
    }
  }
}
