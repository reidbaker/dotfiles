import 'dart:io'
    show
        FileSystemException,
        Platform,
        Process,
        ProcessException,
        ProcessResult;

import 'package:file/file.dart';
import 'package:file/local.dart';
import 'package:path/path.dart' as p;

import 'machine_selector.dart';
import 'sync_action.dart';
import 'sync_result.dart';

/// Clones a git repository at [gitUrl] into [targetDir].
typedef GitCloner = ProcessResult Function(String gitUrl, String targetDir);

ProcessResult _defaultGitCloner(String gitUrl, String targetDir) =>
    Process.runSync('git', ['clone', '--', gitUrl, targetDir]);

/// Orchestrates synchronization of custom authored skills, third-party skills,
/// external skill roots, rules, and agent personas into `~/.agents/` and
/// `~/.gemini/config/`.
class AgentSyncer {
  AgentSyncer({
    FileSystem? fs,
    required this.dotfilesDir,
    required this.homeDir,
    this.dryRun = false,
    this.logger,
    MachineSelector? machineSelector,
    this.externalSkillRoots = const [],
    GitCloner? gitCloner,
  }) : fs = fs ?? const LocalFileSystem(),
       machineSelector =
           machineSelector ??
           MachineSelector.detect(
             isMacOS: Platform.isMacOS,
             isLinux: Platform.isLinux,
           ),
       gitCloner = gitCloner ?? _defaultGitCloner;

  final FileSystem fs;
  final String dotfilesDir;
  final String homeDir;
  final bool dryRun;
  final void Function(String message)? logger;
  final MachineSelector machineSelector;
  final List<String> externalSkillRoots;
  final GitCloner gitCloner;

  p.Context get pathContext => fs.path;

  String get agentsTargetDir => pathContext.join(homeDir, '.agents');
  String get skillsTargetDir => pathContext.join(agentsTargetDir, 'skills');
  String get agentsConfTargetDir => pathContext.join(agentsTargetDir, 'agents');
  String get geminiSkillsDir =>
      pathContext.join(dotfilesDir, '.gemini', 'skills');
  String get rulesTargetDir =>
      pathContext.join(homeDir, '.gemini', 'config', 'rules');
  String get geminiConfigSkillsLink =>
      pathContext.join(homeDir, '.gemini', 'config', 'skills');

  String get customSkillsSrcDir =>
      pathContext.join(dotfilesDir, '.agents', 'skills');
  String get rulesSrcDir => pathContext.join(dotfilesDir, '.agents', 'rules');
  String get thirdPartySrcDir => pathContext.join(dotfilesDir, 'third_party');
  String get agentsSrcDir => pathContext.join(dotfilesDir, '.agents', 'agents');

  void _log(String message) {
    if (logger != null) {
      logger!(message);
    }
  }

  /// Runs the full synchronization process.
  SyncResult syncAll() {
    _log('==================================================');
    _log(' Syncing agent skills, rules, and personas');
    _log(' Dotfiles Source: $dotfilesDir');
    _log(' Target Dir:      $agentsTargetDir');
    _log(' Machine Tags:    ${machineSelector.activeTags.join(', ')}');
    if (dryRun) {
      _log(' Mode:            DRY RUN (no changes applied)');
    }
    _log('==================================================');

    _prepareTargetDirectories();

    final seenSkillNames = <String>{};
    final attemptedCloneDirs = <String>{};

    _log('\nLinking custom authored skills (.agents/skills/):');
    final customActions = syncCustomSkills(seenSkillNames, attemptedCloneDirs);

    _log('\nLinking external skill roots:');
    final externalActions = syncExternalSkillRoots(
      seenSkillNames,
      attemptedCloneDirs,
    );

    _log('\nLinking third-party skills (third_party/*/skills/):');
    final thirdPartyActions = syncThirdPartySkills(
      seenSkillNames,
      attemptedCloneDirs,
    );

    _log('\nLinking rules (.agents/rules/ -> ~/.gemini/config/rules/):');
    final ruleActions = syncRules();

    _log('\nLinking agent personas into ~/.agents/agents/:');
    final agentActions = syncAgents();

    _log('\nDone! Agent skills, rules, and personas are synchronized.');

    return SyncResult(
      customSkillActions: customActions,
      thirdPartySkillActions: thirdPartyActions,
      externalSkillActions: externalActions,
      ruleActions: ruleActions,
      agentActions: agentActions,
    );
  }

  void _prepareTargetDirectories() {
    if (dryRun) {
      return;
    }
    fs.directory(skillsTargetDir).createSync(recursive: true);
    fs.directory(agentsConfTargetDir).createSync(recursive: true);
    fs.directory(geminiSkillsDir).createSync(recursive: true);
    fs.directory(rulesTargetDir).createSync(recursive: true);
    _ensureGeminiConfigSkillsLink();
  }

  void _ensureGeminiConfigSkillsLink() {
    final type = fs.typeSync(geminiConfigSkillsLink, followLinks: false);
    if (type == FileSystemEntityType.notFound) {
      fs.link(geminiConfigSkillsLink).createSync(skillsTargetDir);
    }
  }

  /// Syncs custom authored skills located in `.agents/skills/`.
  List<SyncAction> syncCustomSkills([
    Set<String>? seenNames,
    Set<String>? attemptedCloneDirs,
  ]) {
    final customDir = fs.directory(customSkillsSrcDir);
    if (!customDir.existsSync()) {
      return const [];
    }
    return _syncConfiguredSkillDir(
      skillsDir: customDir,
      configFile: fs.file(
        pathContext.join(customSkillsSrcDir, 'skills_config.json'),
      ),
      seenNames: seenNames,
      attemptedCloneDirs: attemptedCloneDirs ?? <String>{},
    );
  }

  /// Syncs additional external skill roots (such as `ai-team` or CitC roots).
  List<SyncAction> syncExternalSkillRoots([
    Set<String>? seenNames,
    Set<String>? attemptedCloneDirs,
  ]) {
    final cloneDirs = attemptedCloneDirs ?? <String>{};
    final actions = <SyncAction>[];
    for (final root in externalSkillRoots) {
      final resolvedRoot = _expandHome(root);
      final dir = fs.directory(resolvedRoot);
      if (!dir.existsSync()) {
        _log('  [SKIP] External root not found: $resolvedRoot');
        continue;
      }
      actions.addAll(
        _syncConfiguredSkillDir(
          skillsDir: dir,
          configFile: fs.file(
            pathContext.join(resolvedRoot, 'skills_config.json'),
          ),
          seenNames: seenNames,
          attemptedCloneDirs: cloneDirs,
        ),
      );
    }
    return actions;
  }

  /// Syncs third-party skills located in `third_party/<repo>/skills/`.
  List<SyncAction> syncThirdPartySkills([
    Set<String>? seenNames,
    Set<String>? attemptedCloneDirs,
  ]) {
    final tpDir = fs.directory(thirdPartySrcDir);
    if (!tpDir.existsSync()) {
      return const [];
    }

    final cloneDirs = attemptedCloneDirs ?? <String>{};
    final actions = <SyncAction>[];
    for (final repoDir in _listSubdirectories(tpDir)) {
      final skillsDir = fs.directory(pathContext.join(repoDir.path, 'skills'));
      if (!skillsDir.existsSync()) {
        continue;
      }
      actions.addAll(
        _syncConfiguredSkillDir(
          skillsDir: skillsDir,
          configFile: fs.file(
            pathContext.join(repoDir.path, 'skills_config.json'),
          ),
          seenNames: seenNames,
          attemptedCloneDirs: cloneDirs,
        ),
      );
    }
    return actions;
  }

  List<SyncAction> _syncConfiguredSkillDir({
    required Directory skillsDir,
    required File configFile,
    required Set<String>? seenNames,
    required Set<String> attemptedCloneDirs,
  }) {
    final config = SyncConfig.tryLoad(
      configFile: configFile,
      listKey: 'skills',
      selector: machineSelector,
    );
    final actions = <SyncAction>[];
    for (final dir in _listSubdirectories(skillsDir)) {
      final name = pathContext.basename(dir.path);
      if (config?.isEnabled(name) ?? true) {
        actions.addAll(_syncSingleSkill(dir.path, seenNames));
      } else {
        _unlinkUnlistedSkill(dir.path);
      }
    }
    if (config != null) {
      actions.addAll(
        _syncExternalEntries(config, seenNames, attemptedCloneDirs),
      );
    }
    return actions;
  }

  List<SyncAction> _syncExternalEntries(
    SyncConfig config,
    Set<String>? seenNames,
    Set<String> attemptedCloneDirs,
  ) {
    final actions = <SyncAction>[];
    for (final entry in config.externalSources.entries) {
      final targetSrc = _expandHome(entry.value.path);
      if (seenNames != null && seenNames.contains(entry.key)) {
        actions.addAll(
          _syncSingleSkill(targetSrc, seenNames, overrideName: entry.key),
        );
        continue;
      }
      _ensureExternalRepoCloned(entry.key, entry.value, attemptedCloneDirs);
      if (!fs.directory(targetSrc).existsSync()) {
        _log('  [SKIP] ${entry.key} -> missing source $targetSrc');
        continue;
      }
      actions.addAll(
        _syncSingleSkill(targetSrc, seenNames, overrideName: entry.key),
      );
    }
    for (final entry in config.disabledExternalSources.entries) {
      final targetSrc = _expandHome(entry.value.path);
      _unlinkUnlistedSkill(targetSrc, overrideName: entry.key);
    }
    return actions;
  }

  void _ensureExternalRepoCloned(
    String skillName,
    ExternalSkillSource source,
    Set<String> attemptedCloneDirs,
  ) {
    final gitUrl = source.gitUrl?.trim();
    final cloneDir = source.cloneDir?.trim();
    final hasGitUrl = gitUrl != null && gitUrl.isNotEmpty;
    final hasCloneDir = cloneDir != null && cloneDir.isNotEmpty;
    if (!hasGitUrl && !hasCloneDir) {
      return;
    }
    if (!hasGitUrl || !hasCloneDir) {
      _log(
        '  [WARN] $skillName -> both git_url and clone_dir are required to '
        'auto-clone; skipping clone',
      );
      return;
    }

    final expandedCloneDir = pathContext.normalize(_expandHome(cloneDir));
    if (fs.directory(expandedCloneDir).existsSync()) {
      return;
    }
    if (!attemptedCloneDirs.add(expandedCloneDir)) {
      return;
    }
    if (fs.typeSync(expandedCloneDir, followLinks: false) !=
        FileSystemEntityType.notFound) {
      _log(
        '  [WARN] $skillName -> cannot clone into $expandedCloneDir '
        '(non-directory exists)',
      );
      return;
    }
    if (dryRun) {
      _log('  [DRY-RUN] Would clone $gitUrl -> $expandedCloneDir');
      return;
    }

    _cloneExternalRepo(gitUrl, expandedCloneDir);
  }

  void _cloneExternalRepo(String gitUrl, String expandedCloneDir) {
    try {
      fs
          .directory(pathContext.dirname(expandedCloneDir))
          .createSync(recursive: true);
      _log('  [CLONE] $gitUrl -> $expandedCloneDir');
      final result = gitCloner(gitUrl, expandedCloneDir);
      if (result.exitCode != 0) {
        final detail = '${result.stderr ?? ''}'.trim();
        final suffix = detail.isEmpty ? '' : ': $detail';
        _log(
          '  [WARN] Failed to clone $gitUrl -> $expandedCloneDir '
          '(exit ${result.exitCode})$suffix',
        );
      }
    } on ProcessException catch (e) {
      _log(
        '  [WARN] Failed to clone $gitUrl -> $expandedCloneDir: ${e.message}',
      );
    } on FileSystemException catch (e) {
      _log(
        '  [WARN] Failed to clone $gitUrl -> $expandedCloneDir: ${e.message}',
      );
    }
  }

  String _expandHome(String rawPath) {
    if (rawPath == '~') {
      return homeDir;
    }
    if (rawPath.startsWith('~/')) {
      return pathContext.join(homeDir, rawPath.substring(2));
    }
    return rawPath;
  }

  /// Syncs rule markdown files located in `.agents/rules/` into
  /// `~/.gemini/config/rules/`.
  List<SyncAction> syncRules() {
    final rulesDir = fs.directory(rulesSrcDir);
    if (!rulesDir.existsSync()) {
      return const [];
    }
    final (:enabled, :disabled) = SyncConfig.partitionRuleFiles(
      fs: fs,
      rulesDirPath: rulesSrcDir,
      selector: machineSelector,
    );
    final actions = [
      for (final file in enabled)
        linkEntry(srcPath: file.path, targetParentDir: rulesTargetDir),
    ];
    for (final file in disabled) {
      _unlinkIfTargeting(file.path, rulesTargetDir);
    }
    _pruneDeletedRuleLinks();
    return actions;
  }

  void _pruneDeletedRuleLinks() {
    final targetDir = fs.directory(rulesTargetDir);
    if (!targetDir.existsSync()) return;
    final srcRoot = pathContext.normalize(rulesSrcDir);
    final links = targetDir
        .listSync(followLinks: false)
        .whereType<Link>()
        .toList();
    for (final link in links) {
      final rawTarget = link.targetSync();
      final resolved = pathContext.normalize(
        pathContext.isAbsolute(rawTarget)
            ? rawTarget
            : pathContext.join(rulesTargetDir, rawTarget),
      );
      if (pathContext.isWithin(srcRoot, resolved) &&
          !fs.file(resolved).existsSync()) {
        if (!dryRun) link.deleteSync();
        _log('  [UNLINK] ${pathContext.basename(link.path)} -> removed rule');
      }
    }
  }

  List<SyncAction> _syncSingleSkill(
    String skillPath,
    Set<String>? seenNames, {
    String? overrideName,
  }) {
    final name = overrideName ?? pathContext.basename(skillPath);
    if (seenNames != null && seenNames.contains(name)) {
      _log('  [SKIP] $name -> duplicate skill name (already linked)');
      return [
        SyncAction(
          name: name,
          sourcePath: skillPath,
          targetPath: pathContext.join(skillsTargetDir, name),
          type: SyncActionType.skipped,
          message: 'Duplicate skill name',
        ),
      ];
    }

    final actions = _linkSkillToTargets(skillPath, overrideName: overrideName);
    if (seenNames != null &&
        actions.any((a) => a.type != SyncActionType.skipped)) {
      seenNames.add(name);
    }
    return actions;
  }

  void _unlinkUnlistedSkill(String skillPath, {String? overrideName}) {
    _unlinkIfTargeting(skillPath, skillsTargetDir, overrideName: overrideName);
    _unlinkIfTargeting(skillPath, geminiSkillsDir, overrideName: overrideName);
  }

  void _unlinkIfTargeting(
    String srcPath,
    String targetParentDir, {
    String? overrideName,
  }) {
    final name = overrideName ?? pathContext.basename(srcPath);
    final linkPath = pathContext.join(targetParentDir, name);
    if (fs.typeSync(linkPath, followLinks: false) !=
        FileSystemEntityType.link) {
      return;
    }
    final relativeTarget = pathContext.relative(srcPath, from: targetParentDir);
    final currentTarget = fs.link(linkPath).targetSync();
    if (currentTarget != srcPath && currentTarget != relativeTarget) {
      return;
    }
    if (!dryRun) {
      fs.link(linkPath).deleteSync();
    }
    _log(
      '  [UNLINK] $name -> unlisted in ${pathContext.basename(targetParentDir)}',
    );
  }

  List<Directory> _listSubdirectories(Directory parent) {
    return parent.listSync().whereType<Directory>().toList()
      ..sort((a, b) => a.path.compareTo(b.path));
  }

  List<SyncAction> _linkSkillToTargets(
    String skillPath, {
    String? overrideName,
  }) {
    final actionGlobal = linkEntry(
      srcPath: skillPath,
      targetParentDir: skillsTargetDir,
      relativeLink: false,
      requireSkillMd: true,
      overrideName: overrideName,
    );
    final actionGemini = linkEntry(
      srcPath: skillPath,
      targetParentDir: geminiSkillsDir,
      relativeLink: true,
      requireSkillMd: true,
      overrideName: overrideName,
    );
    return [actionGlobal, actionGemini];
  }

  /// Syncs agent personas located in `.agents/agents/`.
  List<SyncAction> syncAgents() {
    final actions = <SyncAction>[];
    final agentsDir = fs.directory(agentsSrcDir);
    if (!agentsDir.existsSync()) {
      return actions;
    }

    for (final entity in _listSubdirectories(agentsDir)) {
      actions.add(
        linkEntry(
          srcPath: entity.path,
          targetParentDir: agentsConfTargetDir,
          relativeLink: false,
          requireSkillMd: false,
        ),
      );
    }
    return actions;
  }

  /// Links a single source file or directory into [targetParentDir].
  ///
  /// Existing regular files or directories at the target path are renamed to
  /// `.bak` before creating the symlink.
  SyncAction linkEntry({
    required String srcPath,
    required String targetParentDir,
    bool relativeLink = false,
    bool requireSkillMd = false,
    String? overrideName,
  }) {
    final name = overrideName ?? pathContext.basename(srcPath);
    final destLinkPath = pathContext.join(targetParentDir, name);

    if (requireSkillMd && !_hasSkillMd(srcPath)) {
      return SyncAction(
        name: name,
        sourcePath: srcPath,
        targetPath: destLinkPath,
        type: SyncActionType.skipped,
        message: 'Missing SKILL.md',
      );
    }

    final linkTarget = relativeLink
        ? pathContext.relative(srcPath, from: targetParentDir)
        : srcPath;

    final destType = fs.typeSync(destLinkPath, followLinks: false);

    return switch (destType) {
      FileSystemEntityType.link => _handleExistingLink(
        destLinkPath: destLinkPath,
        name: name,
        targetParentDir: targetParentDir,
        linkTarget: linkTarget,
        srcPath: srcPath,
      ),
      FileSystemEntityType.directory => _backupAndLink(
        destLinkPath: destLinkPath,
        name: name,
        linkTarget: linkTarget,
        srcPath: srcPath,
        entity: fs.directory(destLinkPath),
        kind: 'directory',
      ),
      FileSystemEntityType.file => _backupAndLink(
        destLinkPath: destLinkPath,
        name: name,
        linkTarget: linkTarget,
        srcPath: srcPath,
        entity: fs.file(destLinkPath),
        kind: 'file',
      ),
      _ => _createNewLink(
        destLinkPath: destLinkPath,
        name: name,
        targetParentDir: targetParentDir,
        linkTarget: linkTarget,
        srcPath: srcPath,
      ),
    };
  }

  bool _hasSkillMd(String srcPath) {
    return fs.file(pathContext.join(srcPath, 'SKILL.md')).existsSync();
  }

  SyncAction _handleExistingLink({
    required String destLinkPath,
    required String name,
    required String targetParentDir,
    required String linkTarget,
    required String srcPath,
  }) {
    final currentTarget = fs.link(destLinkPath).targetSync();
    if (currentTarget == linkTarget || currentTarget == srcPath) {
      _log(
        '  [OK] $name -> already linked in ${pathContext.basename(targetParentDir)}',
      );
      return SyncAction(
        name: name,
        sourcePath: srcPath,
        targetPath: destLinkPath,
        type: SyncActionType.ok,
      );
    }

    _log(
      '  [UPDATE] $name -> updating link in ${pathContext.basename(targetParentDir)} from $currentTarget',
    );
    if (!dryRun) {
      fs.link(destLinkPath).deleteSync();
      fs.link(destLinkPath).createSync(linkTarget);
    }
    return SyncAction(
      name: name,
      sourcePath: srcPath,
      targetPath: destLinkPath,
      type: SyncActionType.updated,
      message: 'Updated target from $currentTarget to $linkTarget',
    );
  }

  SyncAction _backupAndLink({
    required String destLinkPath,
    required String name,
    required String linkTarget,
    required String srcPath,
    required FileSystemEntity entity,
    required String kind,
  }) {
    final backupPath = _availableBackupPath(destLinkPath);
    _log(
      '  [BACKUP] Existing $kind found at $destLinkPath. Backing up to $backupPath',
    );
    if (!dryRun) {
      entity.renameSync(backupPath);
      fs.link(destLinkPath).createSync(linkTarget);
    }
    return SyncAction(
      name: name,
      sourcePath: srcPath,
      targetPath: destLinkPath,
      type: SyncActionType.backedUpAndLinked,
      message: 'Backed up existing $kind to $backupPath',
    );
  }

  String _availableBackupPath(String destLinkPath) {
    var candidate = '$destLinkPath.bak';
    var suffix = 1;
    while (fs.typeSync(candidate, followLinks: false) !=
        FileSystemEntityType.notFound) {
      candidate = '$destLinkPath.bak.$suffix';
      suffix++;
    }
    return candidate;
  }

  SyncAction _createNewLink({
    required String destLinkPath,
    required String name,
    required String targetParentDir,
    required String linkTarget,
    required String srcPath,
  }) {
    if (!dryRun) {
      fs.link(destLinkPath).createSync(linkTarget);
    }
    _log(
      '  [LINKED] $name in ${pathContext.basename(targetParentDir)} -> $linkTarget',
    );
    return SyncAction(
      name: name,
      sourcePath: srcPath,
      targetPath: destLinkPath,
      type: SyncActionType.linked,
    );
  }
}
