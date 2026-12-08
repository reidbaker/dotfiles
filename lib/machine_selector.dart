import 'dart:convert';

import 'package:file/file.dart';

/// Evaluates whether a skill or rule config entry applies to the current host.
class MachineSelector {
  const MachineSelector({required this.activeTags});

  /// Canonical host profiles mapped to the tags reported by [detect].
  static const Map<String, Set<String>> hostProfiles = {
    'mac': {'mac', 'macos'},
    // Linux workstations typically skip local macOS GUI automation; extra
    // capability tags can be set via ~/.zshenv.local (AGENT_SYNC_MACHINE).
    'cloudtop': {'linux', 'cloudtop'},
  };

  /// Detects machine capability tags from the host OS.
  factory MachineSelector.detect({
    required bool isMacOS,
    required bool isLinux,
    String? overrideTag,
  }) {
    if (overrideTag != null && overrideTag.trim().isNotEmpty) {
      return MachineSelector(
        activeTags: overrideTag
            .split(',')
            .map((s) => s.trim())
            .where((s) => s.isNotEmpty)
            .toSet(),
      );
    }

    final tags = <String>{
      if (isMacOS) ...hostProfiles['mac']!,
      if (isLinux) ...hostProfiles['cloudtop']!,
    };
    return MachineSelector(activeTags: tags);
  }

  final Set<String> activeTags;

  /// Returns true if [entryMachines] is null/empty or intersects [activeTags].
  bool matches(Set<String>? entryMachines) {
    if (entryMachines == null || entryMachines.isEmpty) {
      return true;
    }
    return entryMachines.any(activeTags.contains);
  }
}

/// Location and optional auto-clone metadata for an external skill entry in
/// `skills_config.json`.
class ExternalSkillSource {
  const ExternalSkillSource({required this.path, this.gitUrl, this.cloneDir});

  final String path;
  final String? gitUrl;
  final String? cloneDir;

  @override
  bool operator ==(Object other) =>
      identical(this, other) ||
      other is ExternalSkillSource &&
          other.path == path &&
          other.gitUrl == gitUrl &&
          other.cloneDir == cloneDir;

  @override
  int get hashCode => Object.hash(path, gitUrl, cloneDir);

  @override
  String toString() =>
      'ExternalSkillSource(path: $path, gitUrl: $gitUrl, cloneDir: $cloneDir)';
}

/// Parsed allowlist and machine filters from a `skills_config.json` or
/// `rules_config.json` file.
class SyncConfig {
  const SyncConfig({
    required this.enabledNames,
    required this.disabledNames,
    this.externalSources = const {},
    this.disabledExternalSources = const {},
  });

  final Set<String> enabledNames;
  final Set<String> disabledNames;
  final Map<String, ExternalSkillSource> externalSources;
  final Map<String, ExternalSkillSource> disabledExternalSources;

  /// Returns true when [name] is allowlisted and not disabled for the host.
  bool isEnabled(String name) =>
      enabledNames.contains(name) && !disabledNames.contains(name);

  /// Lists `.md` files in [rulesDirPath], sorted by path and partitioned into
  /// enabled and disabled sets according to `rules_config.json` for [selector].
  ///
  /// Every `.md` file is enabled when `rules_config.json` is absent or has no
  /// valid `rules` list.
  static ({List<File> enabled, List<File> disabled}) partitionRuleFiles({
    required FileSystem fs,
    required String rulesDirPath,
    required MachineSelector selector,
  }) {
    final rulesDir = fs.directory(rulesDirPath);
    if (!rulesDir.existsSync()) {
      return (enabled: const [], disabled: const []);
    }
    final config = tryLoad(
      configFile: fs.file(fs.path.join(rulesDirPath, 'rules_config.json')),
      listKey: 'rules',
      selector: selector,
    );
    final files =
        rulesDir
            .listSync()
            .whereType<File>()
            .where((f) => fs.path.basename(f.path).endsWith('.md'))
            .toList()
          ..sort((a, b) => a.path.compareTo(b.path));
    final enabled = <File>[];
    final disabled = <File>[];
    for (final file in files) {
      final name = fs.path.basename(file.path);
      if (config?.isEnabled(name) ?? true) {
        enabled.add(file);
      } else {
        disabled.add(file);
      }
    }
    return (enabled: enabled, disabled: disabled);
  }

  /// Parses `skills` or `rules` entries from [configFile], returning null if
  /// the file does not exist or has no valid entries list.
  static SyncConfig? tryLoad({
    required File configFile,
    required String listKey,
    required MachineSelector selector,
  }) {
    if (!configFile.existsSync()) {
      return null;
    }
    final decoded = jsonDecode(configFile.readAsStringSync());
    if (decoded is! Map<String, Object?>) {
      return null;
    }
    return _parseMap(decoded, listKey, selector);
  }

  static SyncConfig? _parseMap(
    Map<String, Object?> decoded,
    String listKey,
    MachineSelector selector,
  ) {
    final entries = decoded[listKey];
    final externalMap = _parseExternal(decoded['external'], selector);
    if (entries is! List<Object?>) {
      if (externalMap.enabled.isEmpty && externalMap.disabled.isEmpty) {
        return null;
      }
      return SyncConfig(
        enabledNames: externalMap.enabled.keys.toSet(),
        disabledNames: externalMap.disabled.keys.toSet(),
        externalSources: externalMap.enabled,
        disabledExternalSources: externalMap.disabled,
      );
    }

    final enabled = <String>{...externalMap.enabled.keys};
    final disabled = <String>{...externalMap.disabled.keys};

    for (final item in entries) {
      _classifyEntry(item, selector, enabled, disabled);
    }

    return SyncConfig(
      enabledNames: enabled,
      disabledNames: disabled,
      externalSources: externalMap.enabled,
      disabledExternalSources: externalMap.disabled,
    );
  }

  static void _classifyEntry(
    Object? item,
    MachineSelector selector,
    Set<String> enabled,
    Set<String> disabled,
  ) {
    if (item is String) {
      enabled.add(item);
      return;
    }
    if (item is! Map<String, Object?>) {
      return;
    }
    final name = item['name'];
    if (name is! String || name.isEmpty) {
      return;
    }
    final machines = _readStringSet(item['machines']);
    if (selector.matches(machines)) {
      enabled.add(name);
    } else {
      disabled.add(name);
    }
  }

  static ({
    Map<String, ExternalSkillSource> enabled,
    Map<String, ExternalSkillSource> disabled,
  })
  _parseExternal(Object? raw, MachineSelector selector) {
    if (raw is! List<Object?>) {
      return (enabled: const {}, disabled: const {});
    }
    final enabled = <String, ExternalSkillSource>{};
    final disabled = <String, ExternalSkillSource>{};
    for (final item in raw) {
      if (item is! Map<String, Object?>) {
        continue;
      }
      final name = _readNonEmptyString(item['name']);
      final path = _readNonEmptyString(item['path']);
      if (name == null || path == null) {
        continue;
      }
      final source = ExternalSkillSource(
        path: path,
        gitUrl: _readNonEmptyString(item['git_url']),
        cloneDir: _readNonEmptyString(item['clone_dir']),
      );
      final machines = _readStringSet(item['machines']);
      if (selector.matches(machines)) {
        enabled[name] = source;
      } else {
        disabled[name] = source;
      }
    }
    return (enabled: enabled, disabled: disabled);
  }

  static String? _readNonEmptyString(Object? raw) {
    if (raw is! String) {
      return null;
    }
    final trimmed = raw.trim();
    return trimmed.isEmpty ? null : trimmed;
  }

  static Set<String>? _readStringSet(Object? raw) {
    if (raw is! List<Object?>) {
      return null;
    }
    return raw.whereType<String>().toSet();
  }
}
