import 'package:dotfiles/src/iterm_sessions/models.dart';
import 'package:dotfiles/src/process_runner.dart';
import 'package:file/file.dart';
import 'package:file/local.dart';

/// Session TTY and custom RGB tab color extracted from iTerm2's SavedState.
class SavedSessionColor {
  const SavedSessionColor({required this.tty, this.rgb});

  final String tty;
  final RgbColor? rgb;
}

/// Parses an XML1-converted `NSKeyedArchiver` Session plist from iTerm2's
/// `restorable-state.sqlite` to extract the TTY and manual UI Tab Color.
SavedSessionColor? parseSavedSessionXml(String xml) {
  final objectsBody = _extractObjectsArrayBody(xml);
  if (objectsBody == null) return null;
  final objects = _parseTopLevelPlistElements(objectsBody);
  if (objects.length < 2) return null;

  final root = _resolveUid(objects, 1);
  if (root is! Map<String, Object?>) return null;
  final tty = root['TTY'];
  if (tty is! String || tty.isEmpty) return null;

  final bookmark = root['Bookmark'];
  if (bookmark is! Map<String, Object?>) return SavedSessionColor(tty: tty);
  if (bookmark['Use Tab Color'] != true) return SavedSessionColor(tty: tty);

  final colorMap = bookmark['Tab Color'];
  if (colorMap is! Map<String, Object?>) return SavedSessionColor(tty: tty);
  final rgb = _rgbFromColorMap(colorMap);
  return SavedSessionColor(tty: tty, rgb: rgb);
}

RgbColor? _rgbFromColorMap(Map<String, Object?> map) {
  final r = map['Red Component'];
  final g = map['Green Component'];
  final b = map['Blue Component'];
  if (r is! num || g is! num || b is! num) return null;
  return RgbColor(
    (r * 255).round().clamp(0, 255),
    (g * 255).round().clamp(0, 255),
    (b * 255).round().clamp(0, 255),
  );
}

String? _extractObjectsArrayBody(String xml) {
  const marker = r'<key>$objects</key>';
  final idx = xml.indexOf(marker);
  if (idx < 0) return null;
  final start = xml.indexOf('<array>', idx + marker.length);
  if (start < 0) return null;
  final end = _findMatchingClose(xml, start, 'array');
  if (end < 0) return null;
  return xml.substring(start + '<array>'.length, end);
}

int _findMatchingClose(String xml, int openTagStart, String tag) {
  final tokenPat = RegExp('<(/?)$tag(?:\\s[^>]*|/)?>');
  var depth = 0;
  for (final m in tokenPat.allMatches(xml, openTagStart)) {
    final full = m.group(0)!;
    if (full.endsWith('/>')) continue;
    depth += m.group(1) == '/' ? -1 : 1;
    if (depth == 0) return m.start;
  }
  return -1;
}

class _PlistToken {
  const _PlistToken(this.tag, this.body, this.nextPos);
  final String tag;
  final String body;
  final int nextPos;
}

List<Object?> _parseTopLevelPlistElements(String body) {
  final items = <Object?>[];
  var pos = 0;
  while (true) {
    final tok = _nextElement(body, pos);
    if (tok == null) break;
    items.add(_convertToken(tok));
    pos = tok.nextPos;
  }
  return items;
}

_PlistToken? _nextElement(String s, int start) {
  final open = s.indexOf('<', start);
  if (open < 0) return null;
  final closeBracket = s.indexOf('>', open);
  if (closeBracket < 0) return null;
  final rawTag = s.substring(open + 1, closeBracket).trim();
  if (rawTag.endsWith('/')) {
    final name = rawTag.substring(0, rawTag.length - 1).trim();
    return _PlistToken(name, '', closeBracket + 1);
  }
  final end = _findMatchingClose(s, open, rawTag);
  if (end < 0) return null;
  return _PlistToken(
    rawTag,
    s.substring(closeBracket + 1, end),
    end + '</$rawTag>'.length,
  );
}

class _UidRef {
  const _UidRef(this.index);
  final int index;
}

Object? _convertToken(_PlistToken tok) {
  switch (tok.tag) {
    case 'string':
      return tok.body;
    case 'integer':
      return int.tryParse(tok.body.trim()) ?? 0;
    case 'real':
      return double.tryParse(tok.body.trim()) ?? 0.0;
    case 'true':
      return true;
    case 'false':
      return false;
    case 'array':
      return _parseTopLevelPlistElements(tok.body);
    case 'dict':
      return _parseDict(tok.body);
    default:
      return null;
  }
}

Object _parseDict(String body) {
  final map = <String, Object?>{};
  var pos = 0;
  while (true) {
    final kTok = _nextElement(body, pos);
    if (kTok == null || kTok.tag != 'key') break;
    final vTok = _nextElement(body, kTok.nextPos);
    if (vTok == null) break;
    map[kTok.body] = _convertToken(vTok);
    pos = vTok.nextPos;
  }
  final uid = map[r'CF$UID'];
  if (map.length == 1 && uid is int) return _UidRef(uid);
  return map;
}

Object? _resolveUid(List<Object?> objects, int index, [Set<int>? seen]) {
  if (index <= 0 || index >= objects.length) return null;
  final visited = seen ?? <int>{};
  if (!visited.add(index)) return null;
  final raw = objects[index];
  if (raw is! Map<String, Object?>) return raw;

  final nsKeys = raw['NS.keys'];
  final nsObjs = raw['NS.objects'];
  if (nsKeys is List && nsObjs is List) {
    final out = <String, Object?>{};
    for (var i = 0; i < nsKeys.length && i < nsObjs.length; i++) {
      final k = _deref(objects, nsKeys[i], {...visited});
      if (k is String) out[k] = _deref(objects, nsObjs[i], {...visited});
    }
    return out;
  }
  return raw;
}

Object? _deref(List<Object?> objects, Object? val, Set<int> visited) =>
    val is _UidRef ? _resolveUid(objects, val.index, visited) : val;

/// Reads TTY -> RGB tab color map from iTerm2's `restorable-state.sqlite`.
Future<Map<String, RgbColor>> readItermSavedTabColors({
  required String sqlitePath,
  required ProcessRunner runner,
  FileSystem fs = const LocalFileSystem(),
}) async {
  final res = await runner('sqlite3', [
    sqlitePath,
    "SELECT hex(data) FROM Node WHERE key='Session';",
  ]);
  if (res.exitCode != 0) return const {};

  final colors = <String, RgbColor>{};
  for (final hexLine in (res.stdout as String).split('\n')) {
    final trimmed = hexLine.trim();
    if (trimmed.isEmpty) continue;
    final color = await _decodeHexSession(trimmed, runner, fs);
    if (color?.rgb != null) colors[color!.tty] = color.rgb!;
  }
  return colors;
}

Future<SavedSessionColor?> _decodeHexSession(
  String hexData,
  ProcessRunner runner,
  FileSystem fs,
) async {
  final tmpDir = fs.systemTempDirectory.createTempSync('jtabs_plist_');
  try {
    final tmpFile = tmpDir.childFile('session.bplist');
    await tmpFile.writeAsBytes(_hexToBytes(hexData));
    final xmlRes = await runner('plutil', [
      '-convert',
      'xml1',
      tmpFile.path,
      '-o',
      '-',
    ]);
    if (xmlRes.exitCode != 0) return null;
    return parseSavedSessionXml(xmlRes.stdout as String);
  } finally {
    if (tmpDir.existsSync()) tmpDir.deleteSync(recursive: true);
  }
}

List<int> _hexToBytes(String hex) {
  final out = <int>[];
  for (var i = 0; i + 1 < hex.length; i += 2) {
    out.add(int.parse(hex.substring(i, i + 2), radix: 16));
  }
  return out;
}
