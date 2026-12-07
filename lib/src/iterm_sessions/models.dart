/// An RGB color for an iTerm2 tab (0-255 per channel).
class RgbColor {
  const RgbColor(this.r, this.g, this.b);

  factory RgbColor.fromJson(Map<String, dynamic> json) =>
      RgbColor(json['r'] as int, json['g'] as int, json['b'] as int);

  final int r;
  final int g;
  final int b;

  /// Named palette of distinct iTerm2 tab colors.
  static const Map<String, RgbColor> palette = {
    'blue': RgbColor(66, 133, 244),
    'purple': RgbColor(161, 66, 244),
    'green': RgbColor(52, 168, 83),
    'orange': RgbColor(250, 123, 23),
    'teal': RgbColor(20, 184, 166),
    'yellow': RgbColor(251, 188, 4),
    'red': RgbColor(234, 67, 53),
    'pink': RgbColor(236, 72, 153),
  };

  /// Raw OSC 6 escape sequence understood by iTerm2 to color a tab.
  String toOsc6Raw() =>
      '\x1B]6;1;bg;red;brightness;$r\x07'
      '\x1B]6;1;bg;green;brightness;$g\x07'
      '\x1B]6;1;bg;blue;brightness;$b\x07';

  /// Shell `printf` command that sets the tab color before launching `jetski`.
  String toOsc6ShellPrintf() =>
      "printf '\\033]6;1;bg;red;brightness;$r\\a"
      "\\033]6;1;bg;green;brightness;$g\\a"
      "\\033]6;1;bg;blue;brightness;$b\\a'";

  Map<String, dynamic> toJson() => {'r': r, 'g': g, 'b': b};

  @override
  bool operator ==(Object other) =>
      other is RgbColor && other.r == r && other.g == g && other.b == b;

  @override
  int get hashCode => Object.hash(r, g, b);
}

/// Specification for a single iTerm2 Mayor tab and its Jetski conversation.
class TabSpec {
  const TabSpec({
    required this.name,
    required this.workspace,
    required this.conversationId,
    this.colorName,
    this.rgb,
  });

  factory TabSpec.fromJson(Map<String, dynamic> json) {
    final rawRgb = json['rgb'];
    final colorName = json['colorName'] as String?;
    return TabSpec(
      name: json['name'] as String,
      workspace: json['workspace'] as String,
      conversationId: json['conversationId'] as String,
      colorName: colorName,
      rgb: rawRgb is Map<String, dynamic>
          ? RgbColor.fromJson(rawRgb)
          : (colorName != null ? RgbColor.palette[colorName] : null),
    );
  }

  final String name;
  final String workspace;
  final String conversationId;
  final String? colorName;
  final RgbColor? rgb;

  Map<String, dynamic> toJson() => {
    'name': name,
    'workspace': workspace,
    'conversationId': conversationId,
    if (colorName != null) 'colorName': colorName,
    if (rgb != null) 'rgb': rgb!.toJson(),
  };
}

/// A Jetski CLI history entry, or a conversation summarized from several.
class DiscoveredSession {
  const DiscoveredSession({
    required this.conversationId,
    required this.workspace,
    required this.lastTimestampMs,
    required this.firstPrompt,
    required this.lastPrompt,
    int? firstTimestampMs,
  }) : firstTimestampMs = firstTimestampMs ?? lastTimestampMs;

  final String conversationId;
  final String workspace;

  /// Time of the conversation's first prompt in the history file.
  final int firstTimestampMs;
  final int lastTimestampMs;
  final String firstPrompt;
  final String lastPrompt;
}
