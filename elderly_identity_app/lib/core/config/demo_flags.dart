import 'package:flutter/foundation.dart';

/// Build-time switches for the stakeholder demo.
class DemoFlags {
  const DemoFlags._();

  /// Lets the presenter pick a ready-made clip from the gallery in the video
  /// step, but ONLY when the device has no usable camera (for example the
  /// iOS Simulator on a Mac, which has none).
  ///
  /// It is on in debug and profile builds and can never be on in a release
  /// build (`flutter run --release`), so a real iPad demo or a shipped app
  /// never shows it. To hide it in a debug build too, pass
  /// `--dart-define=DEMO_GALLERY_VIDEO=false`.
  static const galleryVideoFallback =
      !kReleaseMode && bool.fromEnvironment('DEMO_GALLERY_VIDEO', defaultValue: true);
}
