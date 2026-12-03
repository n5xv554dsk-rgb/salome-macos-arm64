import 'package:elderly_identity_app/core/config/demo_flags.dart';
import 'package:elderly_identity_app/core/l10n/fa_strings.dart';
import 'package:elderly_identity_app/core/theme/app_theme.dart';
import 'package:elderly_identity_app/presentation/screens/capture/video_record_screen.dart';
import 'package:flutter/services.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:material_ui/material_ui.dart';

void main() {
  // Like the iOS Simulator: the camera plugin reports no cameras at all, so
  // the recorder lands in its "camera unavailable" state.
  const cameraChannel = MethodChannel('plugins.flutter.io/camera');
  setUp(() {
    TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger.setMockMethodCallHandler(
      cameraChannel,
      (call) async => call.method == 'availableCameras' ? <Map<String, Object>>[] : null,
    );
  });
  tearDown(() {
    TestDefaultBinaryMessengerBinding.instance.defaultBinaryMessenger.setMockMethodCallHandler(cameraChannel, null);
  });

  for (final size in const [Size(1366, 1024), Size(820, 1180), Size(390, 844)]) {
    testWidgets('no camera: demo gallery fallback is offered at ${size.width.toInt()}x${size.height.toInt()}',
        (tester) async {
      tester.view.physicalSize = size;
      tester.view.devicePixelRatio = 1;
      addTearDown(tester.view.reset);

      await tester.pumpWidget(MaterialApp(
        theme: AppTheme.light(),
        home: const Directionality(
          textDirection: TextDirection.rtl,
          child: VideoRecordScreen(script: 'اینجانب علی صفی'),
        ),
      ));
      await tester.pumpAndSettle();

      expect(find.text(FaStrings.cameraUnavailable), findsOneWidget);
      // Debug/test builds enable the fallback; release builds never do.
      expect(DemoFlags.galleryVideoFallback, isTrue);
      expect(find.text(FaStrings.demoPickVideo), findsOneWidget);
      expect(find.text(FaStrings.demoVideoHint), findsOneWidget);
      expect(tester.takeException(), isNull);
    });
  }
}
