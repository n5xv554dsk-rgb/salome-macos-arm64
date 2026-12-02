import 'dart:io';

import 'package:camera/camera.dart';
import 'package:flutter/services.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/platform/permission_service.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/entities/entities.dart';
import '../../widgets/elderly_widgets.dart';

/// Rear-camera capture with an alignment frame shaped like the document.
/// Returns the temporary path of the photo, or `null` if cancelled.
class DocumentCameraScreen extends StatefulWidget {
  const DocumentCameraScreen({super.key, required this.type});

  final DocumentType type;

  @override
  State<DocumentCameraScreen> createState() => _DocumentCameraScreenState();
}

class _DocumentCameraScreenState extends State<DocumentCameraScreen> with WidgetsBindingObserver {
  CameraController? _camera;
  bool _denied = false;
  bool _unavailable = false;
  bool _busy = false;

  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addObserver(this);
    _init();
  }

  @override
  void dispose() {
    WidgetsBinding.instance.removeObserver(this);
    _camera?.dispose();
    super.dispose();
  }

  @override
  void didChangeAppLifecycleState(AppLifecycleState state) {
    final cam = _camera;
    if (state == AppLifecycleState.inactive || state == AppLifecycleState.paused) {
      if (cam != null) {
        _camera = null;
        cam.dispose();
      }
    } else if (state == AppLifecycleState.resumed && _camera == null) {
      _init();
    }
  }

  Future<void> _init() async {
    setState(() {
      _denied = false;
      _unavailable = false;
    });
    try {
      final cameras = await availableCameras();
      if (cameras.isEmpty) {
        setState(() => _unavailable = true);
        return;
      }
      final back = cameras.firstWhere(
        (c) => c.lensDirection == CameraLensDirection.back,
        orElse: () => cameras.first,
      );
      final c = CameraController(back, ResolutionPreset.veryHigh, enableAudio: false);
      await c.initialize();
      await c.setFlashMode(FlashMode.off);
      await c.setFocusMode(FocusMode.auto);
      if (!mounted) {
        await c.dispose();
        return;
      }
      setState(() => _camera = c);
    } on CameraException catch (e) {
      if (!mounted) return;
      setState(() {
        if (e.code.contains('AccessDenied') || e.code.contains('AccessRestricted')) {
          _denied = true;
        } else {
          _unavailable = true;
        }
      });
    } on Object {
      if (mounted) setState(() => _unavailable = true);
    }
  }

  Future<void> _capture() async {
    final cam = _camera;
    if (cam == null || _busy) return;
    setState(() => _busy = true);
    try {
      HapticFeedback.mediumImpact();
      final file = await cam.takePicture();
      if (mounted) Navigator.of(context).pop(file.path);
    } on Object {
      if (mounted) setState(() => _busy = false);
    }
  }

  @override
  Widget build(BuildContext context) {
    final cam = _camera;
    Widget body;
    if (_denied) {
      body = Center(
        child: SingleChildScrollView(
          padding: const EdgeInsets.all(24),
          child: ConstrainedBox(
            constraints: const BoxConstraints(maxWidth: 640),
            child: PermissionDeniedView(kind: PermissionKind.camera, onRetry: _init),
          ),
        ),
      );
    } else if (_unavailable) {
      body = Center(
        child: Padding(
          padding: const EdgeInsets.all(24),
          child: Column(mainAxisSize: MainAxisSize.min, children: [
            const InfoBanner(text: FaStrings.cameraUnavailable, kind: BannerKind.warning),
            const SizedBox(height: 16),
            BigButton(label: FaStrings.tryAgain, icon: Icons.refresh_rounded, onPressed: _init, expand: false),
          ]),
        ),
      );
    } else if (cam == null || !cam.value.isInitialized) {
      body = const Center(child: CircularProgressIndicator(color: Colors.white));
    } else {
      body = Stack(fit: StackFit.expand, children: [
        Center(child: CameraPreview(cam)),
        CustomPaint(painter: _FramePainter(aspectRatio: widget.type.frameAspectRatio)),
        Positioned(
          top: 16,
          left: 16,
          right: 16,
          child: Column(children: [
            _Pill(text: FaStrings.alignDocument, icon: Icons.crop_free_rounded),
            const SizedBox(height: 8),
            _Pill(text: FaStrings.holdSteady, icon: Icons.back_hand_outlined),
          ]),
        ),
      ]);
    }

    return Scaffold(
      backgroundColor: Colors.black,
      appBar: AppBar(
        backgroundColor: Colors.black,
        foregroundColor: Colors.white,
        title: Text(FaStrings.documentTitle(widget.type), style: const TextStyle(color: Colors.white)),
        automaticallyImplyLeading: false,
      ),
      body: SafeArea(
        child: Column(children: [
          Expanded(child: body),
          Container(
            color: Colors.black,
            padding: const EdgeInsets.fromLTRB(24, 12, 24, 20),
            child: Center(
              child: ConstrainedBox(
                constraints: const BoxConstraints(maxWidth: 820),
                child: Row(children: [
                  Expanded(
                    child: OutlinedButton.icon(
                      style: OutlinedButton.styleFrom(
                        backgroundColor: Colors.transparent,
                        foregroundColor: Colors.white,
                        side: const BorderSide(color: Colors.white, width: 2),
                      ),
                      icon: const Icon(Icons.close_rounded, size: 28),
                      label: const Text(FaStrings.cancel),
                      onPressed: () => Navigator.of(context).pop(),
                    ),
                  ),
                  const SizedBox(width: 20),
                  Expanded(
                    flex: 2,
                    child: BigButton(
                      label: FaStrings.capture,
                      icon: Icons.camera_alt_rounded,
                      kind: BigButtonKind.success,
                      busy: _busy,
                      onPressed: cam == null ? null : _capture,
                    ),
                  ),
                ]),
              ),
            ),
          ),
        ]),
      ),
    );
  }
}

class _Pill extends StatelessWidget {
  const _Pill({required this.text, required this.icon});
  final String text;
  final IconData icon;

  @override
  Widget build(BuildContext context) => Container(
        padding: const EdgeInsets.symmetric(horizontal: 18, vertical: 10),
        decoration: BoxDecoration(color: const Color(0xCC000000), borderRadius: BorderRadius.circular(30)),
        child: Row(mainAxisSize: MainAxisSize.min, children: [
          Icon(icon, color: Colors.white, size: 26),
          const SizedBox(width: 10),
          Flexible(
            child: Text(text, style: const TextStyle(color: Colors.white, fontSize: 21, fontWeight: FontWeight.w700)),
          ),
        ]),
      );
}

/// Darkens everything outside the document frame and draws thick corners.
class _FramePainter extends CustomPainter {
  _FramePainter({required this.aspectRatio});
  final double aspectRatio;

  @override
  void paint(Canvas canvas, Size size) {
    final maxW = size.width * 0.82;
    final maxH = size.height * 0.62;
    var w = maxW;
    var h = w / aspectRatio;
    if (h > maxH) {
      h = maxH;
      w = h * aspectRatio;
    }
    final rect = Rect.fromCenter(center: size.center(const Offset(0, 30)), width: w, height: h);
    final rrect = RRect.fromRectAndRadius(rect, const Radius.circular(18));

    final shade = Path()
      ..fillType = PathFillType.evenOdd
      ..addRect(Offset.zero & size)
      ..addRRect(rrect);
    canvas.drawPath(shade, Paint()..color = const Color(0x99000000));

    canvas.drawRRect(
      rrect,
      Paint()
        ..style = PaintingStyle.stroke
        ..strokeWidth = 3
        ..color = Colors.white,
    );

    final corner = Paint()
      ..style = PaintingStyle.stroke
      ..strokeWidth = 9
      ..strokeCap = StrokeCap.round
      ..color = const Color(0xFF7CF29C);
    const l = 48.0;
    for (final (p, dx, dy) in [
      (rect.topLeft, 1.0, 1.0),
      (rect.topRight, -1.0, 1.0),
      (rect.bottomLeft, 1.0, -1.0),
      (rect.bottomRight, -1.0, -1.0),
    ]) {
      canvas.drawLine(p, p.translate(l * dx, 0), corner);
      canvas.drawLine(p, p.translate(0, l * dy), corner);
    }
  }

  @override
  bool shouldRepaint(_FramePainter old) => old.aspectRatio != aspectRatio;
}

/// «آیا نوشته‌های این عکس کاملاً واضح و خوانا است؟»
/// Returns `true` when the user confirms the photo is legible.
class LegibilityCheckScreen extends StatelessWidget {
  const LegibilityCheckScreen({super.key, required this.imagePath, required this.type});

  final String imagePath;
  final DocumentType type;

  @override
  Widget build(BuildContext context) {
    final wide = MediaQuery.sizeOf(context).width >= AppSizes.wideBreakpoint;
    final image = ClipRRect(
      borderRadius: BorderRadius.circular(AppSizes.radius),
      child: Container(
        color: Colors.black,
        child: InteractiveViewer(
          maxScale: 5,
          child: Center(child: Image.file(File(imagePath), fit: BoxFit.contain)),
        ),
      ),
    );
    final panel = Column(
      mainAxisSize: MainAxisSize.min,
      crossAxisAlignment: CrossAxisAlignment.stretch,
      children: [
        Text(FaStrings.legibilityQuestion, textAlign: TextAlign.center, style: Theme.of(context).textTheme.headlineSmall),
        const SizedBox(height: 8),
        const Text(FaStrings.zoomHint, textAlign: TextAlign.center),
        const SizedBox(height: 20),
        BigButton(
          label: FaStrings.legibilityYes,
          icon: Icons.check_circle_rounded,
          kind: BigButtonKind.success,
          onPressed: () => Navigator.of(context).pop(true),
        ),
        const SizedBox(height: 14),
        BigButton(
          label: FaStrings.legibilityNo,
          icon: Icons.replay_rounded,
          kind: BigButtonKind.secondary,
          onPressed: () => Navigator.of(context).pop(false),
        ),
      ],
    );
    return PopScope(
      canPop: false,
      onPopInvokedWithResult: (didPop, _) {
        if (!didPop) Navigator.of(context).pop(false);
      },
      child: Scaffold(
        appBar: AppBar(title: Text(FaStrings.documentTitle(type)), automaticallyImplyLeading: false),
        body: SafeArea(
          child: Padding(
            padding: const EdgeInsets.all(24),
            child: wide
                ? Row(children: [
                    Expanded(flex: 3, child: image),
                    const SizedBox(width: 28),
                    Expanded(flex: 2, child: Center(child: SingleChildScrollView(child: panel))),
                  ])
                : Column(children: [
                    Expanded(child: image),
                    const SizedBox(height: 20),
                    panel,
                  ]),
          ),
        ),
      ),
    );
  }
}
