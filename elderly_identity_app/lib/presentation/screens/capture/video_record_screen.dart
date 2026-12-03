import 'dart:async';
import 'dart:io';

import 'package:camera/camera.dart';
import 'package:flutter/services.dart';
import 'package:image_picker/image_picker.dart';
import 'package:material_ui/material_ui.dart';
import 'package:video_player/video_player.dart';

import '../../../core/config/demo_flags.dart';
import '../../../core/l10n/fa_strings.dart';
import '../../../core/platform/permission_service.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/media_widgets.dart';

class VideoRecordResult {
  const VideoRecordResult({required this.tempPath, required this.durationSeconds});
  final String tempPath;
  final int durationSeconds;
}

enum _Phase { initializing, denied, unavailable, ready, countdown, recording, stopping, review }

/// Full-screen recorder with a teleprompter next to the front camera.
///
/// On every iPad the front camera sits on a bezel edge; in both portrait and
/// landscape we pin the script to the TOP edge (where the camera is on
/// current iPads in landscape and on all iPads in portrait) so the reader's
/// eyes stay close to the lens.
class VideoRecordScreen extends StatefulWidget {
  const VideoRecordScreen({super.key, required this.script, this.maxSeconds = 30});

  final String script;
  final int maxSeconds;

  @override
  State<VideoRecordScreen> createState() => _VideoRecordScreenState();
}

class _VideoRecordScreenState extends State<VideoRecordScreen> with WidgetsBindingObserver {
  CameraController? _camera;
  _Phase _phase = _Phase.initializing;
  PermissionKind _deniedKind = PermissionKind.camera;
  Timer? _timer;
  int _countdown = 3;
  int _secondsLeft = 30;
  DateTime? _startedAt;
  String? _recordedPath;
  bool _interrupted = false;

  /// Demo-only gallery pick (see [DemoFlags.galleryVideoFallback]).
  bool _pickingDemoVideo = false;
  int? _pickedSeconds;

  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addObserver(this);
    _initCamera();
  }

  @override
  void dispose() {
    WidgetsBinding.instance.removeObserver(this);
    _timer?.cancel();
    _camera?.dispose();
    super.dispose();
  }

  @override
  void didChangeAppLifecycleState(AppLifecycleState state) {
    final cam = _camera;
    if (state == AppLifecycleState.inactive || state == AppLifecycleState.paused) {
      if (_phase == _Phase.recording || _phase == _Phase.countdown) {
        // An interrupted recording is discarded; the user simply records again.
        _timer?.cancel();
        _interrupted = true;
      }
      if (cam != null && _phase != _Phase.review) {
        _camera = null;
        cam.dispose();
      }
    } else if (state == AppLifecycleState.resumed &&
        _camera == null &&
        _phase != _Phase.review &&
        // The gallery sheet also pauses the app; don't reset under it.
        !_pickingDemoVideo) {
      _initCamera();
    }
  }

  Future<void> _initCamera() async {
    setState(() => _phase = _Phase.initializing);
    try {
      final cameras = await availableCameras();
      if (!mounted || _phase == _Phase.review) return;
      if (cameras.isEmpty) {
        setState(() => _phase = _Phase.unavailable);
        return;
      }
      final front = cameras.firstWhere(
        (c) => c.lensDirection == CameraLensDirection.front,
        orElse: () => cameras.first,
      );
      final controller = CameraController(front, ResolutionPreset.high, enableAudio: true);
      await controller.initialize();
      await controller.prepareForVideoRecording();
      if (!mounted) {
        await controller.dispose();
        return;
      }
      setState(() {
        _camera = controller;
        _phase = _Phase.ready;
      });
    } on CameraException catch (e) {
      if (!mounted) return;
      final code = e.code;
      if (code.contains('Audio')) {
        _deniedKind = PermissionKind.microphone;
        setState(() => _phase = _Phase.denied);
      } else if (code.contains('AccessDenied') || code.contains('AccessRestricted')) {
        _deniedKind = PermissionKind.camera;
        setState(() => _phase = _Phase.denied);
      } else {
        setState(() => _phase = _Phase.unavailable);
      }
    } on Object {
      if (mounted) setState(() => _phase = _Phase.unavailable);
    }
  }

  void _startCountdown() {
    HapticFeedback.mediumImpact();
    _interrupted = false;
    setState(() {
      _phase = _Phase.countdown;
      _countdown = 3;
    });
    _timer?.cancel();
    _timer = Timer.periodic(const Duration(seconds: 1), (t) {
      if (_countdown <= 1) {
        t.cancel();
        _startRecording();
      } else {
        setState(() => _countdown--);
      }
    });
  }

  Future<void> _startRecording() async {
    final cam = _camera;
    if (cam == null || _interrupted) return;
    try {
      await cam.startVideoRecording();
      _startedAt = DateTime.now();
      setState(() {
        _phase = _Phase.recording;
        _secondsLeft = widget.maxSeconds;
      });
      _timer = Timer.periodic(const Duration(seconds: 1), (t) {
        if (_secondsLeft <= 1) {
          t.cancel();
          _stopRecording();
        } else {
          setState(() => _secondsLeft--);
        }
      });
    } on Object {
      if (mounted) setState(() => _phase = _Phase.unavailable);
    }
  }

  Future<void> _stopRecording() async {
    _timer?.cancel();
    final cam = _camera;
    if (cam == null || !cam.value.isRecordingVideo) return;
    setState(() => _phase = _Phase.stopping);
    try {
      final file = await cam.stopVideoRecording();
      HapticFeedback.mediumImpact();
      if (!mounted) return;
      setState(() {
        _recordedPath = file.path;
        _phase = _Phase.review;
      });
    } on Object {
      if (mounted) setState(() => _phase = _Phase.ready);
    }
  }

  /// Demo-only: on a device without a camera (the iOS Simulator), continue
  /// with a ready-made clip from the gallery. It goes through the same review
  /// screen as a recording. Never offered in release builds.
  Future<void> _pickDemoVideo() async {
    if (_pickingDemoVideo) return;
    setState(() => _pickingDemoVideo = true);
    try {
      final picked = await ImagePicker().pickVideo(source: ImageSource.gallery);
      if (picked == null || !mounted) return;
      final seconds = await _durationSecondsOf(picked.path);
      if (!mounted) return;
      setState(() {
        _recordedPath = picked.path;
        _pickedSeconds = seconds;
        _startedAt = null;
        _phase = _Phase.review;
      });
    } on Object {
      if (mounted) {
        ScaffoldMessenger.of(context).showSnackBar(const SnackBar(content: Text(FaStrings.demoVideoPickFailed)));
      }
    } finally {
      if (mounted) setState(() => _pickingDemoVideo = false);
    }
  }

  Future<int> _durationSecondsOf(String path) async {
    final controller = VideoPlayerController.file(File(path));
    try {
      await controller.initialize();
      return controller.value.duration.inSeconds.clamp(1, widget.maxSeconds);
    } on Object {
      return widget.maxSeconds;
    } finally {
      await controller.dispose();
    }
  }

  Future<void> _reRecord() async {
    final old = _recordedPath;
    _recordedPath = null;
    _pickedSeconds = null;
    if (old != null) {
      try {
        await File(old).delete();
      } on Object {
        // ignore
      }
    }
    if (_camera == null) {
      await _initCamera();
    } else {
      setState(() => _phase = _Phase.ready);
    }
  }

  void _accept() {
    final started = _startedAt;
    final seconds = _pickedSeconds ??
        (started == null
            ? widget.maxSeconds
            : DateTime.now().difference(started).inSeconds.clamp(1, widget.maxSeconds));
    Navigator.of(context).pop(VideoRecordResult(tempPath: _recordedPath!, durationSeconds: seconds));
  }

  Future<void> _cancel() async {
    _timer?.cancel();
    final cam = _camera;
    if (cam != null && cam.value.isRecordingVideo) {
      try {
        final f = await cam.stopVideoRecording();
        await File(f.path).delete();
      } on Object {
        // ignore
      }
    }
    if (_recordedPath != null) {
      try {
        await File(_recordedPath!).delete();
      } on Object {
        // ignore
      }
    }
    if (mounted) Navigator.of(context).pop();
  }

  @override
  Widget build(BuildContext context) {
    return PopScope(
      canPop: false,
      onPopInvokedWithResult: (didPop, _) {
        if (!didPop) _cancel();
      },
      child: Scaffold(
        backgroundColor: AppColors.teleprompterBg,
        body: SafeArea(
          child: _phase == _Phase.review ? _buildReview(context) : _buildRecorder(context),
        ),
      ),
    );
  }

  // ------------------------------------------------------------ recorder --
  Widget _buildRecorder(BuildContext context) {
    final landscape = MediaQuery.orientationOf(context) == Orientation.landscape;
    final recording = _phase == _Phase.recording;

    final teleprompter = Container(
      width: double.infinity,
      padding: const EdgeInsets.fromLTRB(28, 18, 28, 22),
      color: AppColors.teleprompterBg,
      child: Column(
        mainAxisSize: MainAxisSize.min,
        children: [
          const Row(mainAxisAlignment: MainAxisAlignment.center, children: [
            Icon(Icons.arrow_upward_rounded, color: AppColors.teleprompterInk, size: 30),
            SizedBox(width: 8),
            Flexible(
              child: Text(FaStrings.lookAtCamera,
                  textAlign: TextAlign.center,
                  style: TextStyle(color: AppColors.teleprompterInk, fontSize: 20, fontWeight: FontWeight.w600)),
            ),
          ]),
          const SizedBox(height: 12),
          Text(
            widget.script,
            textAlign: TextAlign.center,
            style: TextStyle(
              color: AppColors.teleprompterInk,
              fontSize: landscape ? 34 : 38,
              height: 1.75,
              fontWeight: FontWeight.w800,
            ),
          ),
        ],
      ),
    );

    final preview = _buildPreview();
    final controls = _buildControls(context, recording);

    return Column(
      children: [
        teleprompter,
        Expanded(
          child: Container(
            color: const Color(0xFF1A1A1A),
            padding: const EdgeInsets.all(20),
            child: landscape
                ? Row(children: [
                    Expanded(flex: 5, child: preview),
                    const SizedBox(width: 24),
                    Expanded(flex: 4, child: controls),
                  ])
                : Column(children: [
                    Expanded(child: preview),
                    const SizedBox(height: 20),
                    controls,
                  ]),
          ),
        ),
      ],
    );
  }

  Widget _buildPreview() {
    final cam = _camera;
    Widget inner;
    switch (_phase) {
      case _Phase.denied:
        return SingleChildScrollView(child: PermissionDeniedView(kind: _deniedKind, onRetry: _initCamera));
      case _Phase.unavailable:
        return Center(
          child: SingleChildScrollView(
            child: Column(mainAxisSize: MainAxisSize.min, children: [
              const InfoBanner(text: FaStrings.cameraUnavailable, kind: BannerKind.warning),
              const SizedBox(height: 16),
              BigButton(label: FaStrings.tryAgain, icon: Icons.refresh_rounded, onPressed: _initCamera, expand: false),
              if (DemoFlags.galleryVideoFallback) ...[
                const SizedBox(height: 28),
                const InfoBanner(text: FaStrings.demoVideoHint, kind: BannerKind.info),
                const SizedBox(height: 16),
                BigButton(
                  label: FaStrings.demoPickVideo,
                  icon: Icons.video_library_rounded,
                  kind: BigButtonKind.secondary,
                  busy: _pickingDemoVideo,
                  onPressed: _pickDemoVideo,
                  expand: false,
                ),
              ],
            ]),
          ),
        );
      default:
        if (cam == null || !cam.value.isInitialized) {
          inner = const Center(child: CircularProgressIndicator(color: Colors.white));
        } else {
          inner = Center(
            child: ClipRRect(borderRadius: BorderRadius.circular(24), child: CameraPreview(cam)),
          );
        }
    }
    return Stack(children: [
      Positioned.fill(child: inner),
      if (_phase == _Phase.countdown)
        Positioned.fill(
          child: Container(
            color: const Color(0x99000000),
            alignment: Alignment.center,
            child: Column(mainAxisSize: MainAxisSize.min, children: [
              const Text(FaStrings.getReady, style: TextStyle(color: Colors.white, fontSize: 30, fontWeight: FontWeight.w700)),
              Text(DigitNormalizer.persianNumber(_countdown),
                  style: const TextStyle(color: Colors.white, fontSize: 120, fontWeight: FontWeight.w900)),
            ]),
          ),
        ),
      if (_phase == _Phase.recording)
        PositionedDirectional(
          top: 12,
          start: 12,
          child: Container(
            padding: const EdgeInsets.symmetric(horizontal: 16, vertical: 8),
            decoration: BoxDecoration(color: AppColors.recording, borderRadius: BorderRadius.circular(30)),
            child: const Row(mainAxisSize: MainAxisSize.min, children: [
              Icon(Icons.fiber_manual_record, color: Colors.white, size: 22),
              SizedBox(width: 8),
              Text(FaStrings.recordingNow, style: TextStyle(color: Colors.white, fontSize: 20, fontWeight: FontWeight.w800)),
            ]),
          ),
        ),
    ]);
  }

  Widget _buildControls(BuildContext context, bool recording) {
    final progress = recording ? 1 - (_secondsLeft / widget.maxSeconds) : 0.0;
    final canStart = _phase == _Phase.ready;
    return Column(
      mainAxisSize: MainAxisSize.min,
      mainAxisAlignment: MainAxisAlignment.center,
      crossAxisAlignment: CrossAxisAlignment.stretch,
      children: [
        // Countdown timer + progress bar (always visible for orientation).
        Text(
          recording ? FaStrings.secondsLeft(_secondsLeft) : FaStrings.secondsLeft(widget.maxSeconds),
          textAlign: TextAlign.center,
          style: const TextStyle(color: Colors.white, fontSize: 30, fontWeight: FontWeight.w800),
        ),
        const SizedBox(height: 12),
        ClipRRect(
          borderRadius: BorderRadius.circular(10),
          child: LinearProgressIndicator(
            value: progress,
            minHeight: 20,
            backgroundColor: const Color(0xFF444444),
            color: AppColors.recording,
          ),
        ),
        const SizedBox(height: 24),
        if (recording || _phase == _Phase.stopping)
          BigButton(
            label: FaStrings.stopRecording,
            icon: Icons.stop_rounded,
            kind: BigButtonKind.danger,
            busy: _phase == _Phase.stopping,
            onPressed: _stopRecording,
          )
        else
          BigButton(
            label: FaStrings.startRecording,
            icon: Icons.videocam_rounded,
            kind: BigButtonKind.success,
            onPressed: canStart ? _startCountdown : null,
          ),
        const SizedBox(height: 12),
        OutlinedButton.icon(
          style: OutlinedButton.styleFrom(
            backgroundColor: Colors.transparent,
            foregroundColor: Colors.white,
            side: const BorderSide(color: Colors.white, width: 2),
          ),
          icon: const Icon(Icons.close_rounded, size: 28),
          label: const Text(FaStrings.cancel),
          onPressed: _cancel,
        ),
      ],
    );
  }

  // -------------------------------------------------------------- review --
  Widget _buildReview(BuildContext context) {
    return Container(
      color: AppColors.background,
      child: SingleChildScrollView(
        padding: const EdgeInsets.all(28),
        child: Center(
          child: ConstrainedBox(
            constraints: const BoxConstraints(maxWidth: 820),
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              Text(FaStrings.reviewVideoTitle,
                  textAlign: TextAlign.center, style: Theme.of(context).textTheme.headlineMedium),
              const SizedBox(height: 20),
              VideoPlaybackView(filePath: _recordedPath!),
              const SizedBox(height: 24),
              BigButton(
                label: FaStrings.videoOk,
                icon: Icons.check_circle_rounded,
                kind: BigButtonKind.success,
                onPressed: _accept,
              ),
              const SizedBox(height: 14),
              BigButton(
                label: FaStrings.reRecord,
                icon: Icons.replay_rounded,
                kind: BigButtonKind.secondary,
                onPressed: _reRecord,
              ),
            ]),
          ),
        ),
      ),
    );
  }
}
