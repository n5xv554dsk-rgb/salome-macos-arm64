import 'dart:io';

import 'package:material_ui/material_ui.dart';
import 'package:video_player/video_player.dart';

import '../../core/l10n/fa_strings.dart';
import '../../core/theme/app_theme.dart';
import '../../domain/validators/digit_normalizer.dart';
import 'elderly_widgets.dart';

/// Plays a locally stored video with one very large play/pause button.
class VideoPlaybackView extends StatefulWidget {
  const VideoPlaybackView({super.key, required this.filePath, this.autoPlay = true, this.maxHeight = 520});

  final String filePath;
  final bool autoPlay;
  final double maxHeight;

  @override
  State<VideoPlaybackView> createState() => _VideoPlaybackViewState();
}

class _VideoPlaybackViewState extends State<VideoPlaybackView> {
  VideoPlayerController? _controller;
  bool _failed = false;

  @override
  void initState() {
    super.initState();
    _init();
  }

  @override
  void didUpdateWidget(VideoPlaybackView old) {
    super.didUpdateWidget(old);
    if (old.filePath != widget.filePath) {
      _controller?.dispose();
      _controller = null;
      _init();
    }
  }

  Future<void> _init() async {
    final file = File(widget.filePath);
    if (!file.existsSync()) {
      setState(() => _failed = true);
      return;
    }
    final c = VideoPlayerController.file(file);
    _controller = c;
    try {
      await c.initialize();
      c.addListener(_onTick);
      if (widget.autoPlay) await c.play();
      if (mounted) setState(() {});
    } on Object {
      if (mounted) setState(() => _failed = true);
    }
  }

  void _onTick() {
    if (mounted) setState(() {});
  }

  @override
  void dispose() {
    _controller?.removeListener(_onTick);
    _controller?.dispose();
    super.dispose();
  }

  String _fmt(Duration d) =>
      DigitNormalizer.toPersian('${d.inMinutes.toString().padLeft(2, '0')}:${(d.inSeconds % 60).toString().padLeft(2, '0')}');

  @override
  Widget build(BuildContext context) {
    if (_failed) return const InfoBanner(text: FaStrings.genericError, kind: BannerKind.warning);
    final c = _controller;
    if (c == null || !c.value.isInitialized) {
      return SizedBox(height: 240, child: CalmLoader());
    }
    final playing = c.value.isPlaying;
    final ended = c.value.position >= c.value.duration && c.value.duration > Duration.zero;
    return Column(
      crossAxisAlignment: CrossAxisAlignment.stretch,
      children: [
        ConstrainedBox(
          constraints: BoxConstraints(maxHeight: widget.maxHeight),
          child: Center(
            child: ClipRRect(
              borderRadius: BorderRadius.circular(AppSizes.radius),
              child: AspectRatio(aspectRatio: c.value.aspectRatio, child: VideoPlayer(c)),
            ),
          ),
        ),
        const SizedBox(height: 12),
        Directionality(
          // Media timelines always run left-to-right.
          textDirection: TextDirection.ltr,
          child: VideoProgressIndicator(
            c,
            allowScrubbing: true,
            padding: const EdgeInsets.symmetric(vertical: 10),
            colors: const VideoProgressColors(playedColor: AppColors.primary, bufferedColor: Color(0xFFBBBBBB)),
          ),
        ),
        Text('${_fmt(c.value.position)} / ${_fmt(c.value.duration)}',
            textAlign: TextAlign.center, style: Theme.of(context).textTheme.bodyMedium),
        const SizedBox(height: 8),
        BigButton(
          kind: BigButtonKind.secondary,
          icon: playing ? Icons.pause_rounded : Icons.play_arrow_rounded,
          label: playing ? FaStrings.pause : FaStrings.play,
          onPressed: () async {
            if (playing) {
              await c.pause();
            } else {
              if (ended) await c.seekTo(Duration.zero);
              await c.play();
            }
          },
        ),
      ],
    );
  }
}

/// Shows a stored video in a large dialog.
Future<void> showVideoDialog(BuildContext context, String path) => showDialog<void>(
      context: context,
      builder: (context) => Dialog(
        insetPadding: const EdgeInsets.all(24),
        child: ConstrainedBox(
          constraints: const BoxConstraints(maxWidth: 900),
          child: SingleChildScrollView(
            padding: const EdgeInsets.all(24),
            child: Column(mainAxisSize: MainAxisSize.min, children: [
              VideoPlaybackView(filePath: path),
              const SizedBox(height: 12),
              BigButton(
                label: FaStrings.close,
                icon: Icons.close_rounded,
                kind: BigButtonKind.quiet,
                onPressed: () => Navigator.pop(context),
              ),
            ]),
          ),
        ),
      ),
    );

/// Full-screen zoomable image viewer.
Future<void> showFullImage(BuildContext context, String path, String title) => Navigator.of(context).push(
      MaterialPageRoute<void>(
        fullscreenDialog: true,
        builder: (context) => Scaffold(
          backgroundColor: Colors.black,
          appBar: AppBar(
            backgroundColor: Colors.black,
            foregroundColor: Colors.white,
            title: Text(title, style: const TextStyle(color: Colors.white)),
            leading: IconButton(
              iconSize: 36,
              tooltip: FaStrings.close,
              icon: const Icon(Icons.close_rounded),
              onPressed: () => Navigator.pop(context),
            ),
          ),
          body: InteractiveViewer(
            maxScale: 5,
            child: Center(child: Image.file(File(path), fit: BoxFit.contain)),
          ),
        ),
      ),
    );

/// Rounded thumbnail of a stored image file with a graceful placeholder.
class FileThumbnail extends StatelessWidget {
  const FileThumbnail({super.key, required this.path, this.height = 140, this.onTap});

  final String path;
  final double height;
  final VoidCallback? onTap;

  @override
  Widget build(BuildContext context) {
    final file = File(path);
    return InkWell(
      onTap: onTap,
      borderRadius: BorderRadius.circular(14),
      child: ClipRRect(
        borderRadius: BorderRadius.circular(14),
        child: Container(
          height: height,
          color: AppColors.surfaceMuted,
          child: file.existsSync()
              ? Image.file(file, fit: BoxFit.cover, width: double.infinity, cacheHeight: (height * 3).round())
              : const Center(child: Icon(Icons.image_not_supported_outlined, size: 40)),
        ),
      ),
    );
  }
}

/// Playable thumbnail: shows the first frame of a stored video with a large
/// play overlay; tapping opens the player dialog.
class VideoThumbnail extends StatefulWidget {
  const VideoThumbnail({super.key, required this.filePath, this.height = 200});

  final String filePath;
  final double height;

  @override
  State<VideoThumbnail> createState() => _VideoThumbnailState();
}

class _VideoThumbnailState extends State<VideoThumbnail> {
  VideoPlayerController? _c;

  @override
  void initState() {
    super.initState();
    final f = File(widget.filePath);
    if (f.existsSync()) {
      final c = VideoPlayerController.file(f);
      _c = c;
      c.initialize().then((_) {
        if (mounted) setState(() {});
      }).catchError((Object _) {});
    }
  }

  @override
  void dispose() {
    _c?.dispose();
    super.dispose();
  }

  @override
  Widget build(BuildContext context) {
    final c = _c;
    return Semantics(
      button: true,
      label: FaStrings.watchVideo,
      child: InkWell(
        borderRadius: BorderRadius.circular(16),
        onTap: () => showVideoDialog(context, widget.filePath),
        child: ClipRRect(
          borderRadius: BorderRadius.circular(16),
          child: Container(
            height: widget.height,
            color: Colors.black,
            child: Stack(fit: StackFit.expand, children: [
              if (c != null && c.value.isInitialized)
                FittedBox(
                  fit: BoxFit.cover,
                  clipBehavior: Clip.hardEdge,
                  child: SizedBox(width: c.value.size.width, height: c.value.size.height, child: VideoPlayer(c)),
                ),
              const Center(child: Icon(Icons.play_circle_fill_rounded, size: 84, color: Colors.white)),
            ]),
          ),
        ),
      ),
    );
  }
}
