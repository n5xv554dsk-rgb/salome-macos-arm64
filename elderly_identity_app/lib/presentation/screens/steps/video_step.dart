import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../core/utils/jalali_formatter.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/validators/validators.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/media_widgets.dart';
import '../capture/video_record_screen.dart';
import '../wizard/wizard_screen.dart';

/// Step 1 — preparation screen. Recording never starts by itself: the user
/// types their name, reads the tips, then taps «شروع ضبط ویدیو».
class VideoStep extends ConsumerStatefulWidget {
  const VideoStep({super.key});

  @override
  ConsumerState<VideoStep> createState() => _VideoStepState();
}

class _VideoStepState extends ConsumerState<VideoStep> {
  late final TextEditingController _name;
  bool _showErrors = false;
  bool _saving = false;

  @override
  void initState() {
    super.initState();
    _name = TextEditingController(text: ref.read(draftControllerProvider)?.fullName ?? '');
  }

  @override
  void dispose() {
    _name.dispose();
    super.dispose();
  }

  String get _script => FaStrings.verificationScript(_name.text, JalaliFormatter.long(DateTime.now()));

  Future<void> _record() async {
    final nameCheck = Validators.fullName(_name.text);
    if (!nameCheck.isValid) {
      setState(() => _showErrors = true);
      showGentleMessage(context, FaStrings.validation(nameCheck.error!));
      return;
    }
    ref.read(draftControllerProvider.notifier).setFullName(nameCheck.normalized!);
    final script = _script;
    final result = await Navigator.of(context).push<VideoRecordResult>(
      MaterialPageRoute(fullscreenDialog: true, builder: (_) => VideoRecordScreen(script: script)),
    );
    if (result == null || !mounted) return;

    setState(() => _saving = true);
    try {
      final draft = ref.read(draftControllerProvider)!;
      final path = await ref
          .read(mediaRepositoryProvider)
          .importFile(result.tempPath, draftId: draft.id, name: 'verification_video');
      await ref.read(draftControllerProvider.notifier).setVideo(VideoVerification(
            filePath: path,
            scriptText: script,
            recordedAt: DateTime.now(),
            durationSeconds: result.durationSeconds,
          ));
      if (mounted) goNext(ref);
    } on Object {
      if (mounted) showGentleMessage(context, FaStrings.genericError);
    } finally {
      if (mounted) setState(() => _saving = false);
    }
  }

  void _next() {
    final draft = ref.read(draftControllerProvider);
    final nameCheck = Validators.fullName(_name.text);
    if (!nameCheck.isValid) {
      setState(() => _showErrors = true);
      showGentleMessage(context, FaStrings.validation(nameCheck.error!));
      return;
    }
    if (draft?.video == null) {
      showGentleMessage(context, FaStrings.videoRequired);
      return;
    }
    goNext(ref);
  }

  @override
  Widget build(BuildContext context) {
    final video = ref.watch(draftControllerProvider)?.video;
    final nameCheck = Validators.fullName(_name.text);

    final form = Column(
      crossAxisAlignment: CrossAxisAlignment.stretch,
      children: [
        const FieldLabel(FaStrings.fullNameLabel, icon: Icons.badge_outlined),
        TextField(
          controller: _name,
          style: const TextStyle(fontSize: 26, fontWeight: FontWeight.w700),
          textInputAction: TextInputAction.done,
          autocorrect: false,
          decoration: InputDecoration(
            hintText: FaStrings.fullNameHint,
            errorText: _showErrors && !nameCheck.isValid ? FaStrings.validation(nameCheck.error!) : null,
          ),
          onChanged: (v) {
            ref.read(draftControllerProvider.notifier).setFullName(v.trim());
            setState(() {});
          },
        ),
        const SizedBox(height: 24),
        SectionCard(
          title: FaStrings.scriptPreviewTitle,
          icon: Icons.record_voice_over_outlined,
          child: Container(
            padding: const EdgeInsets.all(20),
            decoration: BoxDecoration(
              color: AppColors.teleprompterBg,
              borderRadius: BorderRadius.circular(16),
            ),
            child: Text(
              _script,
              style: const TextStyle(color: AppColors.teleprompterInk, fontSize: 26, height: 1.9, fontWeight: FontWeight.w700),
            ),
          ),
        ),
        const SizedBox(height: 24),
        if (video == null)
          BigButton(
            label: FaStrings.startRecording,
            icon: Icons.videocam_rounded,
            busy: _saving,
            kind: BigButtonKind.success,
            onPressed: _record,
          )
        else
          SectionCard(
            title: FaStrings.videoRecordedTitle,
            icon: Icons.check_circle_rounded,
            highlight: true,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              const Text(FaStrings.videoRecordedBody),
              const SizedBox(height: 16),
              BigButton(
                label: FaStrings.watchVideo,
                icon: Icons.play_circle_outline_rounded,
                kind: BigButtonKind.secondary,
                onPressed: () => showVideoDialog(context, video.filePath),
              ),
              const SizedBox(height: 12),
              BigButton(
                label: FaStrings.reRecord,
                icon: Icons.replay_rounded,
                kind: BigButtonKind.secondary,
                busy: _saving,
                onPressed: _record,
              ),
            ]),
          ),
      ],
    );

    final tips = SectionCard(
      title: FaStrings.videoPrepTitle,
      icon: Icons.tips_and_updates_outlined,
      child: Column(
        crossAxisAlignment: CrossAxisAlignment.stretch,
        children: [
          for (final tip in FaStrings.videoPrepTips)
            Padding(
              padding: const EdgeInsets.symmetric(vertical: 8),
              child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
                const Icon(Icons.check_circle_outline_rounded, color: AppColors.success, size: 30),
                const SizedBox(width: 12),
                Expanded(child: Text(tip)),
              ]),
            ),
        ],
      ),
    );

    return Column(
      children: [
        Expanded(
          child: SingleChildScrollView(
            padding: EdgeInsets.all(context.pagePadding),
            child: FormContainer(
              maxWidth: context.isWide ? 1200 : AppSizes.maxFormWidth,
              child: SideBySide(primary: form, secondary: tips, stackSecondaryFirst: true),
            ),
          ),
        ),
        WizardNavBar(onNext: _next),
      ],
    );
  }
}
