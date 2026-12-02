import 'dart:io';

import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:image_picker/image_picker.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/platform/permission_service.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/media_widgets.dart';
import '../capture/document_capture_screens.dart';
import '../wizard/wizard_screen.dart';

/// Step 2 — one document per sub-screen (one task per screen).
class DocumentsStep extends ConsumerStatefulWidget {
  const DocumentsStep({super.key});

  @override
  ConsumerState<DocumentsStep> createState() => _DocumentsStepState();
}

class _DocumentsStepState extends ConsumerState<DocumentsStep> {
  static const _types = DocumentType.values;
  late int _index;
  bool _busy = false;

  @override
  void initState() {
    super.initState();
    final docs = ref.read(draftControllerProvider)?.documents ?? const {};
    final firstMissing = _types.indexWhere((t) => t.isRequired && !docs.containsKey(t));
    _index = firstMissing < 0 ? 0 : firstMissing;
  }

  DocumentType get _type => _types[_index];

  Future<void> _acquire(MediaSource source) async {
    if (_busy) return;
    while (true) {
      if (!mounted) return;
      String? temp;
      if (source == MediaSource.camera) {
        temp = await Navigator.of(context).push<String>(
          MaterialPageRoute(fullscreenDialog: true, builder: (_) => DocumentCameraScreen(type: _type)),
        );
      } else {
        try {
          final picked = await ImagePicker().pickImage(
            source: ImageSource.gallery,
            imageQuality: 92,
            maxWidth: 3200,
            // Avoids the full Photos-library permission on iOS (PHPicker).
            requestFullMetadata: false,
          );
          temp = picked?.path;
        } on Object {
          if (mounted) showGentleMessage(context, FaStrings.permissionWhy(PermissionKind.photos));
          return;
        }
      }
      if (temp == null || !mounted) return;

      final legible = await Navigator.of(context).push<bool>(
        MaterialPageRoute(builder: (_) => LegibilityCheckScreen(imagePath: temp!, type: _type)),
      );
      if (legible == true) {
        await _save(temp, source);
        return;
      }
      // «خیر، انتخاب مجدد»: discard and immediately offer the same source again.
      try {
        await File(temp).delete();
      } on Object {
        // ignore
      }
    }
  }

  Future<void> _save(String temp, MediaSource source) async {
    setState(() => _busy = true);
    try {
      final draft = ref.read(draftControllerProvider)!;
      final path = await ref.read(mediaRepositoryProvider).importFile(temp, draftId: draft.id, name: _type.name);
      await ref.read(draftControllerProvider.notifier).setDocument(
            CapturedDocument(type: _type, filePath: path, capturedAt: DateTime.now(), source: source),
          );
    } on Object {
      if (mounted) showGentleMessage(context, FaStrings.genericError);
    } finally {
      if (mounted) setState(() => _busy = false);
    }
  }

  void _next() {
    final draft = ref.read(draftControllerProvider)!;
    if (_type.isRequired && !draft.documents.containsKey(_type)) {
      showGentleMessage(context, FaStrings.docsRequiredMissing);
      return;
    }
    if (_index < _types.length - 1) {
      setState(() => _index++);
      return;
    }
    if (!draft.requiredDocumentsComplete) {
      setState(() => _index = _types.indexWhere((t) => t.isRequired && !draft.documents.containsKey(t)));
      showGentleMessage(context, FaStrings.docsRequiredMissing);
      return;
    }
    goNext(ref);
  }

  void _back() {
    if (_index > 0) {
      setState(() => _index--);
    } else {
      goBack(context, ref);
    }
  }

  @override
  Widget build(BuildContext context) {
    final docs = ref.watch(draftControllerProvider)?.documents ?? const {};
    final current = docs[_type];
    final requiredCount = _types.where((t) => t.isRequired).length;
    final doneCount = _types.where((t) => t.isRequired && docs.containsKey(t)).length;

    final overview = Wrap(
      spacing: 10,
      runSpacing: 10,
      children: [
        for (var i = 0; i < _types.length; i++)
          ChoiceChip(
            selected: i == _index,
            showCheckmark: false,
            labelPadding: const EdgeInsets.symmetric(horizontal: 6, vertical: 4),
            avatar: Icon(
              docs.containsKey(_types[i]) ? Icons.check_circle_rounded : Icons.radio_button_unchecked,
              color: docs.containsKey(_types[i]) ? AppColors.success : AppColors.inkSoft,
              size: 26,
            ),
            label: Text(
              '${DigitNormalizer.persianNumber(i + 1)}. ${FaStrings.documentTitle(_types[i])}',
              style: const TextStyle(fontSize: 18, fontWeight: FontWeight.w600),
            ),
            onSelected: (_) => setState(() => _index = i),
          ),
      ],
    );

    final schematic = SectionCard(
      child: Column(children: [
        SizedBox(height: 220, child: _DocumentSchematic(type: _type)),
        const SizedBox(height: 12),
        Text(FaStrings.docsIntro, textAlign: TextAlign.center, style: Theme.of(context).textTheme.bodyMedium),
      ]),
    );

    final card = SectionCard(
      highlight: true,
      title: FaStrings.documentTitle(_type),
      icon: _type.index >= DocumentType.nationalCardFront.index ? Icons.credit_card_rounded : Icons.menu_book_rounded,
      trailing: _Badge(required: _type.isRequired),
      child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
        Text(FaStrings.documentSubtitle(_type), style: Theme.of(context).textTheme.bodyLarge),
        const SizedBox(height: 16),
        if (current != null) ...[
          FileThumbnail(
            path: current.filePath,
            height: 240,
            onTap: () => showFullImage(context, current.filePath, FaStrings.documentTitle(_type)),
          ),
          const SizedBox(height: 12),
          const InfoBanner(text: FaStrings.docCaptured, kind: BannerKind.success),
        ] else
          const InfoBanner(text: FaStrings.docNotCaptured, kind: BannerKind.info, icon: Icons.photo_camera_outlined),
        const SizedBox(height: 20),
        if (_busy)
          const CalmLoader(text: FaStrings.savingPhoto)
        else ...[
          BigButton(
            label: current == null ? FaStrings.takePhoto : '${FaStrings.changePhoto} — ${FaStrings.takePhoto}',
            icon: Icons.photo_camera_rounded,
            kind: current == null ? BigButtonKind.primary : BigButtonKind.secondary,
            onPressed: () => _acquire(MediaSource.camera),
          ),
          const SizedBox(height: 14),
          BigButton(
            label: FaStrings.pickFromGallery,
            icon: Icons.photo_library_rounded,
            kind: BigButtonKind.secondary,
            onPressed: () => _acquire(MediaSource.gallery),
          ),
        ],
      ]),
    );

    return Column(children: [
      Expanded(
        child: SingleChildScrollView(
          padding: EdgeInsets.all(context.pagePadding),
          child: FormContainer(
            maxWidth: context.isWide ? 1200 : AppSizes.maxFormWidth,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              Text(FaStrings.docsProgress(doneCount, requiredCount), style: Theme.of(context).textTheme.titleMedium),
              const SizedBox(height: 12),
              overview,
              const SizedBox(height: 24),
              SideBySide(primary: card, secondary: schematic, stackSecondaryFirst: false),
            ]),
          ),
        ),
      ),
      WizardNavBar(onNext: _next, onBack: _back),
    ]);
  }
}

class _Badge extends StatelessWidget {
  const _Badge({required this.required});
  final bool required;

  @override
  Widget build(BuildContext context) => Container(
        padding: const EdgeInsets.symmetric(horizontal: 12, vertical: 4),
        decoration: BoxDecoration(
          color: required ? AppColors.primarySoft : AppColors.surfaceMuted,
          borderRadius: BorderRadius.circular(20),
        ),
        child: Text(required ? FaStrings.required : FaStrings.optional,
            style: const TextStyle(fontSize: 17, fontWeight: FontWeight.w700)),
      );
}

/// Simple schematic of the requested document so the user recognises which
/// page to photograph.
class _DocumentSchematic extends StatelessWidget {
  const _DocumentSchematic({required this.type});
  final DocumentType type;

  @override
  Widget build(BuildContext context) => CustomPaint(painter: _SchematicPainter(type), size: Size.infinite);
}

class _SchematicPainter extends CustomPainter {
  _SchematicPainter(this.type);
  final DocumentType type;

  @override
  void paint(Canvas canvas, Size size) {
    final ratio = type.frameAspectRatio;
    var h = size.height * 0.92;
    var w = h * ratio;
    if (w > size.width * 0.9) {
      w = size.width * 0.9;
      h = w / ratio;
    }
    final rect = Rect.fromCenter(center: size.center(Offset.zero), width: w, height: h);
    final border = Paint()
      ..style = PaintingStyle.stroke
      ..strokeWidth = 3
      ..color = AppColors.primary;
    final fill = Paint()..color = const Color(0xFFF3EEDD);
    final line = Paint()
      ..strokeWidth = 4
      ..strokeCap = StrokeCap.round
      ..color = const Color(0xFF9A9384);
    final accent = Paint()..color = AppColors.primarySoft;

    canvas.drawRRect(RRect.fromRectAndRadius(rect, const Radius.circular(12)), fill);
    canvas.drawRRect(RRect.fromRectAndRadius(rect, const Radius.circular(12)), border);

    final isCard = type == DocumentType.nationalCardFront || type == DocumentType.nationalCardBack;
    if (isCard) {
      if (type == DocumentType.nationalCardFront) {
        // Photo box on the right (RTL card layout) + text lines.
        final photo = Rect.fromLTWH(rect.right - w * 0.3, rect.top + h * 0.2, w * 0.22, h * 0.6);
        canvas.drawRRect(RRect.fromRectAndRadius(photo, const Radius.circular(8)), accent);
        canvas.drawCircle(photo.center.translate(0, -photo.height * 0.12), photo.width * 0.22, line);
        for (var i = 0; i < 4; i++) {
          final y = rect.top + h * (0.28 + i * 0.16);
          canvas.drawLine(Offset(rect.left + w * 0.08, y), Offset(rect.right - w * 0.36, y), line);
        }
      } else {
        // Barcode-like stripes on the back side.
        for (var i = 0; i < 22; i++) {
          final x = rect.left + w * 0.1 + i * (w * 0.8 / 22);
          canvas.drawLine(Offset(x, rect.top + h * 0.55), Offset(x, rect.top + h * 0.82), line);
        }
        canvas.drawLine(Offset(rect.left + w * 0.1, rect.top + h * 0.3), Offset(rect.right - w * 0.1, rect.top + h * 0.3), line);
      }
    } else {
      // Booklet page: header band, page number badge, text lines.
      canvas.drawRect(Rect.fromLTWH(rect.left, rect.top, w, h * 0.14), accent);
      final page = switch (type) {
        DocumentType.birthCertificateFirstPage => '۱',
        DocumentType.birthCertificateSecondPage => '۲',
        _ => '…',
      };
      final tp = TextPainter(
        text: TextSpan(
          text: page,
          style: const TextStyle(fontFamily: AppTheme.fontFamily, fontSize: 30, fontWeight: FontWeight.w800, color: AppColors.primaryDark),
        ),
        textDirection: TextDirection.rtl,
      )..layout();
      tp.paint(canvas, Offset(rect.center.dx - tp.width / 2, rect.top + h * 0.07 - tp.height / 2));
      for (var i = 0; i < 6; i++) {
        final y = rect.top + h * (0.26 + i * 0.12);
        final shorten = i.isOdd ? w * 0.25 : 0.0;
        canvas.drawLine(Offset(rect.left + w * 0.12 + shorten, y), Offset(rect.right - w * 0.12, y), line);
      }
    }
  }

  @override
  bool shouldRepaint(_SchematicPainter old) => old.type != type;
}
