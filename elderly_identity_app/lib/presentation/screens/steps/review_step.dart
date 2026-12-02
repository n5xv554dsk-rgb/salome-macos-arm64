import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../core/utils/jalali_formatter.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../../domain/validators/validators.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/family_tree_view.dart';
import '../../widgets/media_widgets.dart';
import '../success/success_screen.dart';
import '../wizard/wizard_screen.dart';
import 'family_tree_step.dart';

/// Step 5 — calm summary with «ویرایش» next to every section.
class ReviewStep extends ConsumerStatefulWidget {
  const ReviewStep({super.key});

  @override
  ConsumerState<ReviewStep> createState() => _ReviewStepState();
}

class _ReviewStepState extends ConsumerState<ReviewStep> {
  bool _submitting = false;

  bool _isComplete(RegistrationDraft d) =>
      Validators.fullName(d.fullName).isValid &&
      d.video != null &&
      d.requiredDocumentsComplete &&
      Validators.address(d.contact.address).isValid &&
      Validators.postalCode(d.contact.postalCode).isValid &&
      Validators.landline(d.contact.landline).isValid &&
      Validators.mobile(d.contact.mobile).isValid &&
      d.contact.mobileVerified &&
      d.lineage.isComplete;

  Future<void> _submit() async {
    final draft = ref.read(draftControllerProvider)!;
    if (!_isComplete(draft)) {
      showGentleMessage(context, FaStrings.reviewIncomplete);
      return;
    }
    final ok = await showConfirmDialog(
      context,
      title: FaStrings.submitConfirmTitle,
      body: FaStrings.submitConfirmBody,
      confirmLabel: FaStrings.submitConfirmYes,
      icon: Icons.task_alt_rounded,
    );
    if (!ok || !mounted) return;
    setState(() => _submitting = true);
    try {
      final registration = await ref.read(draftControllerProvider.notifier).submit();
      if (!mounted) return;
      await Navigator.of(context).pushReplacement(
        MaterialPageRoute<void>(builder: (_) => SuccessScreen(registration: registration)),
      );
    } on Object {
      if (mounted) {
        setState(() => _submitting = false);
        showGentleMessage(context, FaStrings.genericError);
      }
    }
  }

  @override
  Widget build(BuildContext context) {
    final d = ref.watch(draftControllerProvider)!;
    final ctrl = ref.read(draftControllerProvider.notifier);
    final nodes = ref.watch(familyNodesProvider).value ?? const <FamilyNode>[];

    Widget editButton(WizardStep step) => BigButton(
          expand: false,
          kind: BigButtonKind.secondary,
          icon: Icons.edit_rounded,
          label: FaStrings.edit,
          onPressed: () => ctrl.goTo(step),
        );

    Widget row(String label, String value, {bool ok = true}) => Padding(
          padding: const EdgeInsets.symmetric(vertical: 6),
          child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
            Icon(ok ? Icons.check_circle_rounded : Icons.error_outline_rounded,
                color: ok ? AppColors.success : AppColors.danger, size: 28),
            const SizedBox(width: 10),
            SizedBox(width: 170, child: Text(label, style: const TextStyle(fontSize: 19, color: AppColors.inkSoft))),
            Expanded(
              child: Text(ok ? value : FaStrings.notCompleted,
                  style: const TextStyle(fontSize: 21, fontWeight: FontWeight.w700)),
            ),
          ]),
        );

    final videoCard = SectionCard(
      title: FaStrings.sectionVideo,
      icon: Icons.videocam_outlined,
      trailing: editButton(WizardStep.video),
      child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
        row(FaStrings.fullNameLabel, d.fullName, ok: Validators.fullName(d.fullName).isValid),
        if (d.video != null) ...[
          const SizedBox(height: 8),
          VideoThumbnail(filePath: d.video!.filePath),
          const SizedBox(height: 6),
          Text(FaStrings.recordedOn(JalaliFormatter.dateTime(d.video!.recordedAt)), textAlign: TextAlign.center),
        ] else
          row(FaStrings.sectionVideo, '', ok: false),
      ]),
    );

    final docsCard = SectionCard(
      title: FaStrings.sectionDocuments,
      icon: Icons.badge_outlined,
      trailing: editButton(WizardStep.documents),
      child: LayoutBuilder(builder: (context, c) {
        final cols = c.maxWidth > 560 ? 3 : 2;
        final w = (c.maxWidth - (cols - 1) * 12) / cols;
        return Wrap(spacing: 12, runSpacing: 12, children: [
          for (final t in DocumentType.values)
            if (t.isRequired || d.documents.containsKey(t))
              SizedBox(
                width: w,
                child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
                  d.documents[t] == null
                      ? Container(
                          height: 120,
                          alignment: Alignment.center,
                          decoration: BoxDecoration(
                            color: AppColors.dangerSoft,
                            borderRadius: BorderRadius.circular(14),
                            border: Border.all(color: AppColors.danger, width: 2),
                          ),
                          child: const Text(FaStrings.notCompleted, style: TextStyle(color: AppColors.danger, fontSize: 18)),
                        )
                      : FileThumbnail(
                          path: d.documents[t]!.filePath,
                          height: 120,
                          onTap: () => showFullImage(context, d.documents[t]!.filePath, FaStrings.documentTitle(t)),
                        ),
                  const SizedBox(height: 6),
                  Text(FaStrings.documentTitle(t), textAlign: TextAlign.center, style: const TextStyle(fontSize: 17)),
                ]),
              ),
        ]);
      }),
    );

    final c = d.contact;
    final contactCard = SectionCard(
      title: FaStrings.sectionContact,
      icon: Icons.home_outlined,
      trailing: editButton(WizardStep.contact),
      child: Column(children: [
        row(FaStrings.addressLabel, DigitNormalizer.toPersian(c.address), ok: Validators.address(c.address).isValid),
        row(FaStrings.postalCodeLabel, PersianDigitsFormatter.format(c.postalCode, const [5, 5]),
            ok: Validators.postalCode(c.postalCode).isValid),
        row(FaStrings.landlineLabel, DigitNormalizer.toPersian(c.landline), ok: Validators.landline(c.landline).isValid),
        row(
          FaStrings.mobileLabel,
          '${DigitNormalizer.toPersian(c.mobile)}  (${FaStrings.mobileVerified})',
          ok: Validators.mobile(c.mobile).isValid && c.mobileVerified,
        ),
      ]),
    );

    final familyCard = SectionCard(
      title: FaStrings.sectionFamily,
      icon: Icons.account_tree_outlined,
      trailing: editButton(WizardStep.familyTree),
      child: d.lineage.isComplete && nodes.isNotEmpty
          ? FamilyTreeView(preview: buildSelectionPreview(ref, nodes))
          : row(FaStrings.sectionFamily, '', ok: false),
    );

    return Column(children: [
      Expanded(
        child: SingleChildScrollView(
          padding: EdgeInsets.all(context.pagePadding),
          child: FormContainer(
            maxWidth: context.isWide ? 1200 : AppSizes.maxFormWidth,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              Text(FaStrings.reviewIntro, style: Theme.of(context).textTheme.titleMedium),
              const SizedBox(height: 16),
              SideBySide(
                primaryFlex: 1,
                secondaryFlex: 1,
                primary: Column(children: [videoCard, const SizedBox(height: 20), contactCard]),
                secondary: docsCard,
              ),
              const SizedBox(height: 20),
              familyCard,
            ]),
          ),
        ),
      ),
      WizardNavBar(
        onNext: _submit,
        busy: _submitting,
        nextLabel: _submitting ? FaStrings.submitting : FaStrings.submitFinal,
        nextIcon: Icons.task_alt_rounded,
        nextKind: BigButtonKind.success,
      ),
    ]);
  }
}
