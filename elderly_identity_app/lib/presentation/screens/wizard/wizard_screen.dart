import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/entities/entities.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../steps/contact_step.dart';
import '../steps/documents_step.dart';
import '../steps/family_tree_step.dart';
import '../steps/review_step.dart';
import '../steps/video_step.dart';

/// Hosts the five-step wizard. The current step is part of the persisted
/// draft, so the user returns exactly where they left off.
class WizardScreen extends ConsumerWidget {
  const WizardScreen({super.key});

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final draft = ref.watch(draftControllerProvider);
    if (draft == null) {
      // Draft was submitted or wiped; nothing to show.
      return const Scaffold(body: CalmLoader());
    }
    final step = draft.currentStep;
    return PopScope(
      // The system back gesture behaves like «بازگشت به مرحله قبل».
      canPop: step == WizardStep.video,
      onPopInvokedWithResult: (didPop, _) {
        if (!didPop) goBack(context, ref);
      },
      child: Scaffold(
        body: SafeArea(
          child: Column(
            children: [
              StepHeader(step: step),
              Expanded(
                child: AnimatedSwitcher(
                  duration: const Duration(milliseconds: 250),
                  child: KeyedSubtree(
                    key: ValueKey(step),
                    child: switch (step) {
                      WizardStep.video => const VideoStep(),
                      WizardStep.documents => const DocumentsStep(),
                      WizardStep.contact => const ContactStep(),
                      WizardStep.familyTree => const FamilyTreeStep(),
                      WizardStep.review => const ReviewStep(),
                    },
                  ),
                ),
              ),
            ],
          ),
        ),
      ),
    );
  }
}

/// Moves to the previous step (data is kept), or leaves the wizard from
/// the first step.
void goBack(BuildContext context, WidgetRef ref) {
  final draft = ref.read(draftControllerProvider);
  if (draft == null || draft.currentStep == WizardStep.video) {
    Navigator.of(context).maybePop();
    return;
  }
  ref.read(draftControllerProvider.notifier).goTo(WizardStep.values[draft.currentStep.index - 1]);
}

void goNext(WidgetRef ref) {
  final draft = ref.read(draftControllerProvider);
  if (draft == null || draft.currentStep == WizardStep.review) return;
  ref.read(draftControllerProvider.notifier).goTo(WizardStep.values[draft.currentStep.index + 1]);
}

/// «مرحله ۲ از ۵: …» + segmented progress bar + «شنیدن راهنما».
class StepHeader extends StatelessWidget {
  const StepHeader({super.key, required this.step});

  final WizardStep step;

  @override
  Widget build(BuildContext context) {
    final title = Semantics(
      header: true,
      child: Text(FaStrings.stepProgress(step), style: Theme.of(context).textTheme.headlineSmall),
    );
    return Container(
      decoration: const BoxDecoration(
        color: AppColors.surface,
        border: Border(bottom: BorderSide(color: Color(0xFFCFC8B8), width: 1.5)),
      ),
      padding: EdgeInsets.fromLTRB(context.pagePadding, 14, context.pagePadding, 14),
      child: Column(
        crossAxisAlignment: CrossAxisAlignment.stretch,
        children: [
          if (context.isCompact) ...[
            title,
            const SizedBox(height: 10),
            Align(alignment: AlignmentDirectional.centerStart, child: ListenGuideButton(text: FaStrings.stepGuide(step))),
          ] else
            Row(children: [
              Expanded(child: title),
              const SizedBox(width: 16),
              ListenGuideButton(text: FaStrings.stepGuide(step)),
            ]),
          const SizedBox(height: 12),
          Row(
            children: [
              for (final s in WizardStep.values) ...[
                Expanded(
                  child: Container(
                    height: 12,
                    decoration: BoxDecoration(
                      color: s.index <= step.index ? AppColors.primary : const Color(0xFFD9D3C5),
                      borderRadius: BorderRadius.circular(6),
                    ),
                  ),
                ),
                if (s != WizardStep.values.last) const SizedBox(width: 8),
              ],
            ],
          ),
        ],
      ),
    );
  }
}

/// Bottom navigation used by every step: large «بازگشت به مرحله قبل» and a
/// primary action. When the step is incomplete the primary button stays
/// tappable and explains what is missing instead of silently doing nothing.
class WizardNavBar extends ConsumerWidget {
  const WizardNavBar({
    super.key,
    required this.onNext,
    this.onBack,
    this.nextLabel = FaStrings.continueText,
    this.nextIcon = Icons.arrow_forward_rounded,
    this.busy = false,
    this.nextKind = BigButtonKind.primary,
  });

  final VoidCallback? onNext;
  final VoidCallback? onBack;
  final String nextLabel;
  final IconData nextIcon;
  final bool busy;
  final BigButtonKind nextKind;

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final isFirst = ref.watch(draftControllerProvider)?.currentStep == WizardStep.video;
    final back = BigButton(
      label: isFirst ? FaStrings.backToHome : FaStrings.back,
      icon: Icons.arrow_back_rounded,
      kind: BigButtonKind.secondary,
      onPressed: onBack ?? () => goBack(context, ref),
    );
    final next = onNext == null
        ? const SizedBox.shrink()
        : BigButton(label: nextLabel, icon: nextIcon, kind: nextKind, busy: busy, onPressed: onNext);
    return Container(
      decoration: const BoxDecoration(
        color: AppColors.surface,
        border: Border(top: BorderSide(color: Color(0xFFCFC8B8), width: 1.5)),
      ),
      padding: EdgeInsets.fromLTRB(context.pagePadding, 14, context.pagePadding, 14),
      child: FormContainer(
        maxWidth: 900,
        child: context.isCompact
            ? Column(mainAxisSize: MainAxisSize.min, children: [next, const SizedBox(height: 12), back])
            : Row(children: [
                Expanded(child: back),
                const SizedBox(width: 20),
                Expanded(child: next),
              ]),
      ),
    );
  }
}

/// Shows a gentle message explaining why the user cannot continue yet.
void showGentleMessage(BuildContext context, String message) {
  ScaffoldMessenger.of(context)
    ..hideCurrentSnackBar()
    ..showSnackBar(SnackBar(
      content: Row(children: [
        const Icon(Icons.info_outline_rounded, color: Colors.white, size: 30),
        const SizedBox(width: 12),
        Expanded(child: Text(message)),
      ]),
      duration: const Duration(seconds: 5),
    ));
}
