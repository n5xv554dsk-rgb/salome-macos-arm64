import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../core/utils/jalali_formatter.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../demo/demo_panel_screen.dart';
import '../wizard/wizard_screen.dart';

class WelcomeScreen extends ConsumerWidget {
  const WelcomeScreen({super.key});

  Future<void> _openWizard(BuildContext context) =>
      Navigator.of(context).push(MaterialPageRoute<void>(builder: (_) => const WizardScreen()));

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final draft = ref.watch(draftControllerProvider);
    final hasDraft = draft != null && draft.hasAnyInput;
    final controller = ref.read(draftControllerProvider.notifier);

    return Scaffold(
      body: SafeArea(
        child: Column(
          children: [
            // Subtle, clearly separated presenter entry in the top corner.
            Padding(
              padding: EdgeInsets.symmetric(horizontal: context.pagePadding, vertical: 8),
              child: Row(
                mainAxisAlignment: MainAxisAlignment.spaceBetween,
                children: [
                  Flexible(
                    child: Text(JalaliFormatter.withWeekday(DateTime.now()),
                        style: Theme.of(context).textTheme.bodySmall?.copyWith(color: AppColors.inkSoft)),
                  ),
                  const SizedBox(width: 12),
                  Flexible(
                    child: TextButton.icon(
                    style: TextButton.styleFrom(
                      foregroundColor: AppColors.inkSoft,
                      textStyle: const TextStyle(fontFamily: AppTheme.fontFamily, fontSize: 17),
                      shape: RoundedRectangleBorder(
                        borderRadius: BorderRadius.circular(12),
                        side: const BorderSide(color: Color(0xFFCFC8B8)),
                      ),
                    ),
                    icon: const Icon(Icons.folder_shared_outlined, size: 24),
                    label: const Text(FaStrings.demoPanelButton),
                    onPressed: () => Navigator.of(context)
                        .push(MaterialPageRoute<void>(builder: (_) => const DemoPanelScreen())),
                    ),
                  ),
                ],
              ),
            ),
            Expanded(
              child: SingleChildScrollView(
                padding: EdgeInsets.all(context.pagePadding),
                child: FormContainer(
                  child: Column(
                    crossAxisAlignment: CrossAxisAlignment.stretch,
                    children: [
                      const SizedBox(height: 12),
                      const Icon(Icons.family_restroom_rounded, size: 96, color: AppColors.primary),
                      const SizedBox(height: 12),
                      Text(FaStrings.welcomeTitle,
                          textAlign: TextAlign.center, style: Theme.of(context).textTheme.displaySmall),
                      const SizedBox(height: 8),
                      Text(FaStrings.appTitle,
                          textAlign: TextAlign.center, style: Theme.of(context).textTheme.headlineSmall),
                      const SizedBox(height: 20),
                      Text(FaStrings.welcomeBody,
                          textAlign: TextAlign.center, style: Theme.of(context).textTheme.bodyLarge),
                      const SizedBox(height: 20),
                      const Center(child: ListenGuideButton(text: FaStrings.welcomeGuide)),
                      const SizedBox(height: 28),
                      SectionCard(
                        title: FaStrings.welcomeStepsTitle,
                        icon: Icons.format_list_numbered_rtl_rounded,
                        child: Column(
                          children: [
                            for (final step in WizardStep.values)
                              Padding(
                                padding: const EdgeInsets.symmetric(vertical: 6),
                                child: Row(children: [
                                  CircleAvatar(
                                    radius: 22,
                                    backgroundColor: AppColors.primarySoft,
                                    child: Text(DigitNormalizer.persianNumber(step.index + 1),
                                        style: const TextStyle(
                                            fontSize: 22, fontWeight: FontWeight.w800, color: AppColors.primaryDark)),
                                  ),
                                  const SizedBox(width: 16),
                                  Expanded(
                                      child: Text(FaStrings.stepTitle(step),
                                          style: Theme.of(context).textTheme.titleSmall)),
                                ]),
                              ),
                          ],
                        ),
                      ),
                      const SizedBox(height: 32),
                      if (hasDraft) ...[
                        BigButton(
                          label: FaStrings.continueDraft,
                          icon: Icons.play_arrow_rounded,
                          onPressed: () => _openWizard(context),
                        ),
                        const SizedBox(height: 16),
                        BigButton(
                          label: FaStrings.startNewInstead,
                          icon: Icons.restart_alt_rounded,
                          kind: BigButtonKind.secondary,
                          onPressed: () async {
                            final ok = await showConfirmDialog(
                              context,
                              title: FaStrings.startOverConfirmTitle,
                              body: FaStrings.startOverConfirmBody,
                              confirmLabel: FaStrings.startOverConfirmYes,
                              destructive: true,
                            );
                            if (!ok || !context.mounted) return;
                            await controller.startNew();
                            if (context.mounted) await _openWizard(context);
                          },
                        ),
                      ] else
                        BigButton(
                          label: FaStrings.startRegistration,
                          // Auto-mirrored: points left (forward) in RTL.
                          icon: Icons.arrow_forward_rounded,
                          onPressed: () async {
                            if (draft == null) await controller.startNew();
                            if (context.mounted) await _openWizard(context);
                          },
                        ),
                      const SizedBox(height: 16),
                      const Text(FaStrings.savedAutomatically, textAlign: TextAlign.center),
                    ],
                  ),
                ),
              ),
            ),
          ],
        ),
      ),
    );
  }
}
