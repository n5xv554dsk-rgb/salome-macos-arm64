import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../core/utils/jalali_formatter.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/services/family_tree_logic.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/family_tree_view.dart';
import '../../widgets/media_widgets.dart';
import '../wizard/wizard_screen.dart';

/// Presenter-only panel: browse dossiers saved on this iPad, start a new
/// demo, or wipe all demo data.
class DemoPanelScreen extends ConsumerWidget {
  const DemoPanelScreen({super.key});

  Future<void> _wipe(BuildContext context, WidgetRef ref) async {
    final ok = await showConfirmDialog(
      context,
      title: FaStrings.demoWipeTitle,
      body: FaStrings.demoWipeBody,
      confirmLabel: FaStrings.demoWipeConfirm,
      destructive: true,
      icon: Icons.delete_forever_rounded,
    );
    if (!ok) return;
    ref.read(draftControllerProvider.notifier).reset();
    await ref.read(demoDataRepositoryProvider).wipeAllDemoData();
    ref.invalidate(registrationsProvider);
    ref.invalidate(familyNodesProvider);
    if (context.mounted) {
      ScaffoldMessenger.of(context).showSnackBar(const SnackBar(content: Text(FaStrings.demoWiped)));
    }
  }

  Future<void> _newRegistration(BuildContext context, WidgetRef ref) async {
    await ref.read(draftControllerProvider.notifier).startNew();
    if (!context.mounted) return;
    Navigator.of(context).pushReplacement(MaterialPageRoute<void>(builder: (_) => const WizardScreen()));
  }

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final regs = ref.watch(registrationsProvider);
    final families = {for (final f in ref.watch(familiesProvider)) f.id: f};
    final actions = [
      BigButton(
        label: FaStrings.demoNewRegistration,
        icon: Icons.person_add_alt_1_rounded,
        onPressed: () => _newRegistration(context, ref),
      ),
      BigButton(
        label: FaStrings.demoWipe,
        icon: Icons.delete_forever_rounded,
        kind: BigButtonKind.danger,
        onPressed: () => _wipe(context, ref),
      ),
    ];
    return Scaffold(
      appBar: AppBar(title: const Text(FaStrings.demoTitle)),
      body: SafeArea(
        child: SingleChildScrollView(
          padding: EdgeInsets.all(context.pagePadding),
          child: FormContainer(
            maxWidth: 1100,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              const InfoBanner(text: FaStrings.demoSubtitle, icon: Icons.slideshow_rounded),
              const SizedBox(height: 20),
              if (context.isCompact)
                Column(children: [actions[0], const SizedBox(height: 12), actions[1]])
              else
                Row(children: [
                  Expanded(child: actions[0]),
                  const SizedBox(width: 16),
                  Expanded(child: actions[1]),
                ]),
              const SizedBox(height: 28),
              regs.when(
                loading: () => const CalmLoader(),
                error: (_, _) => const InfoBanner(text: FaStrings.genericError, kind: BannerKind.danger),
                data: (list) => list.isEmpty
                    ? const Padding(
                        padding: EdgeInsets.symmetric(vertical: 40),
                        child: Text(FaStrings.demoEmpty, textAlign: TextAlign.center, style: TextStyle(fontSize: 22)),
                      )
                    : Column(children: [
                        for (final r in list) ...[
                          _RegistrationTile(
                            registration: r,
                            familyName: families[r.familyId]?.surname ?? '',
                            onTap: () => Navigator.of(context).push(MaterialPageRoute<void>(
                              builder: (_) => RegistrationDetailScreen(registration: r),
                            )),
                          ),
                          const SizedBox(height: 12),
                        ],
                      ]),
              ),
            ]),
          ),
        ),
      ),
    );
  }
}

class _RegistrationTile extends StatelessWidget {
  const _RegistrationTile({required this.registration, required this.familyName, required this.onTap});

  final Registration registration;
  final String familyName;
  final VoidCallback onTap;

  @override
  Widget build(BuildContext context) => Material(
        color: AppColors.surface,
        shape: RoundedRectangleBorder(
          borderRadius: BorderRadius.circular(AppSizes.radius),
          side: const BorderSide(color: AppColors.border, width: 1.5),
        ),
        child: InkWell(
          onTap: onTap,
          borderRadius: BorderRadius.circular(AppSizes.radius),
          child: Padding(
            padding: const EdgeInsets.all(18),
            child: Row(children: [
              const CircleAvatar(
                radius: 30,
                backgroundColor: AppColors.primarySoft,
                child: Icon(Icons.person_rounded, size: 34, color: AppColors.primaryDark),
              ),
              const SizedBox(width: 16),
              Expanded(
                child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
                  Text(registration.fullName, style: const TextStyle(fontSize: 23, fontWeight: FontWeight.w800)),
                  Text(
                    '${FaStrings.trackingCode}: ${DigitNormalizer.toPersian(registration.trackingCode)}  •  ${FaStrings.familyTitle(familyName)}',
                    style: const TextStyle(fontSize: 18),
                  ),
                  Text(FaStrings.submittedOn(JalaliFormatter.dateTime(registration.submittedAt)),
                      style: const TextStyle(fontSize: 17, color: AppColors.inkSoft)),
                ]),
              ),
              const Icon(Icons.arrow_forward_ios_rounded, color: AppColors.primary),
            ]),
          ),
        ),
      );
}

/// Full dossier: video playback, full-size documents and tree position.
class RegistrationDetailScreen extends ConsumerWidget {
  const RegistrationDetailScreen({super.key, required this.registration});

  final Registration registration;

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final r = registration;
    final nodes = ref.watch(familyNodesProvider).value ?? const <FamilyNode>[];
    final family = ref.watch(familiesProvider).where((f) => f.id == r.familyId).firstOrNull;
    final hasNode = nodes.any((n) => n.id == r.userNodeId);

    Widget line(String label, String value) => Padding(
          padding: const EdgeInsets.symmetric(vertical: 5),
          child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
            SizedBox(width: 190, child: Text(label, style: const TextStyle(fontSize: 19, color: AppColors.inkSoft))),
            Expanded(child: Text(value, style: const TextStyle(fontSize: 21, fontWeight: FontWeight.w700))),
          ]),
        );

    final info = SectionCard(
      title: r.fullName,
      icon: Icons.person_rounded,
      child: Column(children: [
        line(FaStrings.trackingCode, DigitNormalizer.toPersian(r.trackingCode)),
        line(FaStrings.submittedOn(''), JalaliFormatter.dateTime(r.submittedAt)),
        line(FaStrings.addressLabel, DigitNormalizer.toPersian(r.contact.address)),
        line(FaStrings.postalCodeLabel, PersianDigitsFormatter.format(r.contact.postalCode, const [5, 5])),
        line(FaStrings.landlineLabel, DigitNormalizer.toPersian(r.contact.landline)),
        line(FaStrings.mobileLabel, DigitNormalizer.toPersian(r.contact.mobile)),
      ]),
    );

    final video = SectionCard(
      title: FaStrings.sectionVideo,
      icon: Icons.videocam_outlined,
      child: r.video == null
          ? const Text(FaStrings.notCompleted)
          : Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              VideoPlaybackView(filePath: r.video!.filePath, autoPlay: false, maxHeight: 420),
              const SizedBox(height: 10),
              Text(r.video!.scriptText, style: const TextStyle(fontSize: 19, color: AppColors.inkSoft)),
            ]),
    );

    final docs = SectionCard(
      title: FaStrings.sectionDocuments,
      icon: Icons.badge_outlined,
      child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
        const Text(FaStrings.openFullSize, style: TextStyle(fontSize: 18, color: AppColors.inkSoft)),
        const SizedBox(height: 10),
        LayoutBuilder(builder: (context, c) {
          final cols = c.maxWidth > 560 ? 3 : 2;
          final w = (c.maxWidth - (cols - 1) * 12) / cols;
          return Wrap(spacing: 12, runSpacing: 12, children: [
            for (final e in r.documents.entries)
              SizedBox(
                width: w,
                child: Column(children: [
                  FileThumbnail(
                    path: e.value.filePath,
                    height: 150,
                    onTap: () => showFullImage(context, e.value.filePath, FaStrings.documentTitle(e.key)),
                  ),
                  const SizedBox(height: 6),
                  Text(FaStrings.documentTitle(e.key), textAlign: TextAlign.center, style: const TextStyle(fontSize: 17)),
                ]),
              ),
          ]);
        }),
      ]),
    );

    final tree = SectionCard(
      title: FaStrings.positionInTree,
      icon: Icons.account_tree_outlined,
      child: family == null || !hasNode
          ? const Text(FaStrings.notCompleted)
          : FamilyTreeView(
              preview: FamilyTreeLogic.buildPreview(family: family, nodes: nodes, highlightNodeId: r.userNodeId),
            ),
    );

    return Scaffold(
      appBar: AppBar(title: const Text(FaStrings.demoDetails)),
      body: SafeArea(
        child: SingleChildScrollView(
          padding: EdgeInsets.all(context.pagePadding),
          child: FormContainer(
            maxWidth: 1200,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              SideBySide(
                primaryFlex: 1,
                secondaryFlex: 1,
                primary: Column(children: [info, const SizedBox(height: 20), docs]),
                secondary: video,
              ),
              const SizedBox(height: 20),
              tree,
            ]),
          ),
        ),
      ),
    );
  }
}
