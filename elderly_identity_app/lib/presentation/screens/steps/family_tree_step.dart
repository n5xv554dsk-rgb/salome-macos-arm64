import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/services/family_tree_logic.dart';
import '../../../domain/validators/validators.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../../widgets/family_tree_view.dart';
import '../wizard/wizard_screen.dart';

enum _Stage { family, grandfather, father, confirm, done }

_Stage _stageOf(LineageSelection s) {
  if (s.familyId == null) return _Stage.family;
  if (s.confirmed) return _Stage.done;
  if (s.hasFather) return _Stage.confirm;
  if (s.hasGrandfather) return _Stage.father;
  return _Stage.grandfather;
}

/// Builds the live preview for the current selection.
TreePreview buildSelectionPreview(WidgetRef ref, List<FamilyNode> nodes) {
  final draft = ref.watch(draftControllerProvider)!;
  final families = ref.watch(familiesProvider);
  final family = families.firstWhere((f) => f.id == draft.lineage.familyId);
  return FamilyTreeLogic.buildPreview(
    family: family,
    nodes: nodes,
    selection: draft.lineage,
    userName: draft.fullName,
    youLabel: FaStrings.you,
  );
}

/// Step 4 — guided selector (family → grandfather → father → attach) next
/// to a live tree diagram. No pinch-zoom required.
class FamilyTreeStep extends ConsumerStatefulWidget {
  const FamilyTreeStep({super.key});

  @override
  ConsumerState<FamilyTreeStep> createState() => _FamilyTreeStepState();
}

class _FamilyTreeStepState extends ConsumerState<FamilyTreeStep> {
  final _search = TextEditingController();

  @override
  void dispose() {
    _search.dispose();
    super.dispose();
  }

  DraftController get _ctrl => ref.read(draftControllerProvider.notifier);

  void _set(LineageSelection s) {
    _search.clear();
    _ctrl.setLineage(s);
  }

  void _back() {
    final s = ref.read(draftControllerProvider)!.lineage;
    if (s.familyId == null) {
      goBack(context, ref);
    } else {
      _set(s.back());
    }
  }

  void _next() {
    final s = ref.read(draftControllerProvider)!.lineage;
    if (!s.isComplete) {
      showGentleMessage(context, FaStrings.familyIncomplete);
      return;
    }
    goNext(ref);
  }

  Future<void> _notInList(LineageSelection s) async {
    final result = await showDialog<(String, String?)>(
      context: context,
      builder: (_) => _NotInListDialog(askGrandfather: s.grandfatherId == null),
    );
    if (result == null) return;
    _set(s.withPendingNames(father: result.$1, grandfather: result.$2));
  }

  @override
  Widget build(BuildContext context) {
    final draft = ref.watch(draftControllerProvider)!;
    final s = draft.lineage;
    final nodesAsync = ref.watch(familyNodesProvider);
    final families = ref.watch(familiesProvider);

    return Column(children: [
      Expanded(
        child: nodesAsync.when(
          loading: () => const CalmLoader(),
          error: (_, _) => const Center(child: InfoBanner(text: FaStrings.genericError, kind: BannerKind.danger)),
          data: (nodes) {
            final selector = _buildSelector(context, s, nodes, families);
            final hasFamily = s.familyId != null;
            final preview = hasFamily ? buildSelectionPreview(ref, nodes) : null;

            final treeCard = SectionCard(
              title: FaStrings.treePreviewTitle,
              icon: Icons.account_tree_outlined,
              child: preview == null
                  ? const Padding(
                      padding: EdgeInsets.symmetric(vertical: 40),
                      child: Text(FaStrings.treeEmpty, textAlign: TextAlign.center),
                    )
                  : FamilyTreeView(preview: preview),
            );

            if (context.isWide) {
              return Padding(
                padding: EdgeInsets.all(context.pagePadding),
                child: Row(crossAxisAlignment: CrossAxisAlignment.start, children: [
                  Expanded(flex: 4, child: SingleChildScrollView(child: selector)),
                  const SizedBox(width: 28),
                  Expanded(flex: 5, child: SingleChildScrollView(child: treeCard)),
                ]),
              );
            }
            return SingleChildScrollView(
              padding: EdgeInsets.all(context.pagePadding),
              child: FormContainer(
                child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
                  selector,
                  if (preview != null) ...[
                    const SizedBox(height: 20),
                    BigButton(
                      label: FaStrings.showFullTree,
                      icon: Icons.account_tree_rounded,
                      kind: BigButtonKind.secondary,
                      onPressed: () => Navigator.of(context).push(MaterialPageRoute<void>(
                        fullscreenDialog: true,
                        builder: (_) => _FullTreePage(preview: preview),
                      )),
                    ),
                  ],
                ]),
              ),
            );
          },
        ),
      ),
      WizardNavBar(onNext: _next, onBack: _back),
    ]);
  }

  Widget _buildSelector(BuildContext context, LineageSelection s, List<FamilyNode> nodes, List<FamilyRoot> families) {
    final byId = {for (final n in nodes) n.id: n};
    final family = s.familyId == null ? null : families.firstWhere((f) => f.id == s.familyId);
    final stage = _stageOf(s);
    final textTheme = Theme.of(context).textTheme;

    // Breadcrumb of what has been chosen so far.
    final crumbs = <Widget>[
      if (family != null) _Crumb(label: FaStrings.chosenFamily, value: FaStrings.familyTitle(family.surname)),
      if (s.grandfatherId != null)
        _Crumb(label: FaStrings.chosenGrandfather, value: byId[s.grandfatherId]?.name ?? ''),
      if (s.pendingGrandfatherName != null)
        _Crumb(label: FaStrings.chosenGrandfather, value: s.pendingGrandfatherName!, pending: true),
      if (s.fatherId != null) _Crumb(label: FaStrings.chosenFather, value: byId[s.fatherId]?.name ?? ''),
      if (s.pendingFatherName != null) _Crumb(label: FaStrings.chosenFather, value: s.pendingFatherName!, pending: true),
    ];

    Widget header(String title) => Padding(
          padding: const EdgeInsets.only(bottom: 16),
          child: Text(title, style: textTheme.headlineSmall),
        );

    switch (stage) {
      case _Stage.family:
        return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          header(FaStrings.chooseFamily),
          for (final f in families) ...[
            _ChoiceTile(
              title: FaStrings.familyTitle(f.surname),
              subtitle: FaStrings.membersCount(nodes.where((n) => n.familyId == f.id).length),
              icon: Icons.account_tree_rounded,
              large: true,
              onTap: () => _set(s.selectFamily(f.id)),
            ),
            const SizedBox(height: 14),
          ],
        ]);

      case _Stage.grandfather:
      case _Stage.father:
        final isGf = stage == _Stage.grandfather;
        final parentId = isGf ? null : s.grandfatherId;
        final candidates = FamilyTreeLogic.childrenOf(nodes, familyId: family!.id, parentId: parentId)
            .where((n) => !n.isRegisteredUser)
            .toList();
        final filtered = FamilyTreeLogic.search(candidates, _search.text);
        return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          ...crumbs,
          const SizedBox(height: 8),
          header(isGf ? FaStrings.chooseGrandfather : FaStrings.chooseFather),
          if (candidates.length > 3) ...[
            TextField(
              controller: _search,
              style: const TextStyle(fontSize: 22),
              decoration: const InputDecoration(
                labelText: FaStrings.searchName,
                hintText: FaStrings.searchHint,
                prefixIcon: Icon(Icons.search_rounded, size: 30),
              ),
              onChanged: (_) => setState(() {}),
            ),
            const SizedBox(height: 16),
          ],
          if (filtered.isEmpty)
            const Padding(
              padding: EdgeInsets.only(bottom: 12),
              child: InfoBanner(text: FaStrings.noSearchResult, kind: BannerKind.info),
            ),
          for (final n in filtered) ...[
            _ChoiceTile(
              title: n.name,
              subtitle: n.isPending
                  ? FaStrings.pendingApproval
                  : FaStrings.membersCount(nodes.where((c) => c.parentId == n.id).length),
              icon: Icons.person_rounded,
              pending: n.isPending,
              onTap: () => _set(isGf ? s.selectGrandfather(n.id) : s.selectFather(n.id)),
            ),
            const SizedBox(height: 12),
          ],
          const SizedBox(height: 8),
          BigButton(
            label: FaStrings.notInList,
            icon: Icons.person_add_alt_1_rounded,
            kind: BigButtonKind.secondary,
            onPressed: () => _notInList(s),
          ),
        ]);

      case _Stage.confirm:
        final fatherName = s.pendingFatherName ?? byId[s.fatherId]?.name ?? '';
        return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          header(FaStrings.confirmAttachTitle),
          ...crumbs,
          const SizedBox(height: 16),
          SectionCard(
            highlight: true,
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              Text(FaStrings.attachAsChildOf(fatherName), style: textTheme.titleLarge, textAlign: TextAlign.center),
              if (s.pendingFatherName != null || s.pendingGrandfatherName != null) ...[
                const SizedBox(height: 12),
                const InfoBanner(text: FaStrings.notInListBody, kind: BannerKind.warning, icon: Icons.hourglass_top_rounded),
              ],
              const SizedBox(height: 20),
              BigButton(
                label: FaStrings.attachConfirmButton,
                icon: Icons.link_rounded,
                kind: BigButtonKind.success,
                onPressed: () => _set(s.confirm()),
              ),
              const SizedBox(height: 12),
              BigButton(
                label: FaStrings.changeSelection,
                icon: Icons.edit_rounded,
                kind: BigButtonKind.secondary,
                onPressed: () => _set(s.back()),
              ),
            ]),
          ),
        ]);

      case _Stage.done:
        return Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
          const InfoBanner(text: FaStrings.attachedDone, kind: BannerKind.success),
          const SizedBox(height: 16),
          ...crumbs,
          const SizedBox(height: 16),
          BigButton(
            label: FaStrings.changeSelection,
            icon: Icons.edit_rounded,
            kind: BigButtonKind.secondary,
            onPressed: () => _set(LineageSelection(familyId: s.familyId)),
          ),
        ]);
    }
  }
}

class _Crumb extends StatelessWidget {
  const _Crumb({required this.label, required this.value, this.pending = false});
  final String label;
  final String value;
  final bool pending;

  @override
  Widget build(BuildContext context) => Padding(
        padding: const EdgeInsets.only(bottom: 8),
        child: Row(children: [
          Icon(pending ? Icons.hourglass_top_rounded : Icons.check_circle_rounded,
              color: pending ? AppColors.warning : AppColors.success, size: 28),
          const SizedBox(width: 10),
          Expanded(
            child: Text.rich(TextSpan(children: [
              TextSpan(text: '$label: ', style: const TextStyle(fontSize: 20, color: AppColors.inkSoft)),
              TextSpan(
                text: pending ? '$value (${FaStrings.pendingApproval})' : value,
                style: const TextStyle(fontSize: 21, fontWeight: FontWeight.w800, color: AppColors.ink),
              ),
            ])),
          ),
        ]),
      );
}

class _ChoiceTile extends StatelessWidget {
  const _ChoiceTile({
    required this.title,
    required this.subtitle,
    required this.icon,
    required this.onTap,
    this.large = false,
    this.pending = false,
  });

  final String title;
  final String subtitle;
  final IconData icon;
  final VoidCallback onTap;
  final bool large;
  final bool pending;

  @override
  Widget build(BuildContext context) {
    return Semantics(
      button: true,
      label: '$title، $subtitle',
      excludeSemantics: true,
      child: Material(
        color: AppColors.surface,
        shape: RoundedRectangleBorder(
          borderRadius: BorderRadius.circular(AppSizes.radius),
          side: BorderSide(color: pending ? AppColors.warning : AppColors.border, width: 2),
        ),
        child: InkWell(
          borderRadius: BorderRadius.circular(AppSizes.radius),
          onTap: onTap,
          child: ConstrainedBox(
            constraints: BoxConstraints(minHeight: large ? 96 : 80),
            child: Padding(
              padding: const EdgeInsets.symmetric(horizontal: 20, vertical: 12),
              child: Row(children: [
                CircleAvatar(
                  radius: large ? 30 : 26,
                  backgroundColor: pending ? AppColors.warningSoft : AppColors.primarySoft,
                  child: Icon(icon, size: large ? 34 : 30, color: pending ? AppColors.warning : AppColors.primaryDark),
                ),
                const SizedBox(width: 18),
                Expanded(
                  child: Column(crossAxisAlignment: CrossAxisAlignment.start, children: [
                    Text(title, style: TextStyle(fontSize: large ? 26 : 23, fontWeight: FontWeight.w800)),
                    Text(subtitle, style: const TextStyle(fontSize: 18, color: AppColors.inkSoft)),
                  ]),
                ),
                // Auto-mirrored chevron points left (forward) in RTL.
                const Icon(Icons.arrow_forward_ios_rounded, size: 28, color: AppColors.primary),
              ]),
            ),
          ),
        ),
      ),
    );
  }
}

/// «نام پدر یا پدربزرگم در لیست نیست»
class _NotInListDialog extends StatefulWidget {
  const _NotInListDialog({required this.askGrandfather});
  final bool askGrandfather;

  @override
  State<_NotInListDialog> createState() => _NotInListDialogState();
}

class _NotInListDialogState extends State<_NotInListDialog> {
  final _father = TextEditingController();
  final _grandfather = TextEditingController();
  bool _error = false;

  @override
  void dispose() {
    _father.dispose();
    _grandfather.dispose();
    super.dispose();
  }

  void _submit() {
    final f = _father.text.trim();
    if (f.length < 2 || RegExp(r'[0-9۰-۹٠-٩]').hasMatch(f)) {
      setState(() => _error = true);
      return;
    }
    final g = _grandfather.text.trim();
    Navigator.pop(context, (f, g.isEmpty ? null : g));
  }

  @override
  Widget build(BuildContext context) {
    return AlertDialog(
      icon: const Icon(Icons.person_add_alt_1_rounded, size: 52, color: AppColors.primary),
      title: const Text(FaStrings.notInListTitle, textAlign: TextAlign.center),
      content: ConstrainedBox(
        constraints: const BoxConstraints(maxWidth: 560),
        child: SingleChildScrollView(
          child: Column(mainAxisSize: MainAxisSize.min, crossAxisAlignment: CrossAxisAlignment.stretch, children: [
            const Text(FaStrings.notInListBody),
            const SizedBox(height: 20),
            if (widget.askGrandfather) ...[
              TextField(
                controller: _grandfather,
                style: const TextStyle(fontSize: 22),
                decoration: const InputDecoration(labelText: FaStrings.grandfatherNameLabel),
              ),
              const SizedBox(height: 16),
            ],
            TextField(
              controller: _father,
              autofocus: true,
              style: const TextStyle(fontSize: 22),
              decoration: InputDecoration(
                labelText: FaStrings.fatherNameLabel,
                errorText: _error ? FaStrings.validation(ValidationError.required) : null,
              ),
              onSubmitted: (_) => _submit(),
            ),
            const SizedBox(height: 20),
            BigButton(label: FaStrings.addPendingName, icon: Icons.check_rounded, onPressed: _submit),
            const SizedBox(height: 10),
            BigButton(
              label: FaStrings.cancel,
              icon: Icons.close_rounded,
              kind: BigButtonKind.secondary,
              onPressed: () => Navigator.pop(context),
            ),
          ]),
        ),
      ),
    );
  }
}

class _FullTreePage extends StatelessWidget {
  const _FullTreePage({required this.preview});
  final TreePreview preview;

  @override
  Widget build(BuildContext context) => Scaffold(
        appBar: AppBar(
          title: const Text(FaStrings.treePreviewTitle),
          automaticallyImplyLeading: false,
          actions: [
            Padding(
              padding: const EdgeInsets.all(8),
              child: BigButton(
                expand: false,
                kind: BigButtonKind.secondary,
                label: FaStrings.close,
                icon: Icons.close_rounded,
                onPressed: () => Navigator.pop(context),
              ),
            ),
          ],
        ),
        body: SafeArea(
          child: SingleChildScrollView(
            padding: const EdgeInsets.all(16),
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              Text(
                '${FaStrings.lineagePath}: ${[FaStrings.familyTitle(preview.rootTitle), ...preview.pathNames].join(' ← ')}',
                style: Theme.of(context).textTheme.titleMedium,
              ),
              const SizedBox(height: 16),
              FamilyTreeView(preview: preview, large: true),
            ]),
          ),
        ),
      );
}

