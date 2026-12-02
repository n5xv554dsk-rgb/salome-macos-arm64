import '../entities/entities.dart';

/// One visual row of the lineage preview (a generation).
class TreeLevel {
  const TreeLevel({required this.nodes, required this.parentId});

  final List<TreeNodeView> nodes;

  /// The highlighted node of the previous level that this row hangs from
  /// (`null` for the first level, which hangs from the family root).
  final String? parentId;
}

/// Lightweight view-model for one node of the preview diagram.
class TreeNodeView {
  const TreeNodeView({
    required this.id,
    required this.name,
    required this.isOnPath,
    required this.isPending,
    this.isCurrentUser = false,
    this.isVirtual = false,
    this.isRegisteredUser = false,
  });

  final String id;
  final String name;

  /// Part of the highlighted lineage from the root down to the user.
  final bool isOnPath;
  final bool isPending;

  /// The node that represents the person registering right now.
  final bool isCurrentUser;

  /// Not stored yet; will be created on final submission.
  final bool isVirtual;

  /// A person registered earlier on this device.
  final bool isRegisteredUser;
}

/// Complete preview of the lineage shown next to the guided selector.
class TreePreview {
  const TreePreview({required this.rootTitle, required this.levels});

  final String rootTitle;
  final List<TreeLevel> levels;

  /// Names on the highlighted path, from the top-most ancestor to the user.
  List<String> get pathNames => [
        for (final level in levels)
          for (final n in level.nodes)
            if (n.isOnPath) n.name,
      ];
}

/// The nodes that must be inserted when the user submits the dossier.
class AttachmentPlan {
  const AttachmentPlan({required this.newNodes, required this.userNode, required this.lineageNodeIds});

  /// Pending ancestor nodes plus the user's own node, in insertion order.
  final List<FamilyNode> newNodes;
  final FamilyNode userNode;
  final List<String> lineageNodeIds;
}

/// Pure tree algorithms. No I/O, fully unit-testable.
class FamilyTreeLogic {
  const FamilyTreeLogic._();

  /// Maximum number of sibling nodes drawn on one row of the preview before
  /// the rest are summarized. Keeps the diagram legible without zooming.
  static const int maxSiblingsPerRow = 6;

  static List<FamilyNode> childrenOf(
    List<FamilyNode> nodes, {
    required String familyId,
    String? parentId,
  }) {
    final list = nodes.where((n) => n.familyId == familyId && n.parentId == parentId).toList()
      ..sort((a, b) {
        // Verified people first, then alphabetical.
        if (a.isPending != b.isPending) return a.isPending ? 1 : -1;
        return a.name.compareTo(b.name);
      });
    return list;
  }

  /// Normalizes Persian text for searching: unifies Arabic/Persian forms of
  /// «ی» and «ک», removes diacritics, ZWNJ and extra spaces.
  static String normalizeForSearch(String input) => input
      .replaceAll('ي', 'ی')
      .replaceAll('ى', 'ی')
      .replaceAll('ك', 'ک')
      .replaceAll('ۀ', 'ه')
      .replaceAll('ة', 'ه')
      .replaceAll(RegExp('[ً-ٰٟ]'), '')
      .replaceAll('‌', '')
      .replaceAll(RegExp(r'\s+'), '')
      .trim();

  static List<FamilyNode> search(List<FamilyNode> candidates, String query) {
    final q = normalizeForSearch(query);
    if (q.isEmpty) return candidates;
    return candidates.where((n) => normalizeForSearch(n.name).contains(q)).toList();
  }

  /// Returns the ancestors of [nodeId] from the top-most ancestor down to
  /// and including the node itself.
  static List<FamilyNode> pathFromTop(List<FamilyNode> nodes, String nodeId) {
    final byId = {for (final n in nodes) n.id: n};
    final path = <FamilyNode>[];
    var current = byId[nodeId];
    final guard = <String>{};
    while (current != null && guard.add(current.id)) {
      path.insert(0, current);
      current = current.parentId == null ? null : byId[current.parentId];
    }
    return path;
  }

  /// Builds the preview for the guided selector.
  ///
  /// [userName] is displayed as the virtual "you" node once a father has
  /// been chosen. When [highlightNodeId] is given (demo panel), the stored
  /// path of that node is highlighted instead of the in-progress selection.
  static TreePreview buildPreview({
    required FamilyRoot family,
    required List<FamilyNode> nodes,
    LineageSelection? selection,
    String userName = '',
    String? highlightNodeId,
    String youLabel = '',
    String pendingSuffix = '',
  }) {
    final familyNodes = nodes.where((n) => n.familyId == family.id).toList();
    final rootTitle = family.surname;

    // ---- Case A: highlight an already-stored node (demo / review panel) ----
    if (highlightNodeId != null) {
      final path = pathFromTop(familyNodes, highlightNodeId);
      final levels = <TreeLevel>[];
      String? parentId;
      for (final onPath in path) {
        final siblings = childrenOf(familyNodes, familyId: family.id, parentId: parentId);
        levels.add(TreeLevel(
          parentId: parentId,
          nodes: _limit(siblings, onPath.id)
              .map((n) => _view(n, isOnPath: n.id == onPath.id, isCurrentUser: n.id == highlightNodeId))
              .toList(),
        ));
        parentId = onPath.id;
      }
      return TreePreview(rootTitle: rootTitle, levels: levels);
    }

    // ---- Case B: in-progress guided selection ----
    final s = selection ?? LineageSelection.empty;
    final levels = <TreeLevel>[];

    // Level 1: grandfathers.
    final grandfathers = childrenOf(familyNodes, familyId: family.id);
    String? gfPathId;
    final level1 = <TreeNodeView>[];
    if (s.pendingGrandfatherName != null) {
      gfPathId = '_pending_gf';
      level1.add(TreeNodeView(
        id: gfPathId,
        name: s.pendingGrandfatherName!,
        isOnPath: true,
        isPending: true,
        isVirtual: true,
      ));
      level1.addAll(_limit(grandfathers, null, reserve: 1).map((n) => _view(n, isOnPath: false)));
    } else if (s.grandfatherId != null || s.pendingFatherName == null) {
      gfPathId = s.grandfatherId;
      level1.addAll(_limit(grandfathers, gfPathId).map((n) => _view(n, isOnPath: n.id == gfPathId)));
    }
    if (level1.isNotEmpty) levels.add(TreeLevel(nodes: level1, parentId: null));

    // Level 2: fathers.
    final fatherParent = gfPathId;
    final hangsOnRoot = s.pendingFatherName != null && gfPathId == null;
    if (fatherParent != null || hangsOnRoot) {
      final fathers = (fatherParent == null || fatherParent == '_pending_gf')
          ? <FamilyNode>[]
          : childrenOf(familyNodes, familyId: family.id, parentId: fatherParent);
      String? fPathId;
      final level2 = <TreeNodeView>[];
      if (s.pendingFatherName != null) {
        fPathId = '_pending_f';
        level2.add(TreeNodeView(
          id: fPathId,
          name: s.pendingFatherName!,
          isOnPath: true,
          isPending: true,
          isVirtual: true,
        ));
        level2.addAll(_limit(fathers, null, reserve: 1).map((n) => _view(n, isOnPath: false)));
      } else {
        fPathId = s.fatherId;
        level2.addAll(_limit(fathers, fPathId).map((n) => _view(n, isOnPath: n.id == fPathId)));
      }
      if (level2.isNotEmpty) levels.add(TreeLevel(nodes: level2, parentId: hangsOnRoot ? null : fatherParent));

      // Level 3: siblings + the user.
      if (fPathId != null) {
        final siblings = fPathId.startsWith('_')
            ? <FamilyNode>[]
            : childrenOf(familyNodes, familyId: family.id, parentId: fPathId);
        final level3 = <TreeNodeView>[
          TreeNodeView(
            id: '_you',
            name: userName.isEmpty ? youLabel : userName,
            isOnPath: true,
            isPending: false,
            isCurrentUser: true,
            isVirtual: true,
          ),
          ..._limit(siblings, null, reserve: 1).map((n) => _view(n, isOnPath: false)),
        ];
        levels.add(TreeLevel(nodes: level3, parentId: fPathId));
      }
    }
    return TreePreview(rootTitle: rootTitle, levels: levels);
  }

  /// Keeps the highlighted node visible while capping the row length.
  static List<FamilyNode> _limit(List<FamilyNode> list, String? keepId, {int reserve = 0}) {
    final max = maxSiblingsPerRow - reserve;
    if (list.length <= max) return list;
    final result = list.take(max).toList();
    if (keepId != null && !result.any((n) => n.id == keepId)) {
      final keep = list.firstWhere((n) => n.id == keepId, orElse: () => result.last);
      result[result.length - 1] = keep;
    }
    return result;
  }

  static TreeNodeView _view(FamilyNode n, {required bool isOnPath, bool isCurrentUser = false}) =>
      TreeNodeView(
        id: n.id,
        name: n.name,
        isOnPath: isOnPath,
        isPending: n.isPending,
        isCurrentUser: isCurrentUser,
        isRegisteredUser: n.isRegisteredUser,
      );

  /// Creates the pending ancestor nodes (if any) and the user node for a
  /// complete [selection]. [newId] must return a unique id on each call.
  static AttachmentPlan planAttachment({
    required LineageSelection selection,
    required List<FamilyNode> existing,
    required String userName,
    required String registrationId,
    required String Function() newId,
    required DateTime now,
  }) {
    final familyId = selection.familyId;
    if (familyId == null || !selection.hasFather) {
      throw ArgumentError('Lineage selection is incomplete');
    }
    final newNodes = <FamilyNode>[];
    String? grandfatherId = selection.grandfatherId;
    var generation = 1;

    if (selection.pendingGrandfatherName != null) {
      final gf = FamilyNode(
        id: newId(),
        familyId: familyId,
        name: selection.pendingGrandfatherName!,
        generation: 1,
        status: NodeStatus.pending,
        createdAt: now,
      );
      newNodes.add(gf);
      grandfatherId = gf.id;
    }

    String fatherId;
    if (selection.pendingFatherName != null) {
      final parentGeneration = grandfatherId == null
          ? 0
          : (newNodes.where((n) => n.id == grandfatherId).firstOrNull?.generation ??
              existing.firstWhere((n) => n.id == grandfatherId).generation);
      final father = FamilyNode(
        id: newId(),
        familyId: familyId,
        parentId: grandfatherId,
        name: selection.pendingFatherName!,
        generation: parentGeneration + 1,
        status: NodeStatus.pending,
        createdAt: now,
      );
      newNodes.add(father);
      fatherId = father.id;
      generation = father.generation + 1;
    } else {
      fatherId = selection.fatherId!;
      generation = existing.firstWhere((n) => n.id == fatherId).generation + 1;
    }

    final user = FamilyNode(
      id: newId(),
      familyId: familyId,
      parentId: fatherId,
      name: userName,
      generation: generation,
      // A self-declared attachment always waits for an administrator.
      status: NodeStatus.pending,
      registrationId: registrationId,
      createdAt: now,
    );
    newNodes.add(user);

    final all = [...existing, ...newNodes];
    final lineage = pathFromTop(all, user.id).map((n) => n.id).toList();
    return AttachmentPlan(newNodes: newNodes, userNode: user, lineageNodeIds: lineage);
  }
}
