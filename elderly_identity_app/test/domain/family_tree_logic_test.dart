import 'package:elderly_identity_app/data/seed/family_seed.dart';
import 'package:elderly_identity_app/domain/entities/entities.dart';
import 'package:elderly_identity_app/domain/services/family_tree_logic.dart';
import 'package:flutter_test/flutter_test.dart';

void main() {
  final nodes = buildSeedNodes();
  final safi = kFamilyRoots.firstWhere((f) => f.id == 'safi');
  var counter = 0;
  String newId() => 'n${counter++}';

  test('seed contains exactly the five required families with 3 generations', () {
    expect(kFamilyRoots.map((f) => f.surname), ['صفی', 'منجمی', 'فقیه ایمانی', 'تجویدی', 'بانک']);
    for (final f in kFamilyRoots) {
      final gens = nodes.where((n) => n.familyId == f.id).map((n) => n.generation).toSet();
      expect(gens, {1, 2, 3}, reason: f.surname);
    }
    expect(nodes.map((n) => n.id).toSet().length, nodes.length, reason: 'ids must be unique');
  });

  test('search normalizes Arabic ی/ک and ignores spaces/ZWNJ', () {
    final gfs = FamilyTreeLogic.childrenOf(nodes, familyId: 'safi');
    expect(FamilyTreeLogic.search(gfs, 'محمد حسن').length, 1);
    expect(FamilyTreeLogic.search(gfs, 'احمد').single.name, contains('احمد'));
    final fathers = FamilyTreeLogic.childrenOf(nodes, familyId: 'safi', parentId: 'safi-g0');
    expect(FamilyTreeLogic.search(fathers, 'علي اكبر').length, 1);
  });

  test('attach under an existing father', () {
    const sel = LineageSelection(familyId: 'safi', grandfatherId: 'safi-g0', fatherId: 'safi-g0-f0', confirmed: true);
    final plan = FamilyTreeLogic.planAttachment(
      selection: sel,
      existing: nodes,
      userName: 'مهدی صفی',
      registrationId: 'r1',
      newId: newId,
      now: DateTime(2026),
    );
    expect(plan.newNodes, hasLength(1));
    expect(plan.userNode.generation, 3);
    expect(plan.userNode.parentId, 'safi-g0-f0');
    expect(plan.lineageNodeIds, ['safi-g0', 'safi-g0-f0', plan.userNode.id]);
  });

  test('father and grandfather not in list create pending nodes', () {
    final sel = const LineageSelection(familyId: 'bank')
        .withPendingNames(father: 'حسن بانک', grandfather: 'حاج رضا بانک')
        .confirm();
    final plan = FamilyTreeLogic.planAttachment(
      selection: sel,
      existing: nodes,
      userName: 'زهرا بانک',
      registrationId: 'r2',
      newId: newId,
      now: DateTime(2026),
    );
    expect(plan.newNodes, hasLength(3));
    expect(plan.newNodes.take(2).every((n) => n.isPending), isTrue);
    expect(plan.lineageNodeIds, hasLength(3));
    expect(plan.userNode.generation, 3);
  });

  test('missing father under a chosen grandfather keeps the grandfather', () {
    final sel = const LineageSelection(familyId: 'safi', grandfatherId: 'safi-g1').withPendingNames(father: 'یوسف صفی');
    expect(sel.grandfatherId, 'safi-g1');
    expect(sel.pendingFatherName, 'یوسف صفی');
    final plan = FamilyTreeLogic.planAttachment(
      selection: sel.confirm(),
      existing: nodes,
      userName: 'من',
      registrationId: 'r3',
      newId: newId,
      now: DateTime(2026),
    );
    expect(plan.lineageNodeIds.first, 'safi-g1');
    expect(plan.userNode.generation, 3);
  });

  test('preview highlights the path and adds the virtual user node', () {
    const sel = LineageSelection(familyId: 'safi', grandfatherId: 'safi-g0', fatherId: 'safi-g0-f1');
    final p = FamilyTreeLogic.buildPreview(family: safi, nodes: nodes, selection: sel, userName: 'علی صفی', youLabel: 'شما');
    expect(p.levels, hasLength(3));
    expect(p.levels[0].nodes.where((n) => n.isOnPath).single.id, 'safi-g0');
    expect(p.levels[1].nodes.where((n) => n.isOnPath).single.id, 'safi-g0-f1');
    expect(p.levels[2].nodes.first.isCurrentUser, isTrue);
    expect(p.pathNames.last, contains('علی صفی'));
  });

  test('preview for a stored node follows its ancestors', () {
    final p = FamilyTreeLogic.buildPreview(family: safi, nodes: nodes, highlightNodeId: 'safi-g2-f0-c1');
    expect(p.levels, hasLength(3));
    expect(p.levels.last.nodes.where((n) => n.isCurrentUser).single.id, 'safi-g2-f0-c1');
  });

  test('back() walks up one level at a time', () {
    const s = LineageSelection(familyId: 'safi', grandfatherId: 'g', fatherId: 'f', confirmed: true);
    expect(s.back().confirmed, isFalse);
    expect(s.back().back().fatherId, isNull);
    expect(s.back().back().grandfatherId, 'g');
    expect(s.back().back().back().grandfatherId, isNull);
    expect(s.back().back().back().back().familyId, isNull);
  });
}
