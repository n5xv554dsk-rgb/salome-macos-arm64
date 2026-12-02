import 'package:elderly_identity_app/data/seed/family_seed.dart';
import 'package:elderly_identity_app/domain/entities/entities.dart';
import 'package:elderly_identity_app/domain/repositories/repositories.dart';
import 'package:elderly_identity_app/domain/services/family_tree_logic.dart';
import 'package:elderly_identity_app/presentation/providers/providers.dart';
import 'package:flutter_riverpod/misc.dart' show Override;

/// In-memory implementations used by widget tests (no SQLite, no files).
class MemoryStore implements DraftRepository, FamilyTreeRepository, RegistrationRepository, MediaRepository, DemoDataRepository {
  RegistrationDraft? draft;
  List<FamilyNode> nodes = buildSeedNodes();
  final registrations = <Registration>[];
  int _id = 0;

  @override
  Future<RegistrationDraft?> loadDraft() async => draft;
  @override
  Future<void> saveDraft(RegistrationDraft d) async => draft = d;
  @override
  Future<void> deleteDraft() async => draft = null;

  @override
  List<FamilyRoot> get families => kFamilyRoots;
  @override
  Future<List<FamilyNode>> loadNodes() async => nodes;
  @override
  Future<void> insertNodes(List<FamilyNode> n) async => nodes = [...nodes, ...n];

  @override
  Future<List<Registration>> loadAll() async => registrations;
  @override
  Future<Registration> submit(RegistrationDraft d) async {
    final plan = FamilyTreeLogic.planAttachment(
      selection: d.lineage,
      existing: nodes,
      userName: d.fullName,
      registrationId: 'r${_id++}',
      newId: () => 'n${_id++}',
      now: DateTime.now(),
    );
    nodes = [...nodes, ...plan.newNodes];
    final r = Registration(
      id: plan.userNode.registrationId!,
      trackingCode: '14050911-123456',
      submittedAt: DateTime.now(),
      fullName: d.fullName,
      video: d.video,
      documents: d.documents,
      contact: d.contact,
      familyId: d.lineage.familyId!,
      userNodeId: plan.userNode.id,
      lineageNodeIds: plan.lineageNodeIds,
    );
    registrations.add(r);
    draft = null;
    return r;
  }

  @override
  Future<String> importFile(String tempPath, {required String draftId, required String name}) async => tempPath;
  @override
  Future<void> deleteFile(String path) async {}
  @override
  Future<void> wipeAll() async {}
  @override
  Future<void> wipeAllDemoData() async {
    draft = null;
    registrations.clear();
    nodes = buildSeedNodes();
  }

  List<Override> overrides() => [
        draftRepositoryProvider.overrideWithValue(this),
        familyTreeRepositoryProvider.overrideWithValue(this),
        registrationRepositoryProvider.overrideWithValue(this),
        mediaRepositoryProvider.overrideWithValue(this),
        demoDataRepositoryProvider.overrideWithValue(this),
        initialDraftProvider.overrideWithValue(draft),
      ];
}
