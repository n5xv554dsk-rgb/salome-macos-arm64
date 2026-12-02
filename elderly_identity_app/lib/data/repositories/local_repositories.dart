import '../../domain/entities/entities.dart';
import '../../domain/repositories/repositories.dart';
import '../../domain/services/family_tree_logic.dart';
import '../../domain/services/id_and_tracking.dart';
import '../datasources/local/local_database.dart';
import '../datasources/local/media_storage.dart';
import '../seed/family_seed.dart';

class LocalDraftRepository implements DraftRepository {
  LocalDraftRepository(this._db);
  final LocalDatabase _db;

  @override
  Future<RegistrationDraft?> loadDraft() => _db.loadDraft();

  @override
  Future<void> saveDraft(RegistrationDraft draft) => _db.saveDraft(draft);

  @override
  Future<void> deleteDraft() => _db.deleteDraft();
}

class LocalFamilyTreeRepository implements FamilyTreeRepository {
  LocalFamilyTreeRepository(this._db);
  final LocalDatabase _db;

  @override
  List<FamilyRoot> get families => kFamilyRoots;

  @override
  Future<List<FamilyNode>> loadNodes() => _db.loadNodes();

  @override
  Future<void> insertNodes(List<FamilyNode> nodes) => _db.insertNodes(nodes);
}

class LocalRegistrationRepository implements RegistrationRepository {
  LocalRegistrationRepository(
    this._db, {
    IdGenerator? ids,
    TrackingCodeGenerator? tracking,
  })  : _ids = ids ?? IdGenerator(),
        _tracking = tracking ?? TrackingCodeGenerator();

  final LocalDatabase _db;
  final IdGenerator _ids;
  final TrackingCodeGenerator _tracking;

  @override
  Future<List<Registration>> loadAll() => _db.loadRegistrations();

  @override
  Future<Registration> submit(RegistrationDraft draft) async {
    final now = DateTime.now();
    final registrationId = _ids.next('reg');
    final existing = await _db.loadNodes();
    final plan = FamilyTreeLogic.planAttachment(
      selection: draft.lineage,
      existing: existing,
      userName: draft.fullName,
      registrationId: registrationId,
      newId: () => _ids.next('node'),
      now: now,
    );
    final registration = Registration(
      id: registrationId,
      trackingCode: _tracking.generate(now),
      submittedAt: now,
      fullName: draft.fullName,
      video: draft.video,
      documents: draft.documents,
      contact: draft.contact,
      familyId: draft.lineage.familyId!,
      userNodeId: plan.userNode.id,
      lineageNodeIds: plan.lineageNodeIds,
    );
    await _db.commitRegistration(registration, plan.newNodes);
    return registration;
  }
}

class LocalMediaRepository implements MediaRepository {
  LocalMediaRepository(this._storage);
  final MediaStorage _storage;

  @override
  Future<String> importFile(String tempPath, {required String draftId, required String name}) =>
      _storage.importFile(tempPath, draftId: draftId, name: name);

  @override
  Future<void> deleteFile(String path) => _storage.deleteFile(path);

  @override
  Future<void> wipeAll() => _storage.wipeAll();
}

class LocalDemoDataRepository implements DemoDataRepository {
  LocalDemoDataRepository(this._db, this._media);
  final LocalDatabase _db;
  final MediaRepository _media;

  @override
  Future<void> wipeAllDemoData() async {
    await _db.wipeAndReseed();
    await _media.wipeAll();
  }
}
