import '../entities/entities.dart';

// Repository contracts. Phase 1 binds them to on-device implementations
// (SQLite + private sandbox files). Phase 2 binds the same contracts to a
// REST client (see `data/datasources/remote/registration_api.dart`) without
// changing any use case or widget.

abstract interface class DraftRepository {
  Future<RegistrationDraft?> loadDraft();
  Future<void> saveDraft(RegistrationDraft draft);
  Future<void> deleteDraft();
}

abstract interface class FamilyTreeRepository {
  List<FamilyRoot> get families;
  Future<List<FamilyNode>> loadNodes();
  Future<void> insertNodes(List<FamilyNode> nodes);
}

abstract interface class RegistrationRepository {
  Future<List<Registration>> loadAll();

  /// Persists the complete dossier and attaches the user to the family tree.
  Future<Registration> submit(RegistrationDraft draft);
}

/// Stores captured media in a private location (never the public Photos
/// library).
abstract interface class MediaRepository {
  /// Moves a temporary file (camera/picker output) into the private sandbox
  /// and returns its new absolute path.
  Future<String> importFile(String tempPath, {required String draftId, required String name});
  Future<void> deleteFile(String path);
  Future<void> wipeAll();
}

/// Wipes everything created during demos (records + media) and reseeds the
/// sample family tree.
abstract interface class DemoDataRepository {
  Future<void> wipeAllDemoData();
}
