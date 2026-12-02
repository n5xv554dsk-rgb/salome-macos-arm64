import 'package:flutter/services.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';
import 'package:path_provider/path_provider.dart';

import 'app.dart';
import 'data/datasources/local/local_database.dart';
import 'data/datasources/local/media_storage.dart';
import 'data/repositories/local_repositories.dart';
import 'presentation/providers/providers.dart';

/// Composition root.
///
/// Phase 1 (iPad demo): every repository is bound to an on-device
/// implementation — no server is needed.
/// Phase 2 (Android + backend): replace the overrides below with REST-backed
/// implementations of the same domain interfaces.
Future<void> main() async {
  WidgetsFlutterBinding.ensureInitialized();
  await SystemChrome.setPreferredOrientations(DeviceOrientation.values);

  final docs = await getApplicationDocumentsDirectory();
  String? tmp;
  try {
    tmp = (await getTemporaryDirectory()).path;
  } on Object {
    tmp = null;
  }

  final db = await LocalDatabase.open(directory: docs.path);
  final media = LocalMediaRepository(MediaStorage(documentsDirectory: docs.path, temporaryDirectory: tmp));
  final draftRepo = LocalDraftRepository(db);
  final initialDraft = await draftRepo.loadDraft();

  runApp(ProviderScope(
    overrides: [
      draftRepositoryProvider.overrideWithValue(draftRepo),
      familyTreeRepositoryProvider.overrideWithValue(LocalFamilyTreeRepository(db)),
      registrationRepositoryProvider.overrideWithValue(LocalRegistrationRepository(db)),
      mediaRepositoryProvider.overrideWithValue(media),
      demoDataRepositoryProvider.overrideWithValue(LocalDemoDataRepository(db, media)),
      initialDraftProvider.overrideWithValue(initialDraft),
    ],
    child: const IdentityApp(),
  ));
}
