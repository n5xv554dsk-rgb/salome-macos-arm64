import 'dart:async';

import 'package:flutter_riverpod/flutter_riverpod.dart';

import '../../core/platform/permission_service.dart';
import '../../core/platform/speech_service.dart';
import '../../core/platform/tts_service.dart';
import '../../domain/entities/entities.dart';
import '../../domain/repositories/repositories.dart';
import '../../domain/services/id_and_tracking.dart';

// -----------------------------------------------------------------------------
// Infrastructure providers.
//
// They are intentionally left unimplemented here and overridden in `main.dart`
// (and in tests) so the presentation layer depends only on domain contracts.
// Phase 2 overrides them with REST-backed implementations.
// -----------------------------------------------------------------------------

final draftRepositoryProvider = Provider<DraftRepository>((_) => throw UnimplementedError());
final familyTreeRepositoryProvider = Provider<FamilyTreeRepository>((_) => throw UnimplementedError());
final registrationRepositoryProvider = Provider<RegistrationRepository>((_) => throw UnimplementedError());
final mediaRepositoryProvider = Provider<MediaRepository>((_) => throw UnimplementedError());
final demoDataRepositoryProvider = Provider<DemoDataRepository>((_) => throw UnimplementedError());

/// Draft found on disk at start-up (if any).
final initialDraftProvider = Provider<RegistrationDraft?>((_) => null);

final ttsServiceProvider = Provider<TtsService>((ref) => TtsService());
final speechServiceProvider = Provider<SpeechService>((ref) => SpeechService());
final permissionServiceProvider = Provider<PermissionService>((_) => const PermissionService());
final idGeneratorProvider = Provider<IdGenerator>((_) => IdGenerator());

// -----------------------------------------------------------------------------
// Draft controller with auto-save.
// -----------------------------------------------------------------------------

/// Holds the registration in progress. Every mutation is persisted shortly
/// afterwards (debounced) and immediately on [flush], which is called when
/// the app goes to the background.
class DraftController extends Notifier<RegistrationDraft?> {
  Timer? _debounce;

  @override
  RegistrationDraft? build() {
    ref.onDispose(() => _debounce?.cancel());
    return ref.read(initialDraftProvider);
  }

  DraftRepository get _repo => ref.read(draftRepositoryProvider);

  RegistrationDraft get _current => state ?? _fresh();

  RegistrationDraft _fresh() {
    final now = DateTime.now();
    return RegistrationDraft(id: ref.read(idGeneratorProvider).next('draft'), createdAt: now, updatedAt: now);
  }

  /// Starts a brand-new registration, discarding the previous draft & media.
  Future<void> startNew() async {
    final old = state;
    if (old != null) await _deleteMedia(old);
    await _repo.deleteDraft();
    state = _fresh();
    await flush();
  }

  void _update(RegistrationDraft Function(RegistrationDraft d) change) {
    state = change(_current);
    _debounce?.cancel();
    _debounce = Timer(const Duration(milliseconds: 400), flush);
  }

  Future<void> flush() async {
    _debounce?.cancel();
    final d = state;
    if (d != null) await _repo.saveDraft(d);
  }

  void goTo(WizardStep step) => _update((d) => d.copyWith(currentStep: step));

  void setFullName(String name) => _update((d) => d.copyWith(fullName: name));

  Future<void> setVideo(VideoVerification video) async {
    final previous = state?.video;
    _update((d) => d.copyWith(video: video));
    await flush();
    if (previous != null && previous.filePath != video.filePath) {
      await ref.read(mediaRepositoryProvider).deleteFile(previous.filePath);
    }
  }

  Future<void> setDocument(CapturedDocument doc) async {
    final previous = state?.documents[doc.type];
    _update((d) => d.copyWith(documents: {...d.documents, doc.type: doc}));
    await flush();
    if (previous != null && previous.filePath != doc.filePath) {
      await ref.read(mediaRepositoryProvider).deleteFile(previous.filePath);
    }
  }

  void updateContact(ContactInfo Function(ContactInfo c) change) =>
      _update((d) => d.copyWith(contact: change(d.contact)));

  void setLineage(LineageSelection lineage) => _update((d) => d.copyWith(lineage: lineage));

  /// Submits the dossier. The draft row is deleted inside the same database
  /// transaction; media files stay because the registration references them.
  Future<Registration> submit() async {
    await flush();
    final registration = await ref.read(registrationRepositoryProvider).submit(_current);
    state = null;
    ref.invalidate(familyNodesProvider);
    ref.invalidate(registrationsProvider);
    return registration;
  }

  /// Called after the demo data wipe.
  void reset() {
    _debounce?.cancel();
    state = null;
  }

  Future<void> _deleteMedia(RegistrationDraft d) async {
    final media = ref.read(mediaRepositoryProvider);
    if (d.video != null) await media.deleteFile(d.video!.filePath);
    for (final doc in d.documents.values) {
      await media.deleteFile(doc.filePath);
    }
  }
}

final draftControllerProvider = NotifierProvider<DraftController, RegistrationDraft?>(DraftController.new);

// -----------------------------------------------------------------------------
// Read models.
// -----------------------------------------------------------------------------

final familiesProvider = Provider<List<FamilyRoot>>((ref) => ref.watch(familyTreeRepositoryProvider).families);

final familyNodesProvider =
    FutureProvider<List<FamilyNode>>((ref) => ref.watch(familyTreeRepositoryProvider).loadNodes());

final registrationsProvider =
    FutureProvider<List<Registration>>((ref) => ref.watch(registrationRepositoryProvider).loadAll());
