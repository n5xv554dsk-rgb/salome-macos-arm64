import '../../../domain/entities/entities.dart';

/// Phase 2 placeholder: REST data source for a real backend.
///
/// Planned endpoints (JSON payloads come from `json_mappers.dart`):
///  * `GET  /families`                 -> roots + nodes
///  * `POST /media` (multipart)        -> returns a media id per file
///  * `POST /registrations`            -> returns the server tracking code
///  * `GET  /registrations?mine=true`  -> status of submitted dossiers
///
/// To switch the app to the backend, implement `RegistrationRepository`
/// and `FamilyTreeRepository` on top of this class and override the
/// providers in `presentation/providers/providers.dart`. No widget changes.
abstract interface class RegistrationApi {
  Future<List<FamilyNode>> fetchFamilyNodes();
  Future<String> uploadMedia(String localPath);
  Future<String> submitRegistration(Map<String, Object?> payload);
}
