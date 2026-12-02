import '../../domain/entities/entities.dart';

// JSON (de)serialization for the domain entities. Kept in the data layer so
// the domain stays storage-agnostic. The same maps are the payload format
// planned for the Phase 2 REST API.

T _enumByName<T extends Enum>(List<T> values, Object? name, T fallback) =>
    values.firstWhere((v) => v.name == name, orElse: () => fallback);

DateTime _date(Object? v) => v is int ? DateTime.fromMillisecondsSinceEpoch(v) : DateTime.now();

extension CapturedDocumentJson on CapturedDocument {
  Map<String, Object?> toJson() => {
        'type': type.name,
        'filePath': filePath,
        'capturedAt': capturedAt.millisecondsSinceEpoch,
        'source': source.name,
      };

  static CapturedDocument fromJson(Map<String, Object?> j) => CapturedDocument(
        type: _enumByName(DocumentType.values, j['type'], DocumentType.nationalCardFront),
        filePath: j['filePath'] as String? ?? '',
        capturedAt: _date(j['capturedAt']),
        source: _enumByName(MediaSource.values, j['source'], MediaSource.camera),
      );
}

extension VideoVerificationJson on VideoVerification {
  Map<String, Object?> toJson() => {
        'filePath': filePath,
        'scriptText': scriptText,
        'recordedAt': recordedAt.millisecondsSinceEpoch,
        'durationSeconds': durationSeconds,
      };

  static VideoVerification fromJson(Map<String, Object?> j) => VideoVerification(
        filePath: j['filePath'] as String? ?? '',
        scriptText: j['scriptText'] as String? ?? '',
        recordedAt: _date(j['recordedAt']),
        durationSeconds: (j['durationSeconds'] as num?)?.toInt() ?? 0,
      );
}

extension ContactInfoJson on ContactInfo {
  Map<String, Object?> toJson() => {
        'address': address,
        'postalCode': postalCode,
        'landline': landline,
        'mobile': mobile,
        'mobileVerified': mobileVerified,
      };

  static ContactInfo fromJson(Map<String, Object?>? j) => j == null
      ? const ContactInfo()
      : ContactInfo(
          address: j['address'] as String? ?? '',
          postalCode: j['postalCode'] as String? ?? '',
          landline: j['landline'] as String? ?? '',
          mobile: j['mobile'] as String? ?? '',
          mobileVerified: j['mobileVerified'] as bool? ?? false,
        );
}

extension LineageSelectionJson on LineageSelection {
  Map<String, Object?> toJson() => {
        'familyId': familyId,
        'grandfatherId': grandfatherId,
        'pendingGrandfatherName': pendingGrandfatherName,
        'fatherId': fatherId,
        'pendingFatherName': pendingFatherName,
        'confirmed': confirmed,
      };

  static LineageSelection fromJson(Map<String, Object?>? j) => j == null
      ? LineageSelection.empty
      : LineageSelection(
          familyId: j['familyId'] as String?,
          grandfatherId: j['grandfatherId'] as String?,
          pendingGrandfatherName: j['pendingGrandfatherName'] as String?,
          fatherId: j['fatherId'] as String?,
          pendingFatherName: j['pendingFatherName'] as String?,
          confirmed: j['confirmed'] as bool? ?? false,
        );
}

Map<String, Object?> _docsToJson(Map<DocumentType, CapturedDocument> docs) =>
    {for (final e in docs.entries) e.key.name: e.value.toJson()};

Map<DocumentType, CapturedDocument> _docsFromJson(Object? raw) {
  if (raw is! Map) return {};
  final result = <DocumentType, CapturedDocument>{};
  for (final e in raw.entries) {
    final doc = CapturedDocumentJson.fromJson(Map<String, Object?>.from(e.value as Map));
    result[doc.type] = doc;
  }
  return result;
}

Map<String, Object?>? _map(Object? v) => v is Map ? Map<String, Object?>.from(v) : null;

extension RegistrationDraftJson on RegistrationDraft {
  Map<String, Object?> toJson() => {
        'id': id,
        'createdAt': createdAt.millisecondsSinceEpoch,
        'updatedAt': updatedAt.millisecondsSinceEpoch,
        'currentStep': currentStep.name,
        'fullName': fullName,
        'video': video?.toJson(),
        'documents': _docsToJson(documents),
        'contact': contact.toJson(),
        'lineage': lineage.toJson(),
      };

  static RegistrationDraft fromJson(Map<String, Object?> j) => RegistrationDraft(
        id: j['id'] as String,
        createdAt: _date(j['createdAt']),
        updatedAt: _date(j['updatedAt']),
        currentStep: _enumByName(WizardStep.values, j['currentStep'], WizardStep.video),
        fullName: j['fullName'] as String? ?? '',
        video: _map(j['video']) == null ? null : VideoVerificationJson.fromJson(_map(j['video'])!),
        documents: _docsFromJson(j['documents']),
        contact: ContactInfoJson.fromJson(_map(j['contact'])),
        lineage: LineageSelectionJson.fromJson(_map(j['lineage'])),
      );
}

extension RegistrationJson on Registration {
  Map<String, Object?> toJson() => {
        'id': id,
        'trackingCode': trackingCode,
        'submittedAt': submittedAt.millisecondsSinceEpoch,
        'fullName': fullName,
        'video': video?.toJson(),
        'documents': _docsToJson(documents),
        'contact': contact.toJson(),
        'familyId': familyId,
        'userNodeId': userNodeId,
        'lineageNodeIds': lineageNodeIds,
      };

  static Registration fromJson(Map<String, Object?> j) => Registration(
        id: j['id'] as String,
        trackingCode: j['trackingCode'] as String? ?? '',
        submittedAt: _date(j['submittedAt']),
        fullName: j['fullName'] as String? ?? '',
        video: _map(j['video']) == null ? null : VideoVerificationJson.fromJson(_map(j['video'])!),
        documents: _docsFromJson(j['documents']),
        contact: ContactInfoJson.fromJson(_map(j['contact'])),
        familyId: j['familyId'] as String? ?? '',
        userNodeId: j['userNodeId'] as String? ?? '',
        lineageNodeIds: (j['lineageNodeIds'] as List?)?.cast<String>() ?? const [],
      );
}

extension FamilyNodeRow on FamilyNode {
  Map<String, Object?> toRow() => {
        'id': id,
        'family_id': familyId,
        'parent_id': parentId,
        'name': name,
        'generation': generation,
        'status': status.name,
        'registration_id': registrationId,
        'created_at': createdAt?.millisecondsSinceEpoch,
      };

  static FamilyNode fromRow(Map<String, Object?> r) => FamilyNode(
        id: r['id'] as String,
        familyId: r['family_id'] as String,
        parentId: r['parent_id'] as String?,
        name: r['name'] as String,
        generation: (r['generation'] as num).toInt(),
        status: _enumByName(NodeStatus.values, r['status'], NodeStatus.verified),
        registrationId: r['registration_id'] as String?,
        createdAt: r['created_at'] == null ? null : _date(r['created_at']),
      );
}
