// Core business entities. They are plain immutable Dart objects with no
// dependency on Flutter, storage or networking, so the same entities serve
// the offline iPad demo (Phase 1) and the future REST-backed Android build
// (Phase 2).

/// The five wizard steps, in order.
enum WizardStep { video, documents, contact, familyTree, review }

/// Identity documents requested in step 2.
enum DocumentType {
  birthCertificateFirstPage,
  birthCertificateSecondPage,
  birthCertificateLastPage,
  nationalCardFront,
  nationalCardBack;

  /// Only the back of the national card is optional.
  bool get isRequired => this != DocumentType.nationalCardBack;

  /// Width / height ratio of the alignment frame shown in the camera.
  /// A birth-certificate page is portrait (~ 3:4); the national card follows
  /// the ISO ID-1 card size (85.6 mm x 54 mm).
  double get frameAspectRatio => switch (this) {
        DocumentType.nationalCardFront || DocumentType.nationalCardBack => 85.6 / 54,
        _ => 3 / 4,
      };
}

enum MediaSource { camera, gallery }

class CapturedDocument {
  const CapturedDocument({
    required this.type,
    required this.filePath,
    required this.capturedAt,
    required this.source,
  });

  final DocumentType type;

  /// Absolute path inside the app's private sandbox.
  final String filePath;
  final DateTime capturedAt;
  final MediaSource source;
}

class VideoVerification {
  const VideoVerification({
    required this.filePath,
    required this.scriptText,
    required this.recordedAt,
    required this.durationSeconds,
  });

  final String filePath;
  final String scriptText;
  final DateTime recordedAt;
  final int durationSeconds;
}

class ContactInfo {
  const ContactInfo({
    this.address = '',
    this.postalCode = '',
    this.landline = '',
    this.mobile = '',
    this.mobileVerified = false,
  });

  final String address;

  /// Stored normalized (Latin digits, no separators).
  final String postalCode;
  final String landline;
  final String mobile;
  final bool mobileVerified;

  ContactInfo copyWith({
    String? address,
    String? postalCode,
    String? landline,
    String? mobile,
    bool? mobileVerified,
  }) =>
      ContactInfo(
        address: address ?? this.address,
        postalCode: postalCode ?? this.postalCode,
        landline: landline ?? this.landline,
        mobile: mobile ?? this.mobile,
        mobileVerified: mobileVerified ?? this.mobileVerified,
      );
}

/// The user's choices in the guided family-tree selector.
///
/// For the grandfather and the father the user either picks an existing node
/// (`*Id`) or types a name that is not in the list (`pending*Name`), which
/// later becomes a node with status [NodeStatus.pending].
class LineageSelection {
  const LineageSelection({
    this.familyId,
    this.grandfatherId,
    this.pendingGrandfatherName,
    this.fatherId,
    this.pendingFatherName,
    this.confirmed = false,
  });

  final String? familyId;
  final String? grandfatherId;
  final String? pendingGrandfatherName;
  final String? fatherId;
  final String? pendingFatherName;

  /// True once the user tapped "attach me under this father".
  final bool confirmed;

  bool get hasFather => fatherId != null || (pendingFatherName?.isNotEmpty ?? false);
  bool get hasGrandfather =>
      grandfatherId != null || (pendingGrandfatherName?.isNotEmpty ?? false);
  bool get isComplete => familyId != null && hasFather && confirmed;

  static const empty = LineageSelection();

  LineageSelection selectFamily(String id) => LineageSelection(familyId: id);

  LineageSelection selectGrandfather(String id) =>
      LineageSelection(familyId: familyId, grandfatherId: id);

  LineageSelection selectFather(String id) => LineageSelection(
        familyId: familyId,
        grandfatherId: grandfatherId,
        pendingGrandfatherName: pendingGrandfatherName,
        fatherId: id,
      );

  /// "My father (or grandfather) is not in the list".
  LineageSelection withPendingNames({required String father, String? grandfather}) {
    final keepExistingGrandfather =
        grandfatherId != null && (grandfather == null || grandfather.isEmpty);
    return LineageSelection(
      familyId: familyId,
      grandfatherId: keepExistingGrandfather ? grandfatherId : null,
      pendingGrandfatherName:
          keepExistingGrandfather ? null : ((grandfather?.isEmpty ?? true) ? null : grandfather),
      pendingFatherName: father,
    );
  }

  LineageSelection confirm() => LineageSelection(
        familyId: familyId,
        grandfatherId: grandfatherId,
        pendingGrandfatherName: pendingGrandfatherName,
        fatherId: fatherId,
        pendingFatherName: pendingFatherName,
        confirmed: true,
      );

  /// Goes one level up in the guided selector, keeping higher-level choices.
  LineageSelection back() {
    if (confirmed) {
      return LineageSelection(
        familyId: familyId,
        grandfatherId: grandfatherId,
        pendingGrandfatherName: pendingGrandfatherName,
        fatherId: fatherId,
        pendingFatherName: pendingFatherName,
      );
    }
    if (hasFather) {
      return LineageSelection(
        familyId: familyId,
        grandfatherId: grandfatherId,
      );
    }
    if (hasGrandfather) return LineageSelection(familyId: familyId);
    return empty;
  }
}

/// A complete or partial registration in progress. Persisted after every
/// change so nothing is lost if the app is closed.
class RegistrationDraft {
  const RegistrationDraft({
    required this.id,
    required this.createdAt,
    required this.updatedAt,
    this.currentStep = WizardStep.video,
    this.fullName = '',
    this.video,
    this.documents = const {},
    this.contact = const ContactInfo(),
    this.lineage = LineageSelection.empty,
  });

  final String id;
  final DateTime createdAt;
  final DateTime updatedAt;
  final WizardStep currentStep;
  final String fullName;
  final VideoVerification? video;
  final Map<DocumentType, CapturedDocument> documents;
  final ContactInfo contact;
  final LineageSelection lineage;

  bool get hasAnyInput =>
      fullName.isNotEmpty ||
      video != null ||
      documents.isNotEmpty ||
      contact.address.isNotEmpty ||
      contact.mobile.isNotEmpty ||
      lineage.familyId != null;

  bool get requiredDocumentsComplete =>
      DocumentType.values.where((t) => t.isRequired).every(documents.containsKey);

  RegistrationDraft copyWith({
    WizardStep? currentStep,
    String? fullName,
    VideoVerification? video,
    bool clearVideo = false,
    Map<DocumentType, CapturedDocument>? documents,
    ContactInfo? contact,
    LineageSelection? lineage,
    DateTime? updatedAt,
  }) =>
      RegistrationDraft(
        id: id,
        createdAt: createdAt,
        updatedAt: updatedAt ?? DateTime.now(),
        currentStep: currentStep ?? this.currentStep,
        fullName: fullName ?? this.fullName,
        video: clearVideo ? null : (video ?? this.video),
        documents: documents ?? this.documents,
        contact: contact ?? this.contact,
        lineage: lineage ?? this.lineage,
      );
}

/// One of the five root families.
class FamilyRoot {
  const FamilyRoot({required this.id, required this.surname, required this.description});

  final String id;

  /// e.g. «صفی»
  final String surname;

  /// Short Persian description shown on the family card.
  final String description;
}

enum NodeStatus { verified, pending }

/// A person in the family tree. Generation 1 = grandfathers directly under
/// the family root, 2 = fathers, 3 = children (where registered users land).
class FamilyNode {
  const FamilyNode({
    required this.id,
    required this.familyId,
    required this.name,
    required this.generation,
    this.parentId,
    this.status = NodeStatus.verified,
    this.registrationId,
    this.createdAt,
  });

  final String id;
  final String familyId;

  /// `null` means the node hangs directly under the family root.
  final String? parentId;
  final String name;
  final int generation;
  final NodeStatus status;

  /// Set when this node represents a user registered on this device.
  final String? registrationId;
  final DateTime? createdAt;

  bool get isPending => status == NodeStatus.pending;
  bool get isRegisteredUser => registrationId != null;
}

/// A submitted dossier stored locally on the device.
class Registration {
  const Registration({
    required this.id,
    required this.trackingCode,
    required this.submittedAt,
    required this.fullName,
    required this.video,
    required this.documents,
    required this.contact,
    required this.familyId,
    required this.userNodeId,
    required this.lineageNodeIds,
  });

  final String id;

  /// Digits and dashes only; displayed with Persian digits.
  final String trackingCode;
  final DateTime submittedAt;
  final String fullName;
  final VideoVerification? video;
  final Map<DocumentType, CapturedDocument> documents;
  final ContactInfo contact;
  final String familyId;
  final String userNodeId;

  /// Node ids from the top-most ancestor down to the user's own node.
  final List<String> lineageNodeIds;
}
