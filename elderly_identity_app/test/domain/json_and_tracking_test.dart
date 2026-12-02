import 'package:elderly_identity_app/core/utils/jalali_formatter.dart';
import 'package:elderly_identity_app/data/models/json_mappers.dart';
import 'package:elderly_identity_app/domain/entities/entities.dart';
import 'package:elderly_identity_app/domain/services/id_and_tracking.dart';
import 'package:flutter_test/flutter_test.dart';

void main() {
  test('draft survives a JSON round trip', () {
    final now = DateTime(2026, 12, 2, 10, 30);
    final draft = RegistrationDraft(
      id: 'd1',
      createdAt: now,
      updatedAt: now,
      currentStep: WizardStep.contact,
      fullName: 'مریم منجمی',
      video: VideoVerification(filePath: '/a.mp4', scriptText: 'متن', recordedAt: now, durationSeconds: 30),
      documents: {
        DocumentType.nationalCardFront: CapturedDocument(
            type: DocumentType.nationalCardFront, filePath: '/c.jpg', capturedAt: now, source: MediaSource.gallery),
      },
      contact: const ContactInfo(address: 'اصفهان', postalCode: '8174673441', mobile: '09123456789', mobileVerified: true),
      lineage: const LineageSelection(familyId: 'monajjemi', pendingFatherName: 'رضا منجمی', confirmed: true),
    );
    final back = RegistrationDraftJson.fromJson(draft.toJson());
    expect(back.currentStep, WizardStep.contact);
    expect(back.fullName, 'مریم منجمی');
    expect(back.video!.durationSeconds, 30);
    expect(back.documents[DocumentType.nationalCardFront]!.source, MediaSource.gallery);
    expect(back.contact.mobileVerified, isTrue);
    expect(back.lineage.pendingFatherName, 'رضا منجمی');
    expect(back.lineage.isComplete, isTrue);
  });

  test('tracking code is digits only and starts with the Shamsi date', () {
    final code = TrackingCodeGenerator().generate(DateTime(2026, 12, 2));
    expect(code, matches(RegExp(r'^14050911-\d{6}$')));
  });

  test('Jalali formatting uses Persian digits and month names', () {
    expect(JalaliFormatter.long(DateTime(2026, 12, 2)), '۱۱ آذر ۱۴۰۵');
    expect(JalaliFormatter.numeric(DateTime(2026, 3, 21)), '۱۴۰۵/۰۱/۰۱');
  });
}
