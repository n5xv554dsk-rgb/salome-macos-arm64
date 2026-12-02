import 'package:elderly_identity_app/app.dart';
import 'package:elderly_identity_app/core/l10n/fa_strings.dart';
import 'package:elderly_identity_app/domain/entities/entities.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:material_ui/material_ui.dart';

import 'fakes.dart';

Future<void> _pumpApp(WidgetTester tester, MemoryStore store, {Size size = const Size(1366, 1024)}) async {
  tester.view.physicalSize = size;
  tester.view.devicePixelRatio = 1;
  addTearDown(tester.view.reset);
  await tester.pumpWidget(ProviderScope(overrides: store.overrides(), child: const IdentityApp()));
  await tester.pumpAndSettle();
}

Future<void> _tap(WidgetTester tester, Finder f) async {
  await tester.ensureVisible(f.first);
  await tester.pumpAndSettle();
  await tester.tap(f.first);
  await tester.pumpAndSettle();
}

void main() {
  testWidgets('welcome screen is Persian, RTL and offers the demo panel', (tester) async {
    await _pumpApp(tester, MemoryStore());
    expect(find.text(FaStrings.welcomeTitle), findsOneWidget);
    expect(find.text(FaStrings.startRegistration), findsOneWidget);
    expect(find.text(FaStrings.demoPanelButton), findsOneWidget);
    final dir = Directionality.of(tester.element(find.text(FaStrings.welcomeTitle)));
    expect(dir, TextDirection.rtl);
  });

  testWidgets('start opens step 1 with progress header and guide button', (tester) async {
    final store = MemoryStore();
    await _pumpApp(tester, store);
    await _tap(tester, find.text(FaStrings.startRegistration));
    expect(find.text(FaStrings.stepProgress(WizardStep.video)), findsOneWidget);
    expect(find.text(FaStrings.listenGuide), findsOneWidget);
    expect(find.text(FaStrings.startRecording), findsOneWidget);

    // Typing the name updates the teleprompter script live and auto-saves.
    await tester.enterText(find.byType(TextField).first, 'محمدرضا صفی');
    await tester.pump(const Duration(milliseconds: 600));
    expect(find.textContaining('اینجانب محمدرضا صفی'), findsOneWidget);
    expect(store.draft?.fullName, 'محمدرضا صفی');
  });

  testWidgets('family step: guided selection with live tree, side by side on iPad', (tester) async {
    final now = DateTime.now();
    final store = MemoryStore()
      ..draft = RegistrationDraft(
        id: 'd',
        createdAt: now,
        updatedAt: now,
        currentStep: WizardStep.familyTree,
        fullName: 'علی صفی',
      );
    await _pumpApp(tester, store);
    await _tap(tester, find.text(FaStrings.continueDraft));

    expect(find.text(FaStrings.chooseFamily), findsOneWidget);
    for (final s in ['صفی', 'منجمی', 'فقیه ایمانی', 'تجویدی', 'بانک']) {
      expect(find.text(FaStrings.familyTitle(s)), findsOneWidget);
    }
    await _tap(tester, find.text(FaStrings.familyTitle('صفی')));
    expect(find.text(FaStrings.chooseGrandfather), findsOneWidget);

    await _tap(tester, find.text('حاج محمدحسن صفی').first);
    expect(find.text(FaStrings.chooseFather), findsOneWidget);

    // Edge case: father not in list.
    await _tap(tester, find.text(FaStrings.notInList));
    await tester.enterText(find.byType(TextField).last, 'یوسف صفی');
    await _tap(tester, find.text(FaStrings.addPendingName));

    expect(find.text(FaStrings.confirmAttachTitle), findsOneWidget);
    await _tap(tester, find.text(FaStrings.attachConfirmButton));
    expect(find.text(FaStrings.attachedDone), findsOneWidget);
    expect(find.textContaining(FaStrings.pendingApproval), findsWidgets);

    await tester.pump(const Duration(milliseconds: 600));
    expect(store.draft!.lineage.isComplete, isTrue);
    expect(store.draft!.lineage.pendingFatherName, 'یوسف صفی');
  });

  testWidgets('layout does not overflow on a narrow Android phone', (tester) async {
    final now = DateTime.now();
    final store = MemoryStore()
      ..draft = RegistrationDraft(id: 'd', createdAt: now, updatedAt: now, currentStep: WizardStep.contact, fullName: 'علی صفی');
    await _pumpApp(tester, store, size: const Size(390, 844));
    await _tap(tester, find.text(FaStrings.continueDraft));
    expect(find.text(FaStrings.speakAddress), findsOneWidget);
    expect(tester.takeException(), isNull);
  });

  RegistrationDraft completeDraft() {
    final now = DateTime(2026, 12, 2, 10);
    return RegistrationDraft(
      id: 'd',
      createdAt: now,
      updatedAt: now,
      currentStep: WizardStep.review,
      fullName: 'علی صفی',
      video: VideoVerification(filePath: '/missing.mp4', scriptText: 'متن', recordedAt: now, durationSeconds: 30),
      documents: {
        for (final t in DocumentType.values.where((t) => t.isRequired))
          t: CapturedDocument(type: t, filePath: '/missing.jpg', capturedAt: now, source: MediaSource.camera),
      },
      contact: const ContactInfo(
        address: 'اصفهان، خیابان چهارباغ، کوچه ۱۲، پلاک ۴',
        postalCode: '8174673441',
        landline: '03132223344',
        mobile: '09123456789',
        mobileVerified: true,
      ),
      lineage: const LineageSelection(
          familyId: 'safi', grandfatherId: 'safi-g0', fatherId: 'safi-g0-f0', confirmed: true),
    );
  }

  testWidgets('review → submit → success with tracking code → demo panel lists it', (tester) async {
    final store = MemoryStore()..draft = completeDraft();
    await _pumpApp(tester, store);
    await _tap(tester, find.text(FaStrings.continueDraft));
    expect(find.text(FaStrings.stepProgress(WizardStep.review)), findsOneWidget);
    await _tap(tester, find.text(FaStrings.submitFinal));
    await _tap(tester, find.text(FaStrings.submitConfirmYes));
    expect(find.text(FaStrings.successTitle), findsOneWidget);
    expect(find.text('۱۴۰۵۰۹۱۱-۱۲۳۴۵۶'), findsOneWidget);
    expect(store.registrations, hasLength(1));
    expect(store.nodes.where((n) => n.registrationId != null), hasLength(1));

    await _tap(tester, find.text(FaStrings.backToHome));
    await _tap(tester, find.text(FaStrings.demoPanelButton));
    expect(find.text('علی صفی'), findsOneWidget);
    await _tap(tester, find.text('علی صفی'));
    expect(find.text(FaStrings.positionInTree), findsOneWidget);
  });

  for (final size in const [Size(390, 844), Size(820, 1180), Size(1366, 1024)]) {
    testWidgets('every step renders without overflow at ${size.width.toInt()}x${size.height.toInt()}',
        (tester) async {
      for (final step in WizardStep.values) {
        final d = completeDraft().copyWith(currentStep: step);
        final store = MemoryStore()..draft = d;
        await _pumpApp(tester, store, size: size);
        await _tap(tester, find.text(FaStrings.continueDraft));
        expect(find.text(FaStrings.stepProgress(step)), findsOneWidget);
        final ex = tester.takeException();
        if (ex is FlutterError) debugPrint(ex.toStringDeep());
        expect(ex, isNull, reason: '$step at $size');
        await tester.pumpWidget(const SizedBox());
      }
    });
  }
}
