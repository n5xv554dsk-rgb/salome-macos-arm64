# Elderly-First Identity Verification & Family Tree (Flutter)

An offline Flutter app for **identity verification, document capture and family-tree registration**, designed for users aged 65–85.

- **Phase 1 (now):** runs fully offline on a single physical **iPad**. It needs no server, network or account.
- **Phase 2 (later):** the same codebase builds for **Android** phones and tablets and talks to a REST API. You swap the repository bindings in `lib/main.dart`; the UI and business logic stay the same.

All UI is **Persian (`fa-IR`), RTL, set in Vazirmatn**, with Shamsi dates and Persian digits. Code and docs are in English.

| Welcome | Step 1 – video preparation |
|---|---|
| ![](docs/screenshots/01_welcome.png) | ![](docs/screenshots/02_video_prep.png) |
| **Step 4 – lineage highlighted (iPad landscape)** | **Step 4 – father & grandfather not in list (pending)** |
| ![](docs/screenshots/06_family_done.png) | ![](docs/screenshots/07_family_pending.png) |
| **Step 2 – one document per screen** | **Step 3 – contact (iPad portrait)** |
| ![](docs/screenshots/03_documents.png) | ![](docs/screenshots/04_contact.png) |

---

## 1. Design decisions: User Thinking & Critical Thinking

### 1.1 User Thinking (65–85 year-olds on an iPad)

| Barrier | Decision in the code |
|---|---|
| A heavy iPad is hard to hold steady over a document | Each document offers **«عکاسی با دوربین»** and **«انتخاب از گالری / فایل‌ها»** as equal choices. The camera screen shows a frame shaped like the document (ID-1 card ratio or 3:4 booklet page) plus the hint «آیپد را ثابت نگه دارید یا مدرک را روی میز بگذارید». |
| iPad on a stand, in portrait or landscape, while recording | The teleprompter is pinned to the **top edge**, near the front camera, in both orientations. Portrait stacks preview and controls; landscape puts them side by side. |
| Recording that starts by surprise causes panic | Recording happens only after a calm preparation screen. The user taps «شروع ضبط ویدیو», then gets a visible **۳-۲-۱ «آماده شوید…»** countdown. There is no auto-start. |
| Reduced vision | Body text is 20–22 sp, titles 24–36 sp, teleprompter 34–38 sp. Text/background pairs meet **WCAG AAA (≥ 7:1)**. Every icon has a Persian label. State never relies on color alone: icons and words such as «در انتظار تایید» carry it too. |
| Slow reading | **«شنیدن راهنما»** is on every step (TTS, `fa-IR`, slowed rate). If no Persian voice is installed, the same text opens in a large dialog instead of being read out by an English voice. |
| Fear of irreversible mistakes | **Auto-save** after every keystroke or capture. **«بازگشت به مرحله قبل»** keeps all data. Destructive actions need a large confirmation dialog. Review has a **«ویرایش»** button for each section. |
| Hard-to-use pinch-zoom trees | A **guided selector** (family → grandfather → father → confirm) sits next to a **live tree** that draws only the relevant branch. Nodes shrink to fit, so panning is never needed. On narrow screens a single tap opens «نمایش بزرگ شجره‌نامه». |
| Long address typing | **«گفتن آدرس با صدا»** (speech-to-text in `fa`). It appends to existing text and pauses only after 6 s of silence, so slower speakers aren't cut off. |
| Disabled buttons give no feedback | The «ادامه» button is never silently disabled. Tapping it explains in Persian what is still missing. |
| Large iPad canvas | Forms are centered with a **max width of 720 px**. Wide layouts (≥ 1000 px) put the form and guidance, or the selector and tree, **side by side**. Narrow screens stack to one column, ready for Android phones. |
| Larger system text | The text scale follows iPadOS but is clamped to 1.0–1.5×, the range the layouts were tested for. |

### 1.2 Critical Thinking (security, resilience, edge cases)

| Risk | Mitigation |
|---|---|
| Identity media leaking on a shared demo iPad | Nothing is ever written to Apple Photos. `NSPhotoLibraryAddUsageDescription` is **intentionally absent**. Camera and picker temp files are **moved** into `<Documents>/secure_media/<draftId>/` and the temp copy is deleted. `UIFileSharingEnabled = false`, so the sandbox is hidden from the Files app. On Android, `allowBackup=false` and `data_extraction_rules.xml` exclude everything. |
| Wiping after a presentation | Demo panel → **«پاک کردن داده‌های دمو»** deletes all records and media, clears the temp/cache directory, and **re-seeds** the 5-family tree. |
| App closed, rotated, or interrupted by a call or notification | The draft (including the current step) is stored in **SQLite** with a 400 ms debounce, and flushed immediately on `inactive`/`paused`. On launch, «ادامهٔ ثبت‌نام قبلی» resumes. A corrupted draft is discarded instead of crashing. Final submission is a **single DB transaction**: registration, new tree nodes and draft deletion succeed or fail together. |
| Recording interrupted by backgrounding | The camera is released, the clip is discarded, and the user simply records again. `UIRequiresFullScreen` avoids iPadOS suspending the camera in Split View. |
| Permissions denied | Every resource has a Persian `Info.plist` text. When refused, `PermissionDeniedView` explains why and shows **«باز کردن تنظیمات»** (`openAppSettings`) and **«تلاش دوباره»**. Denial is detected from the camera/speech plugins themselves, so it works whether `permission_handler` is integrated via CocoaPods or Swift Package Manager. The gallery uses PHPicker (`requestFullMetadata: false`), which needs no library permission. |
| Persian speech or voice unavailable on the iPad | Locales are probed for `fa*`. If none is found, the app shows a polite message (use the keyboard mic, or type) and never falls back to recognising Persian as English. |
| Mixed digits (`۰-۹`, `٠-٩`, `0-9`) | `DigitNormalizer` converts input to Latin for validation and storage, and to Persian for display. Number fields display Persian digits as you type, grouped like `۸۱۷۴۶ - ۷۳۴۴۱`. The bundled Vazirmatn *FD* font draws any stray Latin digit with Persian glyphs as a backup. |
| Validation | Postal code: 10 digits following the Iranian pattern. Landline: `0` + known provincial area code + 8 digits (11 total), showing the province, e.g. «اصفهان». Mobile: `09…` (11 digits), also accepting `+98`/`0098`/`9…`. OTP: 5 digits. |
| Father or grandfather missing from the tree | **«نام پدر یا پدربزرگم در لیست نیست»** creates **pending** nodes (`در انتظار تایید`), drawn with dashed amber borders. The user's own node is always pending until an administrator approves it, so nobody hits a dead end. |
| Raw errors shown to users | Every failure maps to a Persian sentence in `FaStrings`. No exception text, error code or English word reaches the UI. |
| Dates | `shamsi_date` + `JalaliFormatter`, e.g. «۱۱ آذر ۱۴۰۵». Tracking codes are digits only (`YYYYMMDD-NNNNNN` in Shamsi) so they can be read aloud, e.g. «۱۴۰۵۰۹۱۱-۴۸۳۹۲۰». |

---

## 2. Project structure (Clean Architecture + Riverpod)

```
elderly_identity_app/
├── pubspec.yaml
├── assets/fonts/                 Vazirmatn-FD (Regular/Medium/Bold/ExtraBold) + OFL.txt
├── ios/Runner/Info.plist         Persian usage descriptions, privacy flags
├── ios/Podfile                   permission_handler macros (CocoaPods path)
├── android/app/src/main/AndroidManifest.xml (+ res/xml/data_extraction_rules.xml)
├── lib/
│   ├── main.dart                 Composition root: binds repositories (offline now, REST later)
│   ├── app.dart                  MaterialApp, fa-IR locale, RTL, theme, lifecycle auto-save
│   ├── core/
│   │   ├── l10n/fa_strings.dart  Every user-facing Persian sentence
│   │   ├── theme/app_theme.dart  AAA palette, large type, 64 dp buttons (Material 3)
│   │   ├── layout/adaptive.dart  FormContainer (720 px), SideBySide, breakpoints
│   │   ├── platform/             tts_service, speech_service, permission_service
│   │   └── utils/jalali_formatter.dart
│   ├── domain/                   Pure Dart: no Flutter, no I/O
│   │   ├── entities/entities.dart          Draft, documents, contact, lineage, nodes, registration
│   │   ├── repositories/repositories.dart  Contracts (Draft, FamilyTree, Registration, Media, DemoData)
│   │   ├── validators/           digit_normalizer.dart, validators.dart
│   │   └── services/             family_tree_logic.dart (preview + attachment), id_and_tracking.dart
│   ├── data/
│   │   ├── models/json_mappers.dart        Entity ⇄ JSON / SQLite rows (future API payloads)
│   │   ├── seed/family_seed.dart           The 5 families, 3 generations of demo branches
│   │   ├── datasources/local/              local_database.dart (sqflite), media_storage.dart (sandbox)
│   │   ├── datasources/remote/registration_api.dart   Phase 2 REST contract
│   │   └── repositories/local_repositories.dart
│   └── presentation/
│       ├── providers/providers.dart        Riverpod DI + DraftController (auto-save)
│       ├── widgets/                        elderly_widgets, family_tree_view (CustomPainter), media_widgets
│       └── screens/
│           ├── welcome/                    Welcome + presenter entry
│           ├── wizard/                     WizardScreen, StepHeader, WizardNavBar
│           ├── steps/                      video, documents, contact, family_tree, review
│           ├── capture/                    teleprompter recorder, document camera, legibility check
│           ├── success/                    Tracking-code confirmation
│           └── demo/                       Stakeholder panel + dossier detail
└── test/                                   36 tests (validators, tree logic, JSON, widget flows, overflow sweep)
```

**Moving to Phase 2:** implement `RegistrationRepository` / `FamilyTreeRepository` / `MediaRepository` on top of `RegistrationApi`, then change the overrides in `main.dart`. Widgets depend only on the providers and domain contracts.

### Workflow summary

| Step | What happens |
|---|---|
| Welcome | Start or resume a draft. Small corner button «مشاهده پرونده‌های ثبت‌شده (حالت دمو)». |
| 1. Video | Name field → live script with today's Shamsi date → full-screen recorder (front camera, teleprompter at the top, 30 s countdown and progress bar, «پایان ضبط») → playback with «ویدیو خوب است، ادامه» / «ضبط مجدد». |
| 2. Documents | One sub-screen per document: birth certificate pages 1, 2 and last; national card front; back of the card (optional). Schematic guide, camera with alignment frame or gallery, then «آیا نوشته‌های این عکس کاملاً واضح و خوانا است؟». |
| 3. Contact | Multi-line address with voice input, grouped postal code, landline with province hint, mobile with offline OTP (demo code **12345**, 60 s resend timer). |
| 4. Family tree | Pick one of صفی / منجمی / فقیه ایمانی / تجویدی / بانک → grandfather (searchable) → father → «بله، مرا به این شاخه متصل کن». Live `CustomPainter` tree highlights the path. |
| 5. Review | Playable video thumbnail, document thumbnails, contacts and tree, each with «ویرایش» → «ثبت نهایی اطلاعات» → confirmation → tracking code. |
| Demo panel | List of dossiers → video playback, full-size zoomable documents, the dossier's position in the tree. Also «شروع ثبت‌نام جدید» and «پاک کردن داده‌های دمو». |

---

## 3. Running on a physical iPad (free Apple ID)

**Requirements:** a Mac with **Xcode 16+** and **Flutter stable 3.50+**. The project imports `package:material_ui`, which is where Material lives since Flutter 3.47. Also an iPad on **iPadOS 15+** and a USB / USB-C cable.

```bash
# 1. Get dependencies
cd elderly_identity_app
flutter pub get
flutter test                      # optional: 36 tests should pass

# 2. Open the iOS project in Xcode once to set up signing
open ios/Runner.xcworkspace
```

In Xcode:

1. **Xcode ▸ Settings ▸ Accounts** → **+** → sign in with your (free) Apple ID.
2. Select the **Runner** target ▸ **Signing & Capabilities** → tick *Automatically manage signing*. Under **Team**, pick "*Your Name (Personal Team)*".
3. Change **Bundle Identifier** to something unique, e.g. `ir.yourname.identitydemo`. Free accounts can't reuse IDs that others have taken.
4. Connect the iPad with the cable, unlock it, and tap **Trust This Computer**.
5. On the iPad: **Settings ▸ Privacy & Security ▸ Developer Mode → On**, then restart when asked.

Back in Terminal:

```bash
flutter devices                   # the iPad should be listed
flutter run --release             # release build: smooth, and it keeps running after you unplug
```

6. The first launch is blocked with "Untrusted Developer". On the iPad, go to **Settings ▸ General ▸ VPN & Device Management** ▸ your Apple ID ▸ **Trust**. Then launch the app again from the Home Screen.

**Recommended iPad settings for the demo**

- Persian voice for «شنیدن راهنما»: **Settings ▸ Accessibility ▸ Spoken Content ▸ Voices ▸ Persian**, and download a voice. Without it, the app shows the guide as large text instead.
- Optionally add a Persian keyboard: **Settings ▸ General ▸ Keyboard ▸ Keyboards ▸ Add ▸ Persian**. Persian dictation availability depends on the iPadOS version; the app detects this and tells the user politely if it's missing.
- Use **Guided Access** (Accessibility ▸ Guided Access) to lock the iPad to the app during user tests.

**Good to know**

- Apps signed with a free Apple ID **expire after 7 days**. Re-run `flutter run --release` to refresh.
- `permission_handler` under **CocoaPods** reads the macros in `ios/Podfile`. Under **Swift Package Manager** it reads the same set from `Info.plist`. If you change either, delete `~/Library/Developer/Xcode/DerivedData` once. The app's camera and speech flows work either way, because they detect denial through the plugins themselves.
- After the presentation, use **Demo panel ▸ «پاک کردن داده‌های دمو»**. Deleting the app also removes everything, since all data lives in its sandbox.

### Running on a Mac in the iPad Simulator (no iPad needed)

The Simulator has **no camera**. To get past step 1 there, debug builds show a demo-only button on the recorder, «انتخاب ویدیو از گالری», but only when the device has no camera. It never appears in a `--release` build, so a real iPad demo is unaffected. Documents already accept gallery photos.

```bash
git clone -b claude/flutter-identity-verification-elderly-rkjbxv https://github.com/n5xv554dsk-rgb/salome-macos-arm64.git
cd salome-macos-arm64/elderly_identity_app
flutter pub get
open -a Simulator                 # then File ▸ Open Simulator ▸ pick an iPad
flutter devices                   # copy the iPad simulator's id
flutter run -d <simulator-id>     # debug build (the Simulator cannot run release builds)
```

Prepare the media once:

1. **A video for step 1:** on the iMac, open **QuickTime Player ▸ File ▸ New Movie Recording** and record yourself reading the script for up to 30 seconds. Save it, then **drag the file onto the Simulator window**; it is added to the Simulator's Photos.
2. **Document photos for step 2:** drag a few photos or scans onto the Simulator window the same way. The Simulator's Photos also has some sample pictures.
3. In the app: **step 1 ▸ «شروع ضبط ویدیو» ▸ «انتخاب ویدیو از گالری»**, then review and accept as usual. In **step 2**, use «انتخاب از گالری».

Persian text-to-speech and dictation depend on the voices installed on the Mac, so the app may fall back to its large-text guide and typed address. The demo OTP is **12345**. To hide the gallery button in a debug build too, add `--dart-define=DEMO_GALLERY_VIDEO=false`.

### Android (Phase 2 preview)

```bash
flutter run -d <android-device-id>
```

The manifest already declares camera, microphone, TTS/speech `<queries>`, RTL support and backup exclusions. Before shipping, wire a real `RegistrationApi`, replace the demo OTP, and handle `ImagePicker.retrieveLostData()` for low-memory Android devices.

---

## 4. Tests

```bash
flutter analyze   # No issues found
flutter test      # 36 tests
```

- **Domain:** digit normalization, postal/landline/mobile/OTP validators, seed integrity (exactly 5 families, 3 generations), tree preview and attachment planning (including pending ancestors), Jalali formatting, tracking-code format, JSON round-trip.
- **Widgets:** welcome is RTL; the name updates the teleprompter script and auto-saves; the guided family flow covers the "not in list" edge case; review → submit → tracking code → demo panel; every step renders with **no overflow** at phone (390×844), iPad portrait (820×1180) and iPad landscape (1366×1024); and with no camera (as in the Simulator) the recorder offers the demo gallery fallback at all three sizes.

Real camera recording, microphone, TTS and speech recognition need a real device, so they are not covered by the automated tests. Try them on the iPad.

Font: Vazirmatn by Saber Rastikerdar, SIL Open Font License 1.1 (`assets/fonts/OFL.txt`).
