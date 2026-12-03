import '../../domain/entities/entities.dart';
import '../../domain/validators/digit_normalizer.dart';
import '../../domain/validators/validators.dart';
import '../platform/permission_service.dart';

/// Every user-facing sentence of the app, in polite and plain Persian.
///
/// Centralizing the text keeps the tone consistent, makes review by native
/// speakers easy and prevents English/technical words from leaking into the
/// UI. (A future multi-language build can move these to ARB files.)
class FaStrings {
  const FaStrings._();

  static const appTitle = 'ثبت هویت و شجره‌نامه خانوادگی';

  // ------------------------------------------------------------- common --
  static const back = 'بازگشت به مرحله قبل';
  static const continueText = 'ادامه';
  static const cancel = 'انصراف';
  static const close = 'بستن';
  static const yes = 'بله';
  static const no = 'خیر';
  static const edit = 'ویرایش';
  static const listenGuide = 'شنیدن راهنما';
  static const stopGuide = 'توقف راهنما';
  static const savedAutomatically = 'اطلاعات شما به‌صورت خودکار ذخیره می‌شود.';
  static const genericError =
      'متأسفانه مشکلی پیش آمد. لطفاً نگران نباشید؛ اطلاعات شما محفوظ است. دوباره تلاش کنید.';
  static const loading = 'لطفاً کمی صبر کنید…';
  static const done = 'انجام شد';
  static const optional = 'اختیاری';
  static const required = 'الزامی';

  // ------------------------------------------------------------ welcome --
  static const welcomeTitle = 'خوش آمدید';
  static const welcomeBody =
      'در چند مرحلهٔ ساده، هویت خود را تأیید می‌کنید و به شجره‌نامهٔ خانوادگی خود می‌پیوندید.\n'
      'عجله نکنید؛ هر زمان خواستید می‌توانید به مرحلهٔ قبل برگردید و اطلاعات شما پاک نمی‌شود.';
  static const welcomeStepsTitle = 'مراحل ثبت‌نام';
  static const startRegistration = 'شروع ثبت‌نام';
  static const continueDraft = 'ادامهٔ ثبت‌نام قبلی';
  static const startOverConfirmTitle = 'شروع ثبت‌نام جدید؟';
  static const startOverConfirmBody =
      'اطلاعات ثبت‌نام نیمه‌تمام قبلی پاک می‌شود. آیا مطمئن هستید؟';
  static const startOverConfirmYes = 'بله، از نو شروع شود';
  static const startNewInstead = 'شروع ثبت‌نام جدید';
  static const demoPanelButton = 'مشاهده پرونده‌های ثبت‌شده (حالت دمو)';
  static const welcomeGuide =
      'سلام، خوش آمدید. برای شروع، دکمهٔ بزرگ آبی رنگ «شروع ثبت‌نام» را لمس کنید. '
      'در هر صفحه می‌توانید با دکمهٔ «شنیدن راهنما» توضیحات را بشنوید.';

  // ------------------------------------------------------------- steps ---
  static String stepTitle(WizardStep step) => switch (step) {
        WizardStep.video => 'ویدیوی تأیید هویت',
        WizardStep.documents => 'تصویر مدارک هویتی',
        WizardStep.contact => 'نشانی و اطلاعات تماس',
        WizardStep.familyTree => 'پیوستن به شجره‌نامه',
        WizardStep.review => 'بازبینی و ثبت نهایی',
      };

  static String stepProgress(WizardStep step) =>
      'مرحله ${DigitNormalizer.persianNumber(step.index + 1)} از ${DigitNormalizer.persianNumber(WizardStep.values.length)}: ${stepTitle(step)}';

  static String stepGuide(WizardStep step) => switch (step) {
        WizardStep.video =>
          'در این مرحله یک ویدیوی کوتاه سی ثانیه‌ای از شما ضبط می‌شود. ابتدا نام و نام خانوادگی خود را بنویسید. '
              'سپس آیپد را روی پایه یا میز قرار دهید، به دوربین بالای صفحه نگاه کنید و دکمهٔ «شروع ضبط ویدیو» را بزنید. '
              'متن بزرگ بالای صفحه را با صدای بلند و آرام بخوانید.',
        WizardStep.documents =>
          'در این مرحله از صفحه‌های شناسنامه و کارت ملی خود عکس می‌گیرید. '
              'برای هر مدرک می‌توانید با دوربین عکس بگیرید یا عکسی را که از قبل دارید انتخاب کنید. '
              'بهتر است مدرک را روی یک میز صاف و در نور کافی قرار دهید.',
        WizardStep.contact =>
          'در این مرحله نشانی منزل و شماره‌های تماس خود را وارد می‌کنید. '
              'اگر نوشتن نشانی برایتان سخت است، دکمهٔ «گفتن آدرس با صدا» را بزنید و نشانی را بگویید.',
        WizardStep.familyTree =>
          'در این مرحله خاندان خود را از میان پنج خاندان انتخاب می‌کنید. سپس پدربزرگ و پدر خود را از فهرست برگزینید. '
              'اگر نام پدر یا پدربزرگتان در فهرست نیست، دکمهٔ «نام پدر یا پدربزرگم در لیست نیست» را بزنید.',
        WizardStep.review =>
          'همهٔ اطلاعات شما در این صفحه نمایش داده شده است. با آرامش آن‌ها را بررسی کنید. '
              'اگر چیزی نیاز به اصلاح دارد، دکمهٔ «ویرایش» کنار همان بخش را بزنید. در پایان، دکمهٔ «ثبت نهایی اطلاعات» را بزنید.',
      };

  // ------------------------------------------------------- step 1 video --
  static const fullNameLabel = 'نام و نام خانوادگی';
  static const fullNameHint = 'مثلاً: محمدرضا صفی';
  static const videoPrepTitle = 'آماده‌سازی برای ضبط ویدیو';
  static const videoPrepTips = [
    'آیپد را روی پایه یا میز بگذارید تا مجبور نباشید آن را در دست نگه دارید.',
    'در جای روشن و آرام بنشینید؛ نور از روبه‌رو به صورت شما بتابد.',
    'هنگام خواندن متن، به دوربین بالای صفحه نگاه کنید.',
    'ضبط فقط زمانی شروع می‌شود که خودتان دکمه را بزنید.',
  ];
  static const scriptPreviewTitle = 'متنی که باید بخوانید:';
  static const startRecording = 'شروع ضبط ویدیو';
  static const stopRecording = 'پایان ضبط';
  static const recordingNow = 'در حال ضبط';
  static const lookAtCamera = 'لطفاً به دوربین بالای صفحه نگاه کنید و این متن را بخوانید:';
  static String secondsLeft(int s) => '${DigitNormalizer.persianNumber(s)} ثانیه باقی مانده';
  static const getReady = 'آماده شوید…';
  static const reviewVideoTitle = 'ویدیوی ضبط‌شده را ببینید';
  static const videoOk = 'ویدیو خوب است، ادامه';
  static const reRecord = 'ضبط مجدد';
  static const play = 'پخش';
  static const pause = 'توقف';
  static const videoRecordedTitle = 'ویدیوی شما ذخیره شده است';
  static const videoRecordedBody = 'می‌توانید آن را دوباره ببینید یا اگر خواستید از نو ضبط کنید.';
  static const watchVideo = 'دیدن ویدیو';
  static const videoRequired = 'لطفاً ابتدا ویدیوی تأیید هویت را ضبط کنید.';

  static String verificationScript(String fullName, String shamsiDate) {
    final name = fullName.trim().isEmpty ? '[نام و نام خانوادگی]' : fullName.trim();
    return 'اینجانب $name در تاریخ $shamsiDate، صحت مدارک و اطلاعات هویتی ارسالی خود را تایید می‌نمایم.';
  }

  // ---------------------------------------------------- step 2 documents --
  static String documentTitle(DocumentType t) => switch (t) {
        DocumentType.birthCertificateFirstPage => 'صفحه اول شناسنامه',
        DocumentType.birthCertificateSecondPage => 'صفحه دوم شناسنامه',
        DocumentType.birthCertificateLastPage => 'صفحه آخر شناسنامه',
        DocumentType.nationalCardFront => 'کارت ملی (روی کارت)',
        DocumentType.nationalCardBack => 'کارت ملی (پشت کارت)',
      };

  static String documentSubtitle(DocumentType t) => switch (t) {
        DocumentType.birthCertificateFirstPage => 'مشخصات فردی',
        DocumentType.birthCertificateSecondPage => 'ازدواج و فرزندان',
        DocumentType.birthCertificateLastPage => 'توضیحات',
        DocumentType.nationalCardFront => 'طرف دارای عکس و شمارهٔ ملی',
        DocumentType.nationalCardBack => 'این مورد اختیاری است',
      };

  static const docsIntro = 'برای هر مدرک، یکی از دو روش زیر را انتخاب کنید. عجله نکنید.';
  static const takePhoto = 'عکاسی با دوربین';
  static const pickFromGallery = 'انتخاب از گالری / فایل‌ها';
  static const docCaptured = 'تصویر ثبت شد';
  static const docNotCaptured = 'هنوز تصویری ثبت نشده';
  static const changePhoto = 'تغییر تصویر';
  static const capture = 'گرفتن عکس';
  static const alignDocument = 'مدرک را داخل کادر سفید قرار دهید';
  static const holdSteady = 'آیپد را ثابت نگه دارید یا مدرک را روی میز بگذارید';
  static const legibilityQuestion = 'آیا نوشته‌های این عکس کاملاً واضح و خوانا است؟';
  static const legibilityYes = 'بله، تایید و ادامه';
  static const legibilityNo = 'خیر، انتخاب مجدد';
  static const zoomHint = 'برای دیدن جزئیات می‌توانید با دو انگشت بزرگ‌نمایی کنید.';
  static const docsRequiredMissing = 'لطفاً تصویر همهٔ مدارک الزامی را ثبت کنید.';
  static String docsProgress(int done, int total) =>
      '${DigitNormalizer.persianNumber(done)} مدرک از ${DigitNormalizer.persianNumber(total)} مدرک الزامی ثبت شده است';
  static const savingPhoto = 'در حال ذخیرهٔ امن تصویر…';

  // ------------------------------------------------------ step 3 contact --
  static const addressLabel = 'آدرس دقیق منزل';
  static const addressHint = 'استان، شهر، خیابان، کوچه، پلاک، واحد';
  static const speakAddress = 'گفتن آدرس با صدا';
  static const listening = 'در حال شنیدن… لطفاً آدرس را بگویید';
  static const stopListening = 'پایان گفتن';
  static const postalCodeLabel = 'کد پستی (۱۰ رقم)';
  static const landlineLabel = 'شماره تلفن ثابت (همراه با کد شهر)';
  static const landlineHint = 'مثلاً ۰۳۱۳۲۲۲۳۳۴۴';
  static const mobileLabel = 'شماره تلفن همراه';
  static const mobileHint = 'مثلاً ۰۹۱۲۳۴۵۶۷۸۹';
  static String provinceOf(String province) => 'کد شهر مربوط به استان $province است';
  static const sendOtp = 'ارسال کد تایید';
  static const mobileVerified = 'شمارهٔ همراه تایید شد';
  static const mobileNotVerified = 'لطفاً شمارهٔ همراه را با کد تایید، تأیید کنید.';
  static const otpTitle = 'تایید شمارهٔ همراه';
  static String otpBody(String mobile) =>
      'یک کد ۵ رقمی به شمارهٔ ${DigitNormalizer.toPersian(mobile)} پیامک شد. لطفاً آن را وارد کنید.';
  static const otpDemoHint = 'حالت نمایشی: کد تایید ۱۲۳۴۵ است.';
  static const otpLabel = 'کد تایید';
  static const otpConfirm = 'تایید کد';
  static String otpResendIn(int s) => 'ارسال دوباره تا ${DigitNormalizer.persianNumber(s)} ثانیهٔ دیگر';
  static const otpResend = 'ارسال دوبارهٔ کد';
  static const otpResent = 'کد تایید دوباره ارسال شد.';
  static const contactIncomplete = 'لطفاً همهٔ موارد این صفحه را به‌درستی تکمیل کنید.';

  // ---------------------------------------------------- step 4 family -----
  static const chooseFamily = 'خاندان خود را انتخاب کنید';
  static const chooseGrandfather = 'پدربزرگ (پدرِ پدر) خود را انتخاب کنید';
  static const chooseFather = 'پدر خود را انتخاب کنید';
  static const confirmAttachTitle = 'تأیید جایگاه شما در شجره‌نامه';
  static String familyTitle(String surname) => 'خاندان $surname';
  static String membersCount(int n) => '${DigitNormalizer.persianNumber(n)} نفر ثبت‌شده';
  static const searchName = 'جستجوی نام';
  static const searchHint = 'بخشی از نام را بنویسید';
  static const noSearchResult = 'نامی با این مشخصات پیدا نشد.';
  static const notInList = 'نام پدر یا پدربزرگم در لیست نیست';
  static const notInListTitle = 'افزودن نام جدید';
  static const notInListBody =
      'نگران نباشید. نام را بنویسید تا به‌صورت «در انتظار تایید» به شجره‌نامه اضافه شود. '
      'بعداً کارشناس آن را بررسی می‌کند.';
  static const fatherNameLabel = 'نام و نام خانوادگی پدر';
  static const grandfatherNameLabel = 'نام و نام خانوادگی پدربزرگ (اختیاری)';
  static const addPendingName = 'افزودن و ادامه';
  static const pendingApproval = 'در انتظار تایید';
  static const you = 'شما';
  static String attachAsChildOf(String father) => 'من فرزند «$father» هستم';
  static const attachConfirmButton = 'بله، مرا به این شاخه متصل کن';
  static const changeSelection = 'تغییر انتخاب';
  static const attachedDone = 'جایگاه شما در شجره‌نامه مشخص شد.';
  static const showFullTree = 'نمایش بزرگ شجره‌نامه';
  static const treePreviewTitle = 'نمایش شجره‌نامه';
  static const treeEmpty = 'پس از انتخاب خاندان، شجره‌نامه اینجا نمایش داده می‌شود.';
  static const lineagePath = 'مسیر نسب شما';
  static const familyIncomplete = 'لطفاً جایگاه خود را در شجره‌نامه انتخاب و تأیید کنید.';
  static const chosenFamily = 'خاندان انتخاب‌شده';
  static const chosenGrandfather = 'پدربزرگ';
  static const chosenFather = 'پدر';
  static const grandfatherSkipped = 'بدون پدربزرگ';
  static const legendPath = 'مسیر نسب';
  static const legendPending = 'در انتظار تایید';
  static const legendYou = 'شما';
  static String moreHidden(int n) => '${DigitNormalizer.persianNumber(n)} نفر دیگر';

  // ------------------------------------------------------ step 5 review --
  static const reviewIntro = 'لطفاً اطلاعات زیر را با دقت بررسی کنید.';
  static const sectionVideo = 'ویدیوی تأیید هویت';
  static const sectionDocuments = 'مدارک هویتی';
  static const sectionContact = 'نشانی و تماس';
  static const sectionFamily = 'جایگاه در شجره‌نامه';
  static const submitFinal = 'ثبت نهایی اطلاعات';
  static const submitting = 'در حال ثبت اطلاعات…';
  static const submitConfirmTitle = 'ثبت نهایی؟';
  static const submitConfirmBody =
      'پس از ثبت نهایی، پرونده برای بررسی ارسال می‌شود. آیا همه چیز درست است؟';
  static const submitConfirmYes = 'بله، ثبت شود';
  static const reviewIncomplete = 'برخی بخش‌ها هنوز کامل نشده‌اند. لطفاً دکمهٔ «ویرایش» کنار آن بخش را بزنید.';
  static const notCompleted = 'تکمیل نشده';
  static String recordedOn(String date) => 'ضبط‌شده در $date';

  // ------------------------------------------------------------ success --
  static const successTitle = 'اطلاعات شما با موفقیت ثبت شد';
  static const successBody =
      'از همراهی و حوصلهٔ شما سپاسگزاریم. پرونده‌تان با دقت بررسی خواهد شد و نتیجه از طریق پیامک به شما اطلاع داده می‌شود.';
  static const trackingCode = 'کد پیگیری';
  static const trackingCodeNote = 'لطفاً این کد را یادداشت کنید یا از صفحه عکس بگیرید.';
  static const backToHome = 'بازگشت به صفحهٔ اصلی';
  static const successGuide = 'اطلاعات شما با موفقیت ثبت شد. کد پیگیری روی صفحه نمایش داده شده است.';

  // --------------------------------------------------------------- demo --
  static const demoTitle = 'پرونده‌های ثبت‌شده روی این دستگاه';
  static const demoSubtitle = 'این بخش ویژهٔ ارائه‌دهنده است و برای کاربران نمایش داده نمی‌شود.';
  static const demoEmpty = 'هنوز پرونده‌ای روی این دستگاه ثبت نشده است.';
  static const demoNewRegistration = 'شروع ثبت‌نام جدید';
  static const demoWipe = 'پاک کردن داده‌های دمو';
  static const demoWipeTitle = 'پاک کردن همهٔ داده‌ها؟';
  static const demoWipeBody =
      'همهٔ پرونده‌ها، عکس‌ها و ویدیوهای ثبت‌شده روی این آیپد برای همیشه پاک می‌شوند و شجره‌نامه به حالت اولیه برمی‌گردد. این کار قابل بازگشت نیست.';
  static const demoWipeConfirm = 'بله، همه پاک شود';
  static const demoWiped = 'همهٔ داده‌های دمو پاک شد.';
  static const demoDetails = 'جزئیات پرونده';
  static String submittedOn(String date) => 'ثبت‌شده در $date';
  static const openFullSize = 'برای دیدن اندازهٔ کامل، روی تصویر بزنید';
  static const positionInTree = 'جایگاه در شجره‌نامه';
  static const registeredBadge = 'ثبت‌نام‌شده';

  // -------------------------------------------------------- permissions --
  static String permissionTitle(PermissionKind k) => switch (k) {
        PermissionKind.camera => 'اجازهٔ استفاده از دوربین',
        PermissionKind.microphone => 'اجازهٔ استفاده از میکروفون',
        PermissionKind.speech => 'اجازهٔ تشخیص گفتار',
        PermissionKind.photos => 'اجازهٔ دسترسی به عکس‌ها',
      };

  static String permissionWhy(PermissionKind k) => switch (k) {
        PermissionKind.camera =>
          'برای ضبط ویدیوی تأیید هویت و عکس گرفتن از مدارک، برنامه به دوربین نیاز دارد. تصاویر فقط داخل همین برنامه نگه‌داری می‌شوند.',
        PermissionKind.microphone =>
          'برای ضبط صدای شما در ویدیو و گفتن آدرس با صدا، برنامه به میکروفون نیاز دارد.',
        PermissionKind.speech => 'برای تبدیل گفتهٔ شما به نوشته، برنامه به تشخیص گفتار نیاز دارد.',
        PermissionKind.photos => 'برای انتخاب عکس مدارک از گالری، برنامه به عکس‌ها دسترسی نیاز دارد.',
      };

  static const permissionDenied =
      'این اجازه قبلاً داده نشده است. لطفاً دکمهٔ زیر را بزنید، در صفحهٔ تنظیمات این اجازه را روشن کنید و سپس به برنامه برگردید.';
  static const openSettings = 'باز کردن تنظیمات';
  static const tryAgain = 'تلاش دوباره';
  static const cameraUnavailable =
      'دوربین در دسترس نیست. اگر برنامهٔ دیگری از دوربین استفاده می‌کند، آن را ببندید و دوباره تلاش کنید.';
  // Demo-only fallback: debug builds on a device without a camera (Simulator).
  static const demoPickVideo = 'انتخاب ویدیو از گالری';
  static const demoVideoHint =
      'نسخهٔ نمایشی: این دستگاه دوربین ندارد (مثلاً شبیه‌ساز روی مک). برای ادامهٔ نمایش می‌توانید یک ویدیوی آماده را از گالری انتخاب کنید. این گزینه در نسخهٔ نهایی وجود ندارد.';
  static const demoVideoPickFailed = 'انتخاب ویدیو انجام نشد. لطفاً دوباره تلاش کنید.';
  static const speechUnavailable =
      'تشخیص گفتار فارسی روی این دستگاه در دسترس نیست. می‌توانید از دکمهٔ میکروفون روی صفحه‌کلید آیپد استفاده کنید یا آدرس را بنویسید.';
  static const speechNoResult = 'صدایی شنیده نشد. لطفاً دوباره دکمه را بزنید و آدرس را آرام و واضح بگویید.';
  static const ttsUnavailable =
      'صدای فارسی روی این دستگاه نصب نیست؛ متن راهنما را برایتان نمایش می‌دهیم.';

  // --------------------------------------------------------- validation --
  static String validation(ValidationError e) => switch (e) {
        ValidationError.required => 'لطفاً این قسمت را تکمیل کنید.',
        ValidationError.nameTooShort => 'لطفاً نام و نام خانوادگی را کامل بنویسید (مثلاً: علی صفی).',
        ValidationError.nameHasDigits => 'نام نباید عدد داشته باشد.',
        ValidationError.addressTooShort => 'لطفاً آدرس را کامل‌تر بنویسید یا بگویید.',
        ValidationError.postalCodeLength => 'کد پستی باید دقیقاً ۱۰ رقم باشد.',
        ValidationError.postalCodeInvalid => 'این کد پستی معتبر به نظر نمی‌رسد. لطفاً دوباره بررسی کنید.',
        ValidationError.landlineLength => 'شمارهٔ ثابت همراه با کد شهر باید ۱۱ رقم باشد.',
        ValidationError.landlineMustStartWithZero => 'شمارهٔ ثابت باید با کد شهر و صفر شروع شود (مثلاً ۰۲۱).',
        ValidationError.landlineUnknownAreaCode => 'کد شهر وارد‌شده شناخته نشد. لطفاً کد شهر را بررسی کنید.',
        ValidationError.mobileLength => 'شمارهٔ همراه باید ۱۱ رقم باشد.',
        ValidationError.mobileMustStartWith09 => 'شمارهٔ همراه باید با ۰۹ شروع شود.',
        ValidationError.otpLength => 'کد تایید باید ۵ رقم باشد.',
        ValidationError.otpWrong => 'کد وارد‌شده درست نیست. لطفاً دوباره بررسی کنید.',
      };
}
