import 'dart:async';

import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/layout/adaptive.dart';
import '../../../core/platform/permission_service.dart';
import '../../../core/platform/speech_service.dart';
import '../../../core/theme/app_theme.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../../domain/validators/validators.dart';
import '../../providers/providers.dart';
import '../../widgets/elderly_widgets.dart';
import '../wizard/wizard_screen.dart';

/// Demo-only OTP; the real code will come from the SMS gateway in Phase 2.
const kDemoOtp = '12345';

/// Step 3 — address (with Persian dictation) and contact numbers.
class ContactStep extends ConsumerStatefulWidget {
  const ContactStep({super.key});

  @override
  ConsumerState<ContactStep> createState() => _ContactStepState();
}

class _ContactStepState extends ConsumerState<ContactStep> {
  late final TextEditingController _address;
  late final TextEditingController _postal;
  late final TextEditingController _landline;
  late final TextEditingController _mobile;
  final _touched = <String>{};
  bool _attempted = false;
  bool _listening = false;
  bool _speechDenied = false;
  String _addressBeforeDictation = '';

  @override
  void initState() {
    super.initState();
    final c = ref.read(draftControllerProvider)!.contact;
    _address = TextEditingController(text: DigitNormalizer.toPersian(c.address));
    _postal = TextEditingController(text: PersianDigitsFormatter.format(c.postalCode, const [5, 5]));
    _landline = TextEditingController(text: DigitNormalizer.toPersian(c.landline));
    _mobile = TextEditingController(text: DigitNormalizer.toPersian(c.mobile));
  }

  @override
  void dispose() {
    if (_listening) ref.read(speechServiceProvider).stop();
    _address.dispose();
    _postal.dispose();
    _landline.dispose();
    _mobile.dispose();
    super.dispose();
  }

  bool _show(String field) => _attempted || _touched.contains(field);

  // ---------------------------------------------------------------- voice --
  Future<void> _toggleDictation() async {
    final speech = ref.read(speechServiceProvider);
    if (_listening) {
      await speech.stop();
      setState(() => _listening = false);
      return;
    }
    await ref.read(ttsServiceProvider).stop();
    _addressBeforeDictation = _address.text.trim();
    final result = await speech.start(
      onResult: (text, isFinal) {
        if (!mounted) return;
        final joined = [_addressBeforeDictation, text].where((s) => s.isNotEmpty).join('، ');
        _address.text = DigitNormalizer.toPersian(joined);
        _address.selection = TextSelection.collapsed(offset: _address.text.length);
        _saveAddress();
      },
      onDone: () {
        if (mounted) setState(() => _listening = false);
      },
    );
    if (!mounted) return;
    switch (result) {
      case SpeechStartResult.started:
        setState(() {
          _listening = true;
          _speechDenied = false;
        });
      case SpeechStartResult.permissionDenied:
        setState(() => _speechDenied = true);
      case SpeechStartResult.persianUnavailable:
        showGentleMessage(context, FaStrings.speechUnavailable);
      case SpeechStartResult.failed:
        showGentleMessage(context, FaStrings.speechNoResult);
    }
  }

  // ---------------------------------------------------------------- saving --
  void _saveAddress() => ref
      .read(draftControllerProvider.notifier)
      .updateContact((c) => c.copyWith(address: DigitNormalizer.toLatin(_address.text.trim())));

  void _savePostal() => ref
      .read(draftControllerProvider.notifier)
      .updateContact((c) => c.copyWith(postalCode: DigitNormalizer.digitsOnly(_postal.text)));

  void _saveLandline() => ref
      .read(draftControllerProvider.notifier)
      .updateContact((c) => c.copyWith(landline: DigitNormalizer.digitsOnly(_landline.text)));

  void _saveMobile() {
    final digits = DigitNormalizer.digitsOnly(_mobile.text);
    ref.read(draftControllerProvider.notifier).updateContact(
          // Changing the number always requires a fresh verification.
          (c) => c.copyWith(mobile: digits, mobileVerified: c.mobile == digits && c.mobileVerified),
        );
  }

  Future<void> _verifyMobile() async {
    final check = Validators.mobile(_mobile.text);
    if (!check.isValid) {
      setState(() => _touched.add('mobile'));
      showGentleMessage(context, FaStrings.validation(check.error!));
      return;
    }
    final ok = await showDialog<bool>(
      context: context,
      barrierDismissible: false,
      builder: (_) => _OtpDialog(mobile: check.normalized!),
    );
    if (ok == true) {
      ref.read(draftControllerProvider.notifier).updateContact(
            (c) => c.copyWith(mobile: check.normalized, mobileVerified: true),
          );
    }
  }

  void _next() {
    setState(() => _attempted = true);
    final c = ref.read(draftControllerProvider)!.contact;
    final allValid = Validators.address(_address.text).isValid &&
        Validators.postalCode(_postal.text).isValid &&
        Validators.landline(_landline.text).isValid &&
        Validators.mobile(_mobile.text).isValid;
    if (!allValid) {
      showGentleMessage(context, FaStrings.contactIncomplete);
      return;
    }
    if (!c.mobileVerified) {
      showGentleMessage(context, FaStrings.mobileNotVerified);
      return;
    }
    goNext(ref);
  }

  String? _err(String field, ValidationResult r) =>
      _show(field) && !r.isValid ? FaStrings.validation(r.error!) : null;

  @override
  Widget build(BuildContext context) {
    final contact = ref.watch(draftControllerProvider)?.contact;
    final addressR = Validators.address(_address.text);
    final postalR = Validators.postalCode(_postal.text);
    final landR = Validators.landline(_landline.text);
    final mobileR = Validators.mobile(_mobile.text);
    final verified = contact?.mobileVerified ?? false;

    const numberStyle = TextStyle(fontSize: 28, fontWeight: FontWeight.w700, letterSpacing: 1.5);

    Widget field({
      required String key,
      required String label,
      required IconData icon,
      required TextEditingController controller,
      required ValidationResult result,
      required VoidCallback onSave,
      String? hint,
      String? helper,
      int maxDigits = 11,
      List<int> groups = const [],
    }) =>
        Focus(
          onFocusChange: (f) {
            if (!f) setState(() => _touched.add(key));
          },
          child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
            FieldLabel(label, icon: icon),
            TextField(
              controller: controller,
              keyboardType: TextInputType.number,
              textDirection: TextDirection.ltr,
              textAlign: TextAlign.center,
              style: numberStyle,
              inputFormatters: [PersianDigitsFormatter(maxDigits: maxDigits, groups: groups)],
              decoration: InputDecoration(
                hintText: hint,
                hintTextDirection: TextDirection.rtl,
                helperText: helper,
                errorText: _err(key, result),
                suffixIcon: result.isValid
                    ? const Icon(Icons.check_circle_rounded, color: AppColors.success, size: 32)
                    : null,
              ),
              onChanged: (_) {
                onSave();
                setState(() {});
              },
            ),
          ]),
        );

    return Column(children: [
      Expanded(
        child: SingleChildScrollView(
          padding: EdgeInsets.all(context.pagePadding),
          child: FormContainer(
            child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
              // ---------------------------------------------------- address --
              Focus(
                onFocusChange: (f) {
                  if (!f) setState(() => _touched.add('address'));
                },
                child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
                  const FieldLabel(FaStrings.addressLabel, icon: Icons.home_outlined),
                  TextField(
                    controller: _address,
                    minLines: 3,
                    maxLines: 6,
                    keyboardType: TextInputType.multiline,
                    style: const TextStyle(fontSize: 24, height: 1.7),
                    decoration: InputDecoration(hintText: FaStrings.addressHint, errorText: _err('address', addressR)),
                    onChanged: (_) {
                      _saveAddress();
                      setState(() {});
                    },
                  ),
                ]),
              ),
              const SizedBox(height: 14),
              BigButton(
                label: _listening ? FaStrings.stopListening : FaStrings.speakAddress,
                icon: _listening ? Icons.stop_circle_rounded : Icons.mic_rounded,
                kind: _listening ? BigButtonKind.danger : BigButtonKind.secondary,
                onPressed: _toggleDictation,
              ),
              if (_listening) ...[
                const SizedBox(height: 10),
                const InfoBanner(text: FaStrings.listening, icon: Icons.hearing_rounded),
              ],
              if (_speechDenied) ...[
                const SizedBox(height: 12),
                PermissionDeniedView(kind: PermissionKind.speech, onRetry: _toggleDictation),
              ],
              const SizedBox(height: 32),
              // ------------------------------------------------- postal code --
              field(
                key: 'postal',
                label: FaStrings.postalCodeLabel,
                icon: Icons.markunread_mailbox_outlined,
                controller: _postal,
                result: postalR,
                onSave: _savePostal,
                hint: '۱۲۳۴۵ - ۶۷۸۹۰',
                maxDigits: 10,
                groups: const [5, 5],
              ),
              const SizedBox(height: 28),
              // ---------------------------------------------------- landline --
              field(
                key: 'landline',
                label: FaStrings.landlineLabel,
                icon: Icons.phone_rounded,
                controller: _landline,
                result: landR,
                onSave: _saveLandline,
                hint: FaStrings.landlineHint,
                helper: landR.hint == null ? null : FaStrings.provinceOf(landR.hint!),
              ),
              const SizedBox(height: 28),
              // ------------------------------------------------------ mobile --
              field(
                key: 'mobile',
                label: FaStrings.mobileLabel,
                icon: Icons.smartphone_rounded,
                controller: _mobile,
                result: mobileR,
                onSave: _saveMobile,
                hint: FaStrings.mobileHint,
              ),
              const SizedBox(height: 14),
              if (verified)
                const InfoBanner(text: FaStrings.mobileVerified, kind: BannerKind.success)
              else ...[
                BigButton(
                  label: FaStrings.sendOtp,
                  icon: Icons.sms_outlined,
                  kind: mobileR.isValid ? BigButtonKind.primary : BigButtonKind.secondary,
                  onPressed: _verifyMobile,
                ),
                if (_attempted) ...[
                  const SizedBox(height: 10),
                  const InfoBanner(text: FaStrings.mobileNotVerified, kind: BannerKind.warning),
                ],
              ],
              const SizedBox(height: 24),
            ]),
          ),
        ),
      ),
      WizardNavBar(onNext: _next),
    ]);
  }
}

/// Simulated offline SMS verification for the stakeholder demo.
class _OtpDialog extends StatefulWidget {
  const _OtpDialog({required this.mobile});
  final String mobile;

  @override
  State<_OtpDialog> createState() => _OtpDialogState();
}

class _OtpDialogState extends State<_OtpDialog> {
  final _code = TextEditingController();
  ValidationError? _error;
  Timer? _timer;
  int _resendIn = 60;

  @override
  void initState() {
    super.initState();
    _startTimer();
  }

  void _startTimer() {
    _timer?.cancel();
    _resendIn = 60;
    _timer = Timer.periodic(const Duration(seconds: 1), (t) {
      if (_resendIn <= 1) t.cancel();
      if (mounted) setState(() => _resendIn--);
    });
  }

  @override
  void dispose() {
    _timer?.cancel();
    _code.dispose();
    super.dispose();
  }

  void _confirm() {
    final r = Validators.otp(_code.text, expected: kDemoOtp);
    if (r.isValid) {
      Navigator.pop(context, true);
    } else {
      setState(() => _error = r.error);
    }
  }

  @override
  Widget build(BuildContext context) {
    return AlertDialog(
      icon: const Icon(Icons.sms_rounded, size: 52, color: AppColors.primary),
      title: const Text(FaStrings.otpTitle, textAlign: TextAlign.center),
      content: ConstrainedBox(
        constraints: const BoxConstraints(maxWidth: 520),
        child: SingleChildScrollView(
          child: Column(mainAxisSize: MainAxisSize.min, crossAxisAlignment: CrossAxisAlignment.stretch, children: [
            Text(FaStrings.otpBody(widget.mobile), textAlign: TextAlign.center),
            const SizedBox(height: 12),
            const InfoBanner(text: FaStrings.otpDemoHint, kind: BannerKind.warning, icon: Icons.slideshow_rounded),
            const SizedBox(height: 18),
            TextField(
              controller: _code,
              autofocus: true,
              keyboardType: TextInputType.number,
              textAlign: TextAlign.center,
              textDirection: TextDirection.ltr,
              style: const TextStyle(fontSize: 40, fontWeight: FontWeight.w800, letterSpacing: 12),
              inputFormatters: [PersianDigitsFormatter(maxDigits: kDemoOtp.length)],
              decoration: InputDecoration(
                labelText: FaStrings.otpLabel,
                errorText: _error == null ? null : FaStrings.validation(_error!),
              ),
              onChanged: (v) {
                if (_error != null) setState(() => _error = null);
                if (DigitNormalizer.digitsOnly(v).length == kDemoOtp.length) _confirm();
              },
              onSubmitted: (_) => _confirm(),
            ),
            const SizedBox(height: 18),
            BigButton(label: FaStrings.otpConfirm, icon: Icons.verified_rounded, onPressed: _confirm),
            const SizedBox(height: 10),
            BigButton(
              kind: BigButtonKind.quiet,
              icon: Icons.refresh_rounded,
              label: _resendIn > 0 ? FaStrings.otpResendIn(_resendIn) : FaStrings.otpResend,
              onPressed: _resendIn > 0
                  ? null
                  : () {
                      _startTimer();
                      ScaffoldMessenger.of(context).showSnackBar(const SnackBar(content: Text(FaStrings.otpResent)));
                    },
            ),
            BigButton(
              kind: BigButtonKind.secondary,
              icon: Icons.close_rounded,
              label: FaStrings.cancel,
              onPressed: () => Navigator.pop(context, false),
            ),
          ]),
        ),
      ),
    );
  }
}
