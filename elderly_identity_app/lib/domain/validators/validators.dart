import 'digit_normalizer.dart';

/// Validation failure reasons.
///
/// The domain layer never produces user-facing text. The presentation layer
/// maps each value to a polite Persian sentence (see `FaStrings.validation`).
enum ValidationError {
  required,
  nameTooShort,
  nameHasDigits,
  addressTooShort,
  postalCodeLength,
  postalCodeInvalid,
  landlineLength,
  landlineMustStartWithZero,
  landlineUnknownAreaCode,
  mobileLength,
  mobileMustStartWith09,
  otpLength,
  otpWrong,
}

/// Outcome of a validation. [normalized] holds the cleaned Latin-digit value
/// that should be persisted when the input is valid.
class ValidationResult {
  const ValidationResult.valid(this.normalized, {this.hint}) : error = null;
  const ValidationResult.invalid(this.error)
      : normalized = null,
        hint = null;

  final ValidationError? error;
  final String? normalized;

  /// Optional extra domain information (e.g. the province of an area code).
  final String? hint;

  bool get isValid => error == null;
}

/// Pure, synchronous validators. All of them accept Persian/Arabic/Latin
/// digits and arbitrary separators.
class Validators {
  const Validators._();

  // ---------------------------------------------------------------------------
  // Full name
  // ---------------------------------------------------------------------------
  static ValidationResult fullName(String raw) {
    final value = raw.trim().replaceAll(RegExp(r'\s+'), ' ');
    if (value.isEmpty) return const ValidationResult.invalid(ValidationError.required);
    if (RegExp(r'[0-9۰-۹٠-٩]').hasMatch(value)) {
      return const ValidationResult.invalid(ValidationError.nameHasDigits);
    }
    if (value.replaceAll(' ', '').length < 4 || !value.contains(' ')) {
      return const ValidationResult.invalid(ValidationError.nameTooShort);
    }
    return ValidationResult.valid(value);
  }

  // ---------------------------------------------------------------------------
  // Address
  // ---------------------------------------------------------------------------
  static ValidationResult address(String raw) {
    final value = raw.trim().replaceAll(RegExp(r'[ \t]+'), ' ');
    if (value.isEmpty) return const ValidationResult.invalid(ValidationError.required);
    if (value.length < 10) {
      return const ValidationResult.invalid(ValidationError.addressTooShort);
    }
    return ValidationResult.valid(DigitNormalizer.toLatin(value));
  }

  // ---------------------------------------------------------------------------
  // Iranian postal code (10 digits)
  // ---------------------------------------------------------------------------
  /// Iranian postal codes are 10 digits. The first five digits (the area
  /// part) never contain `0` or `2`, the fifth digit is never `5`, and the
  /// code never starts with four identical digits.
  static final RegExp _postalPattern =
      RegExp(r'^(?!(\d)\1{3})[13-9]{4}[1346-9][013-9]{5}$');

  static ValidationResult postalCode(String raw) {
    final digits = DigitNormalizer.digitsOnly(raw);
    if (digits.isEmpty) return const ValidationResult.invalid(ValidationError.required);
    if (digits.length != 10) {
      return const ValidationResult.invalid(ValidationError.postalCodeLength);
    }
    if (!_postalPattern.hasMatch(digits)) {
      return const ValidationResult.invalid(ValidationError.postalCodeInvalid);
    }
    return ValidationResult.valid(digits);
  }

  // ---------------------------------------------------------------------------
  // Landline: 0 + 2-digit area code + 8-digit subscriber number = 11 digits.
  // ---------------------------------------------------------------------------
  /// Iranian provincial area codes mapped to their Persian province name.
  static const Map<String, String> areaCodes = {
    '011': 'مازندران',
    '013': 'گیلان',
    '017': 'گلستان',
    '021': 'تهران',
    '023': 'سمنان',
    '024': 'زنجان',
    '025': 'قم',
    '026': 'البرز',
    '028': 'قزوین',
    '031': 'اصفهان',
    '034': 'کرمان',
    '035': 'یزد',
    '038': 'چهارمحال و بختیاری',
    '041': 'آذربایجان شرقی',
    '044': 'آذربایجان غربی',
    '045': 'اردبیل',
    '051': 'خراسان رضوی',
    '054': 'سیستان و بلوچستان',
    '056': 'خراسان جنوبی',
    '058': 'خراسان شمالی',
    '061': 'خوزستان',
    '066': 'لرستان',
    '071': 'فارس',
    '074': 'کهگیلویه و بویراحمد',
    '076': 'هرمزگان',
    '077': 'بوشهر',
    '081': 'همدان',
    '083': 'کرمانشاه',
    '084': 'ایلام',
    '086': 'مرکزی',
    '087': 'کردستان',
  };

  static ValidationResult landline(String raw) {
    var digits = DigitNormalizer.digitsOnly(raw);
    if (digits.isEmpty) return const ValidationResult.invalid(ValidationError.required);
    // Accept the international form +98 / 0098.
    if (digits.startsWith('0098')) digits = '0${digits.substring(4)}';
    if (digits.startsWith('98') && digits.length == 12) digits = '0${digits.substring(2)}';
    if (!digits.startsWith('0')) {
      return const ValidationResult.invalid(ValidationError.landlineMustStartWithZero);
    }
    if (digits.length != 11) {
      return const ValidationResult.invalid(ValidationError.landlineLength);
    }
    final province = areaCodes[digits.substring(0, 3)];
    if (province == null) {
      return const ValidationResult.invalid(ValidationError.landlineUnknownAreaCode);
    }
    return ValidationResult.valid(digits, hint: province);
  }

  // ---------------------------------------------------------------------------
  // Iranian mobile: 09XXXXXXXXX (11 digits).
  // ---------------------------------------------------------------------------
  static ValidationResult mobile(String raw) {
    var digits = DigitNormalizer.digitsOnly(raw);
    if (digits.isEmpty) return const ValidationResult.invalid(ValidationError.required);
    if (digits.startsWith('0098')) digits = '0${digits.substring(4)}';
    if (digits.startsWith('98') && digits.length == 12) digits = '0${digits.substring(2)}';
    if (digits.startsWith('9') && digits.length == 10) digits = '0$digits';
    if (!digits.startsWith('09')) {
      return const ValidationResult.invalid(ValidationError.mobileMustStartWith09);
    }
    if (digits.length != 11) {
      return const ValidationResult.invalid(ValidationError.mobileLength);
    }
    return ValidationResult.valid(digits);
  }

  // ---------------------------------------------------------------------------
  // Offline demo OTP.
  // ---------------------------------------------------------------------------
  static ValidationResult otp(String raw, {required String expected}) {
    final digits = DigitNormalizer.digitsOnly(raw);
    if (digits.length != expected.length) {
      return const ValidationResult.invalid(ValidationError.otpLength);
    }
    if (digits != expected) return const ValidationResult.invalid(ValidationError.otpWrong);
    return ValidationResult.valid(digits);
  }
}
