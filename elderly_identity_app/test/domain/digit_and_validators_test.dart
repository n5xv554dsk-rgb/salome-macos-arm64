import 'package:elderly_identity_app/domain/validators/digit_normalizer.dart';
import 'package:elderly_identity_app/domain/validators/validators.dart';
import 'package:flutter_test/flutter_test.dart';

void main() {
  group('DigitNormalizer', () {
    test('converts Persian and Arabic digits to Latin', () {
      expect(DigitNormalizer.toLatin('۰۹۱۲۳۴۵۶۷۸۹'), '09123456789');
      expect(DigitNormalizer.toLatin('٠٩١٢٣٤٥٦٧٨٩'), '09123456789');
      expect(DigitNormalizer.toLatin('پلاک ۱۲'), 'پلاک 12');
    });

    test('converts to Persian digits for display', () {
      expect(DigitNormalizer.toPersian('1405/09/11'), '۱۴۰۵/۰۹/۱۱');
      expect(DigitNormalizer.toPersian('٣'), '۳');
    });

    test('digitsOnly strips separators', () {
      expect(DigitNormalizer.digitsOnly('۱۲۳۴۵ - ۶۷۸۹۰'), '1234567890');
      expect(DigitNormalizer.digitsOnly('+98 (912) 345-6789'), '989123456789');
    });
  });

  group('Validators.postalCode', () {
    test('accepts a valid 10-digit code written with Persian digits', () {
      final r = Validators.postalCode('۸۱۷۴۶ - ۷۳۴۴۱');
      expect(r.isValid, isTrue);
      expect(r.normalized, '8174673441');
    });

    test('rejects wrong length', () {
      expect(Validators.postalCode('12345').error, ValidationError.postalCodeLength);
    });

    test('rejects impossible codes', () {
      expect(Validators.postalCode('0123456789').error, ValidationError.postalCodeInvalid);
      expect(Validators.postalCode('1111134567').error, ValidationError.postalCodeInvalid);
    });

    test('empty is required', () {
      expect(Validators.postalCode('').error, ValidationError.required);
    });
  });

  group('Validators.landline', () {
    test('accepts Isfahan and Tehran numbers', () {
      final isf = Validators.landline('۰۳۱۳۲۲۲۳۳۴۴');
      expect(isf.isValid, isTrue);
      expect(isf.hint, 'اصفهان');
      expect(Validators.landline('021-88776655').hint, 'تهران');
    });

    test('accepts international prefix', () {
      expect(Validators.landline('+983132223344').normalized, '03132223344');
    });

    test('rejects missing zero, bad length and unknown area codes', () {
      expect(Validators.landline('3132223344').error, ValidationError.landlineMustStartWithZero);
      expect(Validators.landline('0313222334').error, ValidationError.landlineLength);
      expect(Validators.landline('09912345678').error, ValidationError.landlineUnknownAreaCode);
    });
  });

  group('Validators.mobile', () {
    test('accepts common Iranian formats', () {
      expect(Validators.mobile('۰۹۱۲۳۴۵۶۷۸۹').normalized, '09123456789');
      expect(Validators.mobile('+989123456789').normalized, '09123456789');
      expect(Validators.mobile('00989123456789').normalized, '09123456789');
      expect(Validators.mobile('9123456789').normalized, '09123456789');
    });

    test('rejects invalid numbers', () {
      expect(Validators.mobile('08123456789').error, ValidationError.mobileMustStartWith09);
      expect(Validators.mobile('0912345').error, ValidationError.mobileLength);
    });
  });

  group('Validators.fullName / otp', () {
    test('full name needs first and last name and no digits', () {
      expect(Validators.fullName('علی').error, ValidationError.nameTooShort);
      expect(Validators.fullName('علی ۲').error, ValidationError.nameHasDigits);
      expect(Validators.fullName('  محمدرضا   صفی ').normalized, 'محمدرضا صفی');
    });

    test('otp accepts Persian digits', () {
      expect(Validators.otp('۱۲۳۴۵', expected: '12345').isValid, isTrue);
      expect(Validators.otp('12344', expected: '12345').error, ValidationError.otpWrong);
      expect(Validators.otp('123', expected: '12345').error, ValidationError.otpLength);
    });
  });
}
