/// Digit normalization utilities.
///
/// Elderly users on an iPad may type with the Persian keyboard (۰-۹), the
/// Arabic keyboard (٠-٩) or the English keyboard (0-9). Every value is
/// normalized to Latin digits before validation and storage, and converted to
/// Persian digits whenever it is shown on screen.
class DigitNormalizer {
  const DigitNormalizer._();

  static const String _persian = '۰۱۲۳۴۵۶۷۸۹';
  static const String _arabic = '٠١٢٣٤٥٦٧٨٩';
  static const String _latin = '0123456789';

  /// Converts Persian and Arabic-Indic digits to Latin digits.
  /// Every other character is preserved untouched.
  static String toLatin(String input) {
    if (input.isEmpty) return input;
    final buffer = StringBuffer();
    for (final rune in input.runes) {
      final char = String.fromCharCode(rune);
      final p = _persian.indexOf(char);
      if (p >= 0) {
        buffer.write(_latin[p]);
        continue;
      }
      final a = _arabic.indexOf(char);
      if (a >= 0) {
        buffer.write(_latin[a]);
        continue;
      }
      buffer.write(char);
    }
    return buffer.toString();
  }

  /// Converts Latin and Arabic-Indic digits to Persian digits for display.
  static String toPersian(String input) {
    if (input.isEmpty) return input;
    final buffer = StringBuffer();
    for (final rune in input.runes) {
      final char = String.fromCharCode(rune);
      final l = _latin.indexOf(char);
      if (l >= 0) {
        buffer.write(_persian[l]);
        continue;
      }
      final a = _arabic.indexOf(char);
      if (a >= 0) {
        buffer.write(_persian[a]);
        continue;
      }
      buffer.write(char);
    }
    return buffer.toString();
  }

  /// Normalizes digits to Latin and strips everything that is not a digit
  /// (spaces, dashes, parentheses, the `+` sign, invisible marks...).
  static String digitsOnly(String input) =>
      toLatin(input).replaceAll(RegExp(r'[^0-9]'), '');

  /// Shortcut for displaying an integer with Persian digits.
  static String persianNumber(int value) => toPersian(value.toString());
}

/// Convenience extension used throughout the presentation layer.
extension PersianDigitsX on String {
  String get toPersianDigits => DigitNormalizer.toPersian(this);
  String get toLatinDigits => DigitNormalizer.toLatin(this);
}
