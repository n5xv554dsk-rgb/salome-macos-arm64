import 'package:shamsi_date/shamsi_date.dart';

import '../../domain/validators/digit_normalizer.dart';

/// Formats dates in the Iranian Shamsi (Jalali) calendar with Persian digits.
class JalaliFormatter {
  const JalaliFormatter._();

  static const _months = [
    'فروردین', 'اردیبهشت', 'خرداد', 'تیر', 'مرداد', 'شهریور',
    'مهر', 'آبان', 'آذر', 'دی', 'بهمن', 'اسفند',
  ];

  static const _weekDays = ['دوشنبه', 'سه‌شنبه', 'چهارشنبه', 'پنج‌شنبه', 'جمعه', 'شنبه', 'یکشنبه'];

  /// e.g. «۱۱ آذر ۱۴۰۵»
  static String long(DateTime date) {
    final j = Jalali.fromDateTime(date);
    return DigitNormalizer.toPersian('${j.day} ${_months[j.month - 1]} ${j.year}');
  }

  /// e.g. «سه‌شنبه ۱۱ آذر ۱۴۰۵»
  static String withWeekday(DateTime date) => '${_weekDays[date.weekday - 1]} ${long(date)}';

  /// e.g. «۱۴۰۵/۰۹/۱۱»
  static String numeric(DateTime date) {
    final j = Jalali.fromDateTime(date);
    final m = j.month.toString().padLeft(2, '0');
    final d = j.day.toString().padLeft(2, '0');
    return DigitNormalizer.toPersian('${j.year}/$m/$d');
  }

  /// e.g. «۱۴۰۵/۰۹/۱۱ ساعت ۱۴:۰۵»
  static String dateTime(DateTime date) {
    final h = date.hour.toString().padLeft(2, '0');
    final min = date.minute.toString().padLeft(2, '0');
    return '${numeric(date)} ساعت ${DigitNormalizer.toPersian('$h:$min')}';
  }
}
