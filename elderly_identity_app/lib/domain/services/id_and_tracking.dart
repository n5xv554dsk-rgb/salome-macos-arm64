import 'dart:math';

import 'package:shamsi_date/shamsi_date.dart';

/// Generates unique ids for local records. Phase 2 can replace it with ids
/// issued by the server without touching the callers.
class IdGenerator {
  IdGenerator({Random? random}) : _random = random ?? Random.secure();

  final Random _random;
  int _counter = 0;

  String next(String prefix) {
    _counter++;
    final time = DateTime.now().microsecondsSinceEpoch.toRadixString(36);
    final rand = _random.nextInt(1 << 32).toRadixString(36);
    return '$prefix-$time-$_counter-$rand';
  }
}

/// Human-friendly tracking codes made only of digits so they can be read
/// aloud over the phone and shown with Persian digits, e.g.
/// `14050911-483920` (Shamsi date + 6 random digits).
class TrackingCodeGenerator {
  TrackingCodeGenerator({Random? random}) : _random = random ?? Random.secure();

  final Random _random;

  String generate(DateTime now) {
    final j = Jalali.fromDateTime(now);
    final date = '${j.year}${j.month.toString().padLeft(2, '0')}${j.day.toString().padLeft(2, '0')}';
    final suffix = (100000 + _random.nextInt(900000)).toString();
    return '$date-$suffix';
  }
}
