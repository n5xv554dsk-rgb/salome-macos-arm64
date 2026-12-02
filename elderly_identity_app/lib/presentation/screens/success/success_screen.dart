import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../../core/l10n/fa_strings.dart';
import '../../../core/theme/app_theme.dart';
import '../../../core/utils/jalali_formatter.dart';
import '../../../domain/entities/entities.dart';
import '../../../domain/validators/digit_normalizer.dart';
import '../../widgets/elderly_widgets.dart';

/// Reassuring confirmation with the tracking code (کد پیگیری).
class SuccessScreen extends ConsumerWidget {
  const SuccessScreen({super.key, required this.registration});

  final Registration registration;

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    return PopScope(
      canPop: false,
      onPopInvokedWithResult: (didPop, _) {
        if (!didPop) Navigator.of(context).popUntil((r) => r.isFirst);
      },
      child: Scaffold(
        body: SafeArea(
          child: Center(
            child: SingleChildScrollView(
              padding: const EdgeInsets.all(32),
              child: ConstrainedBox(
                constraints: const BoxConstraints(maxWidth: AppSizes.maxFormWidth),
                child: Column(crossAxisAlignment: CrossAxisAlignment.stretch, children: [
                  const Icon(Icons.verified_rounded, size: 120, color: AppColors.success),
                  const SizedBox(height: 16),
                  Text(FaStrings.successTitle,
                      textAlign: TextAlign.center, style: Theme.of(context).textTheme.headlineMedium),
                  const SizedBox(height: 16),
                  Text(FaStrings.successBody, textAlign: TextAlign.center, style: Theme.of(context).textTheme.bodyLarge),
                  const SizedBox(height: 28),
                  Container(
                    padding: const EdgeInsets.all(24),
                    decoration: BoxDecoration(
                      color: AppColors.successSoft,
                      borderRadius: BorderRadius.circular(24),
                      border: Border.all(color: AppColors.success, width: 3),
                    ),
                    child: Column(children: [
                      const Text(FaStrings.trackingCode, style: TextStyle(fontSize: 24, fontWeight: FontWeight.w700)),
                      const SizedBox(height: 8),
                      Semantics(
                        label: '${FaStrings.trackingCode}: ${DigitNormalizer.toPersian(registration.trackingCode)}',
                        child: SelectableText(
                          DigitNormalizer.toPersian(registration.trackingCode),
                          textDirection: TextDirection.ltr,
                          textAlign: TextAlign.center,
                          style: const TextStyle(fontSize: 44, fontWeight: FontWeight.w900, letterSpacing: 3, color: AppColors.success),
                        ),
                      ),
                      const SizedBox(height: 8),
                      Text(FaStrings.submittedOn(JalaliFormatter.dateTime(registration.submittedAt)),
                          style: const TextStyle(fontSize: 19)),
                      const SizedBox(height: 4),
                      const Text(FaStrings.trackingCodeNote, textAlign: TextAlign.center, style: TextStyle(fontSize: 19)),
                    ]),
                  ),
                  const SizedBox(height: 24),
                  Center(
                    child: ListenGuideButton(
                      text:
                          '${FaStrings.successGuide} ${FaStrings.trackingCode}: ${DigitNormalizer.toPersian(registration.trackingCode.replaceAll('-', ' '))}',
                    ),
                  ),
                  const SizedBox(height: 24),
                  BigButton(
                    label: FaStrings.backToHome,
                    icon: Icons.home_rounded,
                    onPressed: () => Navigator.of(context).popUntil((r) => r.isFirst),
                  ),
                ]),
              ),
            ),
          ),
        ),
      ),
    );
  }
}
