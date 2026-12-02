import 'package:flutter/services.dart';
import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import '../../core/l10n/fa_strings.dart';
import '../../core/platform/permission_service.dart';
import '../../core/theme/app_theme.dart';
import '../../domain/validators/digit_normalizer.dart';
import '../providers/providers.dart';

enum BigButtonKind { primary, secondary, success, danger, quiet }

/// The one button used everywhere: ≥ 64 dp tall, icon + Persian label,
/// gentle haptic feedback on tap.
class BigButton extends StatelessWidget {
  const BigButton({
    super.key,
    required this.label,
    required this.onPressed,
    this.icon,
    this.kind = BigButtonKind.primary,
    this.expand = true,
    this.busy = false,
  });

  final String label;
  final IconData? icon;
  final VoidCallback? onPressed;
  final BigButtonKind kind;
  final bool expand;
  final bool busy;

  @override
  Widget build(BuildContext context) {
    final onTap = (onPressed == null || busy)
        ? null
        : () {
            HapticFeedback.lightImpact();
            onPressed!();
          };
    final content = Row(
      mainAxisSize: MainAxisSize.min,
      mainAxisAlignment: MainAxisAlignment.center,
      children: [
        if (busy)
          const SizedBox(
              width: 26, height: 26, child: CircularProgressIndicator(strokeWidth: 3, color: Colors.white))
        else if (icon != null)
          Icon(icon, size: 30),
        if (busy || icon != null) const SizedBox(width: 12),
        Flexible(child: Text(label, textAlign: TextAlign.center, softWrap: true)),
      ],
    );

    final Widget button = switch (kind) {
      BigButtonKind.primary => FilledButton(onPressed: onTap, child: content),
      BigButtonKind.success => FilledButton(
          onPressed: onTap,
          style: FilledButton.styleFrom(backgroundColor: AppColors.success),
          child: content,
        ),
      BigButtonKind.danger => FilledButton(
          onPressed: onTap,
          style: FilledButton.styleFrom(backgroundColor: AppColors.danger),
          child: content,
        ),
      BigButtonKind.secondary => OutlinedButton(onPressed: onTap, child: content),
      BigButtonKind.quiet => TextButton(onPressed: onTap, child: content),
    };
    return Semantics(
      button: true,
      label: label,
      excludeSemantics: true,
      child: expand ? SizedBox(width: double.infinity, child: button) : button,
    );
  }
}

/// «شنیدن راهنما» – reads the guide aloud in Persian, or shows it as large
/// text when no Persian voice is installed on the device.
class ListenGuideButton extends ConsumerWidget {
  const ListenGuideButton({super.key, required this.text, this.compact = false});

  final String text;
  final bool compact;

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    final tts = ref.watch(ttsServiceProvider);
    return ValueListenableBuilder<bool>(
      valueListenable: tts.isSpeaking,
      builder: (context, speaking, _) => BigButton(
        expand: false,
        kind: BigButtonKind.secondary,
        icon: speaking ? Icons.stop_circle_outlined : Icons.volume_up_rounded,
        label: speaking ? FaStrings.stopGuide : FaStrings.listenGuide,
        onPressed: () async {
          if (speaking) {
            await tts.stop();
            return;
          }
          final ok = await tts.speak(text);
          if (!ok && context.mounted) {
            ScaffoldMessenger.of(context)
              ..hideCurrentSnackBar()
              ..showSnackBar(const SnackBar(content: Text(FaStrings.ttsUnavailable)));
            await showGuideTextDialog(context, text);
          }
        },
      ),
    );
  }
}

Future<void> showGuideTextDialog(BuildContext context, String text) => showDialog<void>(
      context: context,
      builder: (context) => AlertDialog(
        icon: const Icon(Icons.info_outline_rounded, size: 48, color: AppColors.primary),
        title: const Text(FaStrings.listenGuide),
        content: SingleChildScrollView(child: Text(text, style: const TextStyle(fontSize: 24, height: 1.8))),
        actions: [BigButton(label: FaStrings.close, icon: Icons.check, onPressed: () => Navigator.pop(context))],
      ),
    );

/// Asks a yes/no question with large buttons. Returns `true` for yes.
Future<bool> showConfirmDialog(
  BuildContext context, {
  required String title,
  required String body,
  required String confirmLabel,
  String cancelLabel = FaStrings.cancel,
  bool destructive = false,
  IconData icon = Icons.help_outline_rounded,
}) async {
  final result = await showDialog<bool>(
    context: context,
    builder: (context) => AlertDialog(
      icon: Icon(icon, size: 52, color: destructive ? AppColors.danger : AppColors.primary),
      title: Text(title, textAlign: TextAlign.center),
      content: ConstrainedBox(
        constraints: const BoxConstraints(maxWidth: 560),
        child: Text(body, textAlign: TextAlign.center),
      ),
      actionsPadding: const EdgeInsets.fromLTRB(24, 0, 24, 24),
      actions: [
        Column(
          mainAxisSize: MainAxisSize.min,
          children: [
            BigButton(
              label: confirmLabel,
              icon: destructive ? Icons.delete_forever_rounded : Icons.check_rounded,
              kind: destructive ? BigButtonKind.danger : BigButtonKind.primary,
              onPressed: () => Navigator.pop(context, true),
            ),
            const SizedBox(height: 12),
            BigButton(
              label: cancelLabel,
              icon: Icons.close_rounded,
              kind: BigButtonKind.secondary,
              onPressed: () => Navigator.pop(context, false),
            ),
          ],
        ),
      ],
    ),
  );
  return result ?? false;
}

enum BannerKind { info, success, warning, danger }

/// Colored message box with an icon; color is never the only signal.
class InfoBanner extends StatelessWidget {
  const InfoBanner({super.key, required this.text, this.kind = BannerKind.info, this.icon});

  final String text;
  final BannerKind kind;
  final IconData? icon;

  @override
  Widget build(BuildContext context) {
    final (bg, fg, defaultIcon) = switch (kind) {
      BannerKind.info => (AppColors.primarySoft, AppColors.primaryDark, Icons.info_outline_rounded),
      BannerKind.success => (AppColors.successSoft, AppColors.success, Icons.check_circle_rounded),
      BannerKind.warning => (AppColors.warningSoft, AppColors.warning, Icons.warning_amber_rounded),
      BannerKind.danger => (AppColors.dangerSoft, AppColors.danger, Icons.error_outline_rounded),
    };
    return Semantics(
      liveRegion: kind == BannerKind.danger,
      child: Container(
        padding: const EdgeInsets.all(18),
        decoration: BoxDecoration(
          color: bg,
          borderRadius: BorderRadius.circular(16),
          border: Border.all(color: fg, width: 2),
        ),
        child: Row(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            Icon(icon ?? defaultIcon, color: fg, size: 32),
            const SizedBox(width: 14),
            Expanded(
              child: Text(text, style: TextStyle(color: fg, fontSize: 20, fontWeight: FontWeight.w600, height: 1.6)),
            ),
          ],
        ),
      ),
    );
  }
}

/// White rounded card with a title row and optional trailing action.
class SectionCard extends StatelessWidget {
  const SectionCard({super.key, required this.child, this.title, this.icon, this.trailing, this.highlight = false});

  final Widget child;
  final String? title;
  final IconData? icon;
  final Widget? trailing;
  final bool highlight;

  @override
  Widget build(BuildContext context) {
    return Card(
      shape: RoundedRectangleBorder(
        borderRadius: BorderRadius.circular(AppSizes.radius),
        side: BorderSide(
          color: highlight ? AppColors.primary : const Color(0xFFCFC8B8),
          width: highlight ? 3 : 1.5,
        ),
      ),
      child: Padding(
        padding: const EdgeInsets.all(22),
        child: Column(
          crossAxisAlignment: CrossAxisAlignment.stretch,
          children: [
            if (title != null) ...[
              Row(
                children: [
                  if (icon != null) ...[Icon(icon, size: 32, color: AppColors.primary), const SizedBox(width: 12)],
                  Expanded(child: Text(title!, style: Theme.of(context).textTheme.titleLarge)),
                  ?trailing,
                ],
              ),
              const SizedBox(height: 16),
            ],
            child,
          ],
        ),
      ),
    );
  }
}

/// Explains a refused permission and offers a direct way to Settings.
class PermissionDeniedView extends ConsumerWidget {
  const PermissionDeniedView({super.key, required this.kind, required this.onRetry});

  final PermissionKind kind;
  final VoidCallback onRetry;

  @override
  Widget build(BuildContext context, WidgetRef ref) {
    return SectionCard(
      title: FaStrings.permissionTitle(kind),
      icon: Icons.lock_outline_rounded,
      highlight: true,
      child: Column(
        crossAxisAlignment: CrossAxisAlignment.stretch,
        children: [
          Text(FaStrings.permissionWhy(kind)),
          const SizedBox(height: 12),
          const InfoBanner(text: FaStrings.permissionDenied, kind: BannerKind.warning),
          const SizedBox(height: 20),
          BigButton(
            label: FaStrings.openSettings,
            icon: Icons.settings_rounded,
            onPressed: () => ref.read(permissionServiceProvider).openSettings(),
          ),
          const SizedBox(height: 12),
          BigButton(
            label: FaStrings.tryAgain,
            icon: Icons.refresh_rounded,
            kind: BigButtonKind.secondary,
            onPressed: onRetry,
          ),
        ],
      ),
    );
  }
}

/// Input formatter for numeric fields: accepts Persian, Arabic and Latin
/// digits, drops everything else, limits the length and shows the value with
/// Persian digits, optionally grouped (e.g. «۱۲۳۴۵ - ۶۷۸۹۰»).
class PersianDigitsFormatter extends TextInputFormatter {
  PersianDigitsFormatter({required this.maxDigits, this.groups = const []});

  final int maxDigits;

  /// Group sizes, e.g. `[5, 5]` for postal codes.
  final List<int> groups;

  static String format(String latinDigits, List<int> groups) {
    if (groups.isEmpty) return DigitNormalizer.toPersian(latinDigits);
    final parts = <String>[];
    var i = 0;
    for (final g in groups) {
      if (i >= latinDigits.length) break;
      final end = (i + g).clamp(0, latinDigits.length);
      parts.add(latinDigits.substring(i, end));
      i = end;
    }
    if (i < latinDigits.length) parts.add(latinDigits.substring(i));
    return DigitNormalizer.toPersian(parts.join(' - '));
  }

  @override
  TextEditingValue formatEditUpdate(TextEditingValue oldValue, TextEditingValue newValue) {
    var digits = DigitNormalizer.digitsOnly(newValue.text);
    final oldDigits = DigitNormalizer.digitsOnly(oldValue.text);
    // Backspace on a separator: remove the previous digit instead.
    if (digits == oldDigits && newValue.text.length < oldValue.text.length && digits.isNotEmpty) {
      digits = digits.substring(0, digits.length - 1);
    }
    if (digits.length > maxDigits) digits = digits.substring(0, maxDigits);
    final text = format(digits, groups);
    return TextEditingValue(text: text, selection: TextSelection.collapsed(offset: text.length));
  }
}

/// Large field label shown above inputs (more legible than floating labels).
class FieldLabel extends StatelessWidget {
  const FieldLabel(this.text, {super.key, this.icon});

  final String text;
  final IconData? icon;

  @override
  Widget build(BuildContext context) => Padding(
        padding: const EdgeInsets.only(bottom: 10),
        child: Row(children: [
          if (icon != null) ...[Icon(icon, size: 28, color: AppColors.primary), const SizedBox(width: 10)],
          Expanded(child: Text(text, style: Theme.of(context).textTheme.titleMedium)),
        ]),
      );
}

/// Full-screen centered loader with a reassuring sentence.
class CalmLoader extends StatelessWidget {
  const CalmLoader({super.key, this.text = FaStrings.loading});
  final String text;

  @override
  Widget build(BuildContext context) => Center(
        child: Column(mainAxisSize: MainAxisSize.min, children: [
          const SizedBox(width: 56, height: 56, child: CircularProgressIndicator(strokeWidth: 5)),
          const SizedBox(height: 20),
          Text(text, style: Theme.of(context).textTheme.titleMedium),
        ]),
      );
}
