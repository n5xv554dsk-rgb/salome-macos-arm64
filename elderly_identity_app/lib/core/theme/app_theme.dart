import 'package:material_ui/material_ui.dart';

/// High-contrast palette tuned for older eyes.
///
/// Every text/background pair used for body text reaches WCAG AAA (≥ 7:1).
/// Colors are never the only carrier of meaning: each state also has an
/// icon and a Persian text label.
class AppColors {
  const AppColors._();

  static const background = Color(0xFFFAF7F0); // warm paper, reduces glare
  static const surface = Color(0xFFFFFFFF);
  static const surfaceMuted = Color(0xFFF0ECE2);
  static const ink = Color(0xFF111111); // 18.1:1 on background
  static const inkSoft = Color(0xFF333333); // 12.0:1 on background
  static const primary = Color(0xFF0B3D91); // 10.4:1 with white
  static const primaryDark = Color(0xFF072A66);
  static const primarySoft = Color(0xFFDCE6F7);
  static const success = Color(0xFF0B5D2A); // 7.9:1 with white
  static const successSoft = Color(0xFFDDF1E3);
  static const warning = Color(0xFF7A4100); // 7.6:1 with white
  static const warningSoft = Color(0xFFFCEBD3);
  static const danger = Color(0xFF8E1616); // 9.0:1 with white
  static const dangerSoft = Color(0xFFF8DEDE);
  static const border = Color(0xFF5C5C5C);
  static const recording = Color(0xFFB00020);
  static const teleprompterBg = Color(0xFF000000);
  static const teleprompterInk = Color(0xFFFFF7D6); // 19:1 on black
}

class AppSizes {
  const AppSizes._();

  static const double minButtonHeight = 64;
  static const double maxFormWidth = 720;
  static const double gutter = 24;
  static const double radius = 20;
  static const double wideBreakpoint = 1000; // iPad landscape & large tablets
  static const double mediumBreakpoint = 600;
}

/// Material 3 theme in Persian (Vazirmatn) with large type and large targets.
class AppTheme {
  const AppTheme._();

  static const fontFamily = 'Vazirmatn';

  static ThemeData light() {
    const scheme = ColorScheme(
      brightness: Brightness.light,
      primary: AppColors.primary,
      onPrimary: Colors.white,
      primaryContainer: AppColors.primarySoft,
      onPrimaryContainer: AppColors.primaryDark,
      secondary: AppColors.success,
      onSecondary: Colors.white,
      secondaryContainer: AppColors.successSoft,
      onSecondaryContainer: AppColors.success,
      error: AppColors.danger,
      onError: Colors.white,
      errorContainer: AppColors.dangerSoft,
      onErrorContainer: AppColors.danger,
      surface: AppColors.surface,
      onSurface: AppColors.ink,
      onSurfaceVariant: AppColors.inkSoft,
      outline: AppColors.border,
      surfaceContainerHighest: AppColors.surfaceMuted,
    );

    const text = TextTheme(
      displaySmall: TextStyle(fontSize: 36, fontWeight: FontWeight.w800, height: 1.5),
      headlineMedium: TextStyle(fontSize: 30, fontWeight: FontWeight.w800, height: 1.5),
      headlineSmall: TextStyle(fontSize: 26, fontWeight: FontWeight.w700, height: 1.5),
      titleLarge: TextStyle(fontSize: 24, fontWeight: FontWeight.w700, height: 1.5),
      titleMedium: TextStyle(fontSize: 22, fontWeight: FontWeight.w700, height: 1.5),
      titleSmall: TextStyle(fontSize: 20, fontWeight: FontWeight.w700, height: 1.5),
      bodyLarge: TextStyle(fontSize: 22, height: 1.7),
      bodyMedium: TextStyle(fontSize: 20, height: 1.7),
      bodySmall: TextStyle(fontSize: 18, height: 1.6),
      labelLarge: TextStyle(fontSize: 22, fontWeight: FontWeight.w700),
      labelMedium: TextStyle(fontSize: 19, fontWeight: FontWeight.w600),
      labelSmall: TextStyle(fontSize: 18, fontWeight: FontWeight.w600),
    );

    final base = ThemeData(
      useMaterial3: true,
      colorScheme: scheme,
      fontFamily: fontFamily,
      scaffoldBackgroundColor: AppColors.background,
      textTheme: text.apply(bodyColor: AppColors.ink, displayColor: AppColors.ink),
      visualDensity: VisualDensity.standard,
      materialTapTargetSize: MaterialTapTargetSize.padded,
    );

    final buttonShape = RoundedRectangleBorder(borderRadius: BorderRadius.circular(AppSizes.radius));
    const buttonPadding = EdgeInsets.symmetric(horizontal: 28, vertical: 16);
    const minSize = Size(120, AppSizes.minButtonHeight);
    final labelStyle = text.labelLarge!.copyWith(fontFamily: fontFamily);

    return base.copyWith(
      appBarTheme: const AppBarTheme(
        backgroundColor: AppColors.background,
        foregroundColor: AppColors.ink,
        elevation: 0,
        centerTitle: false,
        titleTextStyle: TextStyle(
            fontFamily: fontFamily, fontSize: 24, fontWeight: FontWeight.w800, color: AppColors.ink),
      ),
      filledButtonTheme: FilledButtonThemeData(
        style: FilledButton.styleFrom(
          minimumSize: minSize,
          padding: buttonPadding,
          shape: buttonShape,
          textStyle: labelStyle,
          backgroundColor: AppColors.primary,
          foregroundColor: Colors.white,
          disabledBackgroundColor: const Color(0xFFBDBDBD),
          disabledForegroundColor: const Color(0xFF222222),
        ),
      ),
      outlinedButtonTheme: OutlinedButtonThemeData(
        style: OutlinedButton.styleFrom(
          minimumSize: minSize,
          padding: buttonPadding,
          shape: buttonShape,
          textStyle: labelStyle,
          foregroundColor: AppColors.primary,
          side: const BorderSide(color: AppColors.primary, width: 2.5),
          backgroundColor: AppColors.surface,
        ),
      ),
      textButtonTheme: TextButtonThemeData(
        style: TextButton.styleFrom(
          minimumSize: const Size(64, AppSizes.minButtonHeight),
          textStyle: labelStyle,
          foregroundColor: AppColors.primary,
        ),
      ),
      inputDecorationTheme: InputDecorationTheme(
        filled: true,
        fillColor: AppColors.surface,
        contentPadding: const EdgeInsets.symmetric(horizontal: 20, vertical: 22),
        labelStyle: const TextStyle(fontFamily: fontFamily, fontSize: 21, color: AppColors.inkSoft),
        floatingLabelStyle: const TextStyle(
            fontFamily: fontFamily, fontSize: 21, color: AppColors.primary, fontWeight: FontWeight.w700),
        hintStyle: const TextStyle(fontFamily: fontFamily, fontSize: 20, color: Color(0xFF555555)),
        errorStyle: const TextStyle(fontFamily: fontFamily, fontSize: 19, color: AppColors.danger, height: 1.4),
        errorMaxLines: 3,
        helperMaxLines: 3,
        helperStyle: const TextStyle(fontFamily: fontFamily, fontSize: 18, color: AppColors.inkSoft),
        border: OutlineInputBorder(borderRadius: BorderRadius.circular(16)),
        enabledBorder: OutlineInputBorder(
          borderRadius: BorderRadius.circular(16),
          borderSide: const BorderSide(color: AppColors.border, width: 2),
        ),
        focusedBorder: OutlineInputBorder(
          borderRadius: BorderRadius.circular(16),
          borderSide: const BorderSide(color: AppColors.primary, width: 3),
        ),
        errorBorder: OutlineInputBorder(
          borderRadius: BorderRadius.circular(16),
          borderSide: const BorderSide(color: AppColors.danger, width: 2.5),
        ),
        focusedErrorBorder: OutlineInputBorder(
          borderRadius: BorderRadius.circular(16),
          borderSide: const BorderSide(color: AppColors.danger, width: 3),
        ),
      ),
      cardTheme: CardThemeData(
        color: AppColors.surface,
        elevation: 0,
        margin: EdgeInsets.zero,
        shape: RoundedRectangleBorder(
          borderRadius: BorderRadius.circular(AppSizes.radius),
          side: const BorderSide(color: Color(0xFFCFC8B8), width: 1.5),
        ),
      ),
      dialogTheme: DialogThemeData(
        backgroundColor: AppColors.surface,
        shape: RoundedRectangleBorder(borderRadius: BorderRadius.circular(28)),
        titleTextStyle: const TextStyle(
            fontFamily: fontFamily, fontSize: 26, fontWeight: FontWeight.w800, color: AppColors.ink),
        contentTextStyle:
            const TextStyle(fontFamily: fontFamily, fontSize: 21, height: 1.7, color: AppColors.ink),
      ),
      snackBarTheme: const SnackBarThemeData(
        behavior: SnackBarBehavior.floating,
        backgroundColor: AppColors.ink,
        contentTextStyle: TextStyle(fontFamily: fontFamily, fontSize: 20, color: Colors.white, height: 1.5),
      ),
      progressIndicatorTheme: const ProgressIndicatorThemeData(color: AppColors.primary),
      dividerTheme: const DividerThemeData(color: Color(0xFFCFC8B8), thickness: 1.5),
    );
  }
}
