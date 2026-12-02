import 'package:material_ui/material_ui.dart';

import '../theme/app_theme.dart';

/// Layout helpers that make the same widgets work on a wide iPad canvas and
/// on narrow Android phones.
extension AdaptiveContext on BuildContext {
  double get screenWidth => MediaQuery.sizeOf(this).width;
  bool get isWide => screenWidth >= AppSizes.wideBreakpoint;
  bool get isCompact => screenWidth < AppSizes.mediumBreakpoint;
  double get pagePadding => isCompact ? 16 : 32;
}

/// Centers a calm, padded column (max 720 px) so forms never stretch across
/// a 13-inch iPad in landscape.
class FormContainer extends StatelessWidget {
  const FormContainer({super.key, required this.child, this.maxWidth = AppSizes.maxFormWidth});

  final Widget child;
  final double maxWidth;

  @override
  Widget build(BuildContext context) => Align(
        alignment: Alignment.topCenter,
        child: ConstrainedBox(constraints: BoxConstraints(maxWidth: maxWidth), child: child),
      );
}

/// Places [primary] and [secondary] side by side on wide screens and stacks
/// them on narrow screens. In RTL the primary panel sits on the right, which
/// is where Persian readers start.
class SideBySide extends StatelessWidget {
  const SideBySide({
    super.key,
    required this.primary,
    required this.secondary,
    this.primaryFlex = 5,
    this.secondaryFlex = 4,
    this.stackSecondaryFirst = false,
  });

  final Widget primary;
  final Widget secondary;
  final int primaryFlex;
  final int secondaryFlex;
  final bool stackSecondaryFirst;

  @override
  Widget build(BuildContext context) {
    return LayoutBuilder(builder: (context, c) {
      if (c.maxWidth >= AppSizes.wideBreakpoint - 80) {
        return Row(
          crossAxisAlignment: CrossAxisAlignment.start,
          children: [
            Expanded(flex: primaryFlex, child: primary),
            const SizedBox(width: 28),
            Expanded(flex: secondaryFlex, child: secondary),
          ],
        );
      }
      return Column(
        crossAxisAlignment: CrossAxisAlignment.stretch,
        children: stackSecondaryFirst
            ? [secondary, const SizedBox(height: 24), primary]
            : [primary, const SizedBox(height: 24), secondary],
      );
    });
  }
}
