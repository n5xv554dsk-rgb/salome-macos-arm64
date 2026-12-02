import 'package:flutter_riverpod/flutter_riverpod.dart';
import 'package:material_ui/material_ui.dart';

import 'core/l10n/fa_strings.dart';
import 'core/theme/app_theme.dart';
import 'presentation/providers/providers.dart';
import 'presentation/screens/welcome/welcome_screen.dart';

class IdentityApp extends ConsumerStatefulWidget {
  const IdentityApp({super.key});

  @override
  ConsumerState<IdentityApp> createState() => _IdentityAppState();
}

class _IdentityAppState extends ConsumerState<IdentityApp> with WidgetsBindingObserver {
  @override
  void initState() {
    super.initState();
    WidgetsBinding.instance.addObserver(this);
  }

  @override
  void dispose() {
    WidgetsBinding.instance.removeObserver(this);
    super.dispose();
  }

  @override
  void didChangeAppLifecycleState(AppLifecycleState state) {
    // Persist immediately when the app is backgrounded (home button,
    // notification, incoming call, app switcher) so nothing is lost.
    if (state == AppLifecycleState.inactive || state == AppLifecycleState.paused) {
      ref.read(draftControllerProvider.notifier).flush();
      ref.read(ttsServiceProvider).stop();
    }
  }

  @override
  Widget build(BuildContext context) {
    return MaterialApp(
      title: FaStrings.appTitle,
      debugShowCheckedModeBanner: false,
      theme: AppTheme.light(),
      locale: const Locale('fa', 'IR'),
      supportedLocales: const [Locale('fa', 'IR')],
      // Material, Cupertino and Widgets localizations (incl. RTL for fa).
      localizationsDelegates: GlobalMaterialLocalizations.delegates,
      builder: (context, child) {
        // Respect the user's larger-text setting, but within a range the
        // layouts were designed for.
        final mq = MediaQuery.of(context);
        return MediaQuery(
          data: mq.copyWith(textScaler: mq.textScaler.clamp(minScaleFactor: 1.0, maxScaleFactor: 1.5)),
          child: Directionality(textDirection: TextDirection.rtl, child: child!),
        );
      },
      home: const WelcomeScreen(),
    );
  }
}
