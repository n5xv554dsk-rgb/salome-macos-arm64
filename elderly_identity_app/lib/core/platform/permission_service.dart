import 'package:permission_handler/permission_handler.dart';

/// Kinds of runtime permissions the app may need.
enum PermissionKind { camera, microphone, speech, photos }

enum PermissionOutcome { granted, denied, permanentlyDenied }

/// Platform abstraction over iPadOS / Android runtime permissions.
///
/// Strategy: we always show our own Persian explanation first, then let the
/// plugin trigger the system prompt. When a permission was refused for good,
/// the UI shows a big «باز کردن تنظیمات» button which calls [openSettings].
class PermissionService {
  const PermissionService();

  Permission _map(PermissionKind kind) => switch (kind) {
        PermissionKind.camera => Permission.camera,
        PermissionKind.microphone => Permission.microphone,
        PermissionKind.speech => Permission.speech,
        PermissionKind.photos => Permission.photos,
      };

  Future<PermissionOutcome> request(PermissionKind kind) async {
    try {
      final status = await _map(kind).request();
      if (status.isGranted || status.isLimited) return PermissionOutcome.granted;
      if (status.isPermanentlyDenied || status.isRestricted) return PermissionOutcome.permanentlyDenied;
      return PermissionOutcome.denied;
    } on Object {
      // If the permission plugin is unavailable we let the feature plugin
      // (camera / speech) ask by itself; it reports denial on its own.
      return PermissionOutcome.granted;
    }
  }

  Future<bool> openSettings() async {
    try {
      return await openAppSettings();
    } on Object {
      return false;
    }
  }
}
