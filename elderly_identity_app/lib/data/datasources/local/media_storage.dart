import 'dart:io';

import 'package:path/path.dart' as p;

/// Private on-device storage for identity photos and verification videos.
///
/// Files are kept under `<Documents>/secure_media/<draftId>/`. Nothing is
/// ever written to the public Photos library: the camera plugin writes to a
/// temporary file which is moved here immediately and the temporary copy is
/// deleted.
class MediaStorage {
  MediaStorage({required this.documentsDirectory, required this.temporaryDirectory});

  final String documentsDirectory;
  final String? temporaryDirectory;

  Directory get _root => Directory(p.join(documentsDirectory, 'secure_media'));

  Future<String> importFile(String tempPath, {required String draftId, required String name}) async {
    final dir = Directory(p.join(_root.path, draftId));
    await dir.create(recursive: true);
    final ext = p.extension(tempPath).isEmpty ? '' : p.extension(tempPath).toLowerCase();
    final stamp = DateTime.now().millisecondsSinceEpoch;
    final target = File(p.join(dir.path, '${name}_$stamp$ext'));
    final source = File(tempPath);
    try {
      await source.rename(target.path);
    } on FileSystemException {
      // Rename fails across volumes; fall back to copy + delete.
      await source.copy(target.path);
      await _safeDelete(source);
    }
    return target.path;
  }

  Future<void> deleteFile(String path) => _safeDelete(File(path));

  /// Removes all private media and any leftovers in the temporary directory
  /// (camera / image-picker caches).
  Future<void> wipeAll() async {
    if (await _root.exists()) await _root.delete(recursive: true);
    final tmp = temporaryDirectory;
    if (tmp != null) {
      final dir = Directory(tmp);
      if (await dir.exists()) {
        await for (final entity in dir.list()) {
          try {
            await entity.delete(recursive: true);
          } on FileSystemException {
            // Some system-owned temp entries cannot be deleted; ignore them.
          }
        }
      }
    }
  }

  Future<void> _safeDelete(File f) async {
    try {
      if (await f.exists()) await f.delete();
    } on FileSystemException {
      // Best effort.
    }
  }
}
