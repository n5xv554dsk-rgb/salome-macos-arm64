import 'package:speech_to_text/speech_recognition_error.dart';
import 'package:speech_to_text/speech_to_text.dart';

enum SpeechStartResult { started, permissionDenied, persianUnavailable, failed }

/// Persian speech-to-text used for dictating the home address.
///
/// Apple's on-device recognizer may not offer Persian on every iPad / iOS
/// version. We look for a `fa` locale and report [SpeechStartResult.persianUnavailable]
/// instead of silently recognizing Persian speech as English.
class SpeechService {
  SpeechService({SpeechToText? stt}) : _stt = stt ?? SpeechToText();

  final SpeechToText _stt;
  bool _initialized = false;
  bool _permissionDenied = false;
  String? _localeId;

  bool get isListening => _stt.isListening;

  Future<SpeechStartResult> start({
    required void Function(String text, bool isFinal) onResult,
    required void Function() onDone,
  }) async {
    try {
      if (!_initialized) {
        _initialized = await _stt.initialize(
          onError: (SpeechRecognitionError e) {
            if (e.errorMsg.contains('permission')) _permissionDenied = true;
            onDone();
          },
          onStatus: (status) {
            if (status == SpeechToText.doneStatus || status == SpeechToText.notListeningStatus) onDone();
          },
        );
        if (!_initialized) {
          return _permissionDenied || !await _stt.hasPermission
              ? SpeechStartResult.permissionDenied
              : SpeechStartResult.failed;
        }
        final locales = await _stt.locales();
        _localeId = locales
            .map((l) => l.localeId)
            .where((id) => id.toLowerCase().replaceAll('-', '_').startsWith('fa'))
            .firstOrNull;
      }
      if (_localeId == null) return SpeechStartResult.persianUnavailable;
      await _stt.listen(
        onResult: (r) => onResult(r.recognizedWords, r.finalResult),
        listenOptions: SpeechListenOptions(
          localeId: _localeId,
          listenFor: const Duration(seconds: 60),
          // Older speakers pause more often while thinking of the next part.
          pauseFor: const Duration(seconds: 6),
          partialResults: true,
          cancelOnError: true,
        ),
      );
      return SpeechStartResult.started;
    } on Object {
      return SpeechStartResult.failed;
    }
  }

  Future<void> stop() async {
    try {
      await _stt.stop();
    } on Object {
      // ignore
    }
  }
}
