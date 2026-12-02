import 'package:flutter/foundation.dart';
import 'package:flutter_tts/flutter_tts.dart';

/// Persian text-to-speech for the «شنیدن راهنما» button.
///
/// iPadOS ships a Persian voice only when the user has downloaded it
/// (Settings › Accessibility › Spoken Content › Voices). When no Persian
/// voice is available [speak] returns `false` and the UI falls back to a
/// large on-screen text dialog instead of reading Persian with an English
/// voice (which would be unintelligible).
class TtsService {
  TtsService({FlutterTts? tts}) : _tts = tts ?? FlutterTts();

  final FlutterTts _tts;
  final ValueNotifier<bool> isSpeaking = ValueNotifier(false);
  bool? _persianAvailable;

  static const _locales = ['fa-IR', 'fa'];

  Future<bool> _ensureReady() async {
    if (_persianAvailable != null) return _persianAvailable!;
    try {
      String? chosen;
      for (final l in _locales) {
        final ok = await _tts.isLanguageAvailable(l);
        if (ok == true || ok == 1) {
          chosen = l;
          break;
        }
      }
      if (chosen == null) {
        // Some engines report languages only through the list.
        final langs = (await _tts.getLanguages as List?)?.map((e) => e.toString()).toList() ?? const [];
        chosen = langs.where((l) => l.toLowerCase().startsWith('fa')).firstOrNull;
      }
      if (chosen == null) return _persianAvailable = false;
      await _tts.setLanguage(chosen);
      await _tts.setSpeechRate(defaultTargetPlatform == TargetPlatform.iOS ? 0.42 : 0.8); // slower, calm
      await _tts.setPitch(1.0);
      await _tts.setVolume(1.0);
      await _tts.awaitSpeakCompletion(false);
      if (defaultTargetPlatform == TargetPlatform.iOS) {
        // Play even when the iPad's silent switch is on.
        await _tts.setSharedInstance(true);
        await _tts.setIosAudioCategory(
          IosTextToSpeechAudioCategory.playback,
          [IosTextToSpeechAudioCategoryOptions.duckOthers],
          IosTextToSpeechAudioMode.spokenAudio,
        );
      }
      _tts.setStartHandler(() => isSpeaking.value = true);
      _tts.setCompletionHandler(() => isSpeaking.value = false);
      _tts.setCancelHandler(() => isSpeaking.value = false);
      _tts.setErrorHandler((_) => isSpeaking.value = false);
      return _persianAvailable = true;
    } on Object {
      return _persianAvailable = false;
    }
  }

  /// Returns `false` when no Persian voice could be used.
  Future<bool> speak(String text) async {
    if (!await _ensureReady()) return false;
    try {
      await _tts.stop();
      isSpeaking.value = true;
      await _tts.speak(text);
      return true;
    } on Object {
      isSpeaking.value = false;
      return false;
    }
  }

  Future<void> stop() async {
    try {
      await _tts.stop();
    } on Object {
      // ignore
    }
    isSpeaking.value = false;
  }
}
