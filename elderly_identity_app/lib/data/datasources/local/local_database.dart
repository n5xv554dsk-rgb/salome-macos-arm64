import 'dart:convert';

import 'package:path/path.dart' as p;
import 'package:sqflite/sqflite.dart';

import '../../../domain/entities/entities.dart';
import '../../models/json_mappers.dart';
import '../../seed/family_seed.dart';

/// Thin wrapper around the on-device SQLite database.
///
/// Tables:
///  * `drafts`        – the single in-progress registration (auto-saved).
///  * `family_nodes`  – the seeded tree plus nodes added by registrations.
///  * `registrations` – submitted dossiers (JSON payload).
///
/// The database file lives in the app's private Documents directory and is
/// never shared with other apps.
class LocalDatabase {
  LocalDatabase._(this._db);

  final Database _db;

  static const _dbName = 'identity_demo.db';
  static const _draftKey = 'current';

  static Future<LocalDatabase> open({required String directory}) async {
    final db = await openDatabase(
      p.join(directory, _dbName),
      version: 1,
      onCreate: (db, version) async {
        await db.execute('CREATE TABLE drafts (id TEXT PRIMARY KEY, json TEXT NOT NULL, updated_at INTEGER NOT NULL)');
        await db.execute('''
          CREATE TABLE family_nodes (
            id TEXT PRIMARY KEY,
            family_id TEXT NOT NULL,
            parent_id TEXT,
            name TEXT NOT NULL,
            generation INTEGER NOT NULL,
            status TEXT NOT NULL,
            registration_id TEXT,
            created_at INTEGER
          )''');
        await db.execute('CREATE INDEX idx_nodes_parent ON family_nodes (family_id, parent_id)');
        await db.execute(
            'CREATE TABLE registrations (id TEXT PRIMARY KEY, tracking_code TEXT NOT NULL, json TEXT NOT NULL, created_at INTEGER NOT NULL)');
      },
    );
    final local = LocalDatabase._(db);
    await local.seedIfEmpty();
    return local;
  }

  // ---------------------------------------------------------------- seed --
  Future<void> seedIfEmpty() async {
    final count = Sqflite.firstIntValue(await _db.rawQuery('SELECT COUNT(*) FROM family_nodes')) ?? 0;
    if (count > 0) return;
    final batch = _db.batch();
    for (final node in buildSeedNodes()) {
      batch.insert('family_nodes', node.toRow());
    }
    await batch.commit(noResult: true);
  }

  // -------------------------------------------------------------- drafts --
  Future<RegistrationDraft?> loadDraft() async {
    final rows = await _db.query('drafts', where: 'id = ?', whereArgs: [_draftKey]);
    if (rows.isEmpty) return null;
    try {
      final json = jsonDecode(rows.first['json'] as String) as Map<String, Object?>;
      return RegistrationDraftJson.fromJson(json);
    } on Object {
      // A corrupted draft must never block the app: start fresh instead.
      await deleteDraft();
      return null;
    }
  }

  Future<void> saveDraft(RegistrationDraft draft) => _db.insert(
        'drafts',
        {'id': _draftKey, 'json': jsonEncode(draft.toJson()), 'updated_at': draft.updatedAt.millisecondsSinceEpoch},
        conflictAlgorithm: ConflictAlgorithm.replace,
      );

  Future<void> deleteDraft() => _db.delete('drafts', where: 'id = ?', whereArgs: [_draftKey]);

  // --------------------------------------------------------------- nodes --
  Future<List<FamilyNode>> loadNodes() async {
    final rows = await _db.query('family_nodes');
    return rows.map(FamilyNodeRow.fromRow).toList();
  }

  // -------------------------------------------------------- registration --
  Future<List<Registration>> loadRegistrations() async {
    final rows = await _db.query('registrations', orderBy: 'created_at DESC');
    final result = <Registration>[];
    for (final r in rows) {
      try {
        result.add(RegistrationJson.fromJson(jsonDecode(r['json'] as String) as Map<String, Object?>));
      } on Object {
        // Skip unreadable rows instead of crashing the demo panel.
      }
    }
    return result;
  }

  /// Saves the registration, its new tree nodes and clears the draft in one
  /// atomic transaction, so a crash can never leave half a dossier behind.
  Future<void> commitRegistration(Registration registration, List<FamilyNode> newNodes) =>
      _db.transaction((txn) async {
        for (final n in newNodes) {
          await txn.insert('family_nodes', n.toRow());
        }
        await txn.insert('registrations', {
          'id': registration.id,
          'tracking_code': registration.trackingCode,
          'json': jsonEncode(registration.toJson()),
          'created_at': registration.submittedAt.millisecondsSinceEpoch,
        });
        await txn.delete('drafts');
      });

  Future<void> insertNodes(List<FamilyNode> nodes) async {
    final batch = _db.batch();
    for (final n in nodes) {
      batch.insert('family_nodes', n.toRow(), conflictAlgorithm: ConflictAlgorithm.replace);
    }
    await batch.commit(noResult: true);
  }

  /// Deletes every demo record and restores the original sample tree.
  Future<void> wipeAndReseed() async {
    await _db.transaction((txn) async {
      await txn.delete('drafts');
      await txn.delete('registrations');
      await txn.delete('family_nodes');
    });
    await seedIfEmpty();
  }
}
