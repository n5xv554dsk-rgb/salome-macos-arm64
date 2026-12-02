import '../../domain/entities/entities.dart';

/// The five root families required by the product. Ids are stable so that
/// stored nodes keep pointing at the right family across app updates.
const List<FamilyRoot> kFamilyRoots = [
  FamilyRoot(id: 'safi', surname: 'صفی', description: 'خاندان صفی'),
  FamilyRoot(id: 'monajjemi', surname: 'منجمی', description: 'خاندان منجمی'),
  FamilyRoot(id: 'faghih_imani', surname: 'فقیه ایمانی', description: 'خاندان فقیه ایمانی'),
  FamilyRoot(id: 'tajvidi', surname: 'تجویدی', description: 'خاندان تجویدی'),
  FamilyRoot(id: 'bank', surname: 'بانک', description: 'خاندان بانک'),
];

typedef _Father = (String name, List<String> children);
typedef _Grandfather = (String name, List<_Father> fathers);

/// Realistic demo branches (2–3 generations) using common Iranian first
/// names. All names are fictional sample data for the stakeholder demo.
const Map<String, List<_Grandfather>> _seed = {
  'safi': [
    ('حاج محمدحسن', [
      ('علی‌اکبر', ['مهدی', 'زهرا', 'حمید']),
      ('غلامرضا', ['مریم', 'سعید']),
      ('عباس', []),
    ]),
    ('حاج ابوالقاسم', [
      ('محمود', ['فاطمه', 'رضا']),
      ('نصرالله', ['مجید']),
    ]),
    ('میرزا احمد', [
      ('حسین', ['محسن', 'طاهره']),
      ('مصطفی', []),
      ('جعفر', ['ناصر']),
    ]),
  ],
  'monajjemi': [
    ('حاج عبدالله', [
      ('اسماعیل', ['بهروز', 'پروین']),
      ('ابراهیم', ['داوود']),
    ]),
    ('حاج غلامحسین', [
      ('محمدعلی', ['منصور', 'شهلا', 'کاظم']),
      ('اصغر', []),
      ('یدالله', ['فرهاد']),
    ]),
    ('حاج رحیم', [
      ('کریم', ['سیما']),
      ('حسن', ['جواد', 'نرگس']),
    ]),
  ],
  'faghih_imani': [
    ('آیت‌الله سید محمد', [
      ('سید جلال', ['سید مرتضی', 'سیده فاطمه']),
      ('سید کمال', ['سید علی']),
      ('سید جمال', []),
    ]),
    ('حاج شیخ مهدی', [
      ('محمدباقر', ['محمدرضا', 'اکرم']),
      ('محمدتقی', ['هادی']),
    ]),
    ('حاج شیخ حسن', [
      ('عبدالحسین', ['ابوالفضل', 'معصومه']),
      ('علی‌اصغر', []),
    ]),
  ],
  'tajvidi': [
    ('استاد علی‌محمد', [
      ('هوشنگ', ['کامران', 'فریبا']),
      ('منوچهر', ['آرش']),
    ]),
    ('حاج قاسم', [
      ('محمدحسین', ['امیر', 'لیلا', 'بهزاد']),
      ('مرتضی', ['سارا']),
      ('عزیزالله', []),
    ]),
    ('حاج یوسف', [
      ('ایرج', ['پرویز']),
      ('فریدون', ['شیرین', 'کیوان']),
    ]),
  ],
  'bank': [
    ('حاج محمدصادق', [
      ('حبیب‌الله', ['مسعود', 'مهین']),
      ('فتح‌الله', ['بیژن']),
      ('ذبیح‌الله', []),
    ]),
    ('حاج اکبر', [
      ('رسول', ['احسان', 'نسرین']),
      ('مهدی', ['امید']),
    ]),
    ('حاج مرتضی', [
      ('جلیل', ['شهرام', 'منیژه']),
      ('خلیل', ['رامین']),
    ]),
  ],
};

/// Expands the compact seed into flat [FamilyNode] rows with stable ids.
List<FamilyNode> buildSeedNodes() {
  final nodes = <FamilyNode>[];
  for (final root in kFamilyRoots) {
    final branches = _seed[root.id] ?? const [];
    for (var g = 0; g < branches.length; g++) {
      final (gName, fathers) = branches[g];
      final gId = '${root.id}-g$g';
      nodes.add(FamilyNode(id: gId, familyId: root.id, name: '$gName ${root.surname}', generation: 1));
      for (var f = 0; f < fathers.length; f++) {
        final (fName, children) = fathers[f];
        final fId = '$gId-f$f';
        nodes.add(FamilyNode(
          id: fId,
          familyId: root.id,
          parentId: gId,
          name: '$fName ${root.surname}',
          generation: 2,
        ));
        for (var c = 0; c < children.length; c++) {
          nodes.add(FamilyNode(
            id: '$fId-c$c',
            familyId: root.id,
            parentId: fId,
            name: '${children[c]} ${root.surname}',
            generation: 3,
          ));
        }
      }
    }
  }
  return nodes;
}
