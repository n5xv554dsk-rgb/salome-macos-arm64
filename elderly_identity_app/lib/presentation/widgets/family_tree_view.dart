import 'dart:math' as math;
import 'dart:ui' as ui;

import 'package:material_ui/material_ui.dart';

import '../../core/l10n/fa_strings.dart';
import '../../core/theme/app_theme.dart';
import '../../domain/services/family_tree_logic.dart';

/// Crisp, high-contrast hierarchical diagram of one lineage.
///
/// Design notes for older users:
///  * Only the relevant branch is drawn (root → grandfathers → fathers →
///    children), so the diagram fits the screen without pinch-zoom.
///  * The lineage path is drawn with thick blue connectors and filled nodes;
///    the user's own node is green with a «شما» label; pending nodes have a
///    dashed amber border AND the text «در انتظار تایید» (not color alone).
///  * Connectors are painted with a [CustomPainter]; nodes are real widgets
///    so text renders sharply and is read by VoiceOver / TalkBack.
class FamilyTreeView extends StatelessWidget {
  const FamilyTreeView({super.key, required this.preview, this.large = false, this.showLegend = true});

  final TreePreview preview;
  final bool large;
  final bool showLegend;

  @override
  Widget build(BuildContext context) {
    final preferredW = large ? 200.0 : 160.0;
    // Below this width names become hard to read; scroll instead.
    const minNodeW = 118.0;
    final nodeH = large ? 96.0 : 86.0;
    final hGap = large ? 22.0 : 12.0;
    final vGap = large ? 64.0 : 52.0;
    const margin = 8.0;

    final rows = <List<TreeNodeView>>[for (final l in preview.levels) l.nodes];
    final maxCount = rows.fold<int>(1, (m, r) => math.max(m, r.length));

    return LayoutBuilder(builder: (context, constraints) {
      final available = constraints.maxWidth.isFinite ? constraints.maxWidth : 800.0;
      // Shrink nodes to fit the panel first, so seniors never need to pan.
      final fitW = (available - margin * 2 - (maxCount - 1) * hGap) / maxCount;
      final nodeW = fitW.clamp(minNodeW, preferredW).toDouble();
      final needed = maxCount * nodeW + (maxCount - 1) * hGap + margin * 2;
      final canvasW = math.max(available, needed);
      final canvasH = margin * 2 + nodeH * (rows.length + 1) + vGap * rows.length;
      final rtl = Directionality.of(context) == TextDirection.rtl;

      Offset centerOf(int row, int index, int count) {
        final rowW = count * nodeW + (count - 1) * hGap;
        final start = (canvasW - rowW) / 2;
        var x = start + index * (nodeW + hGap) + nodeW / 2;
        if (rtl) x = canvasW - x;
        final y = margin + nodeH / 2 + (row + 1) * (nodeH + vGap);
        return Offset(x, y);
      }

      final rootCenter = Offset(canvasW / 2, margin + nodeH / 2);
      final positioned = <Widget>[];
      final edges = <_Edge>[];
      final centers = <String, Offset>{};

      for (var r = 0; r < rows.length; r++) {
        final level = preview.levels[r];
        final parentCenter = level.parentId == null ? rootCenter : (centers[level.parentId] ?? rootCenter);
        for (var i = 0; i < rows[r].length; i++) {
          final node = rows[r][i];
          final c = centerOf(r, i, rows[r].length);
          centers[node.id] = c;
          edges.add(_Edge(
            from: parentCenter.translate(0, nodeH / 2),
            to: c.translate(0, -nodeH / 2),
            highlighted: node.isOnPath,
            dashed: node.isPending,
          ));
          positioned.add(Positioned(
            left: c.dx - nodeW / 2,
            top: c.dy - nodeH / 2,
            width: nodeW,
            height: nodeH,
            child: _NodeBox(node: node, large: large),
          ));
        }
      }

      final tree = SizedBox(
        width: canvasW,
        height: canvasH,
        child: Stack(children: [
          Positioned.fill(child: CustomPaint(painter: _EdgePainter(edges))),
          Positioned(
            left: rootCenter.dx - math.max(nodeW * 0.65, 105),
            top: margin,
            width: math.max(nodeW * 1.3, 210),
            height: nodeH,
            child: _RootBox(title: FaStrings.familyTitle(preview.rootTitle), large: large),
          ),
          ...positioned,
        ]),
      );

      return Semantics(
        label: '${FaStrings.lineagePath}: ${[FaStrings.familyTitle(preview.rootTitle), ...preview.pathNames].join('، ')}',
        child: Column(
          mainAxisSize: MainAxisSize.min,
          crossAxisAlignment: CrossAxisAlignment.stretch,
          children: [
            ExcludeSemantics(
              child: canvasW > available
                  ? SingleChildScrollView(scrollDirection: Axis.horizontal, child: tree)
                  : tree,
            ),
            if (showLegend) ...[const SizedBox(height: 12), const _Legend()],
          ],
        ),
      );
    });
  }
}

class _Edge {
  const _Edge({required this.from, required this.to, required this.highlighted, required this.dashed});
  final Offset from;
  final Offset to;
  final bool highlighted;
  final bool dashed;
}

class _EdgePainter extends CustomPainter {
  _EdgePainter(this.edges);
  final List<_Edge> edges;

  @override
  void paint(Canvas canvas, Size size) {
    // Draw dim edges first so highlighted connectors stay on top.
    final ordered = [...edges]..sort((a, b) => (a.highlighted ? 1 : 0) - (b.highlighted ? 1 : 0));
    for (final e in ordered) {
      final paint = Paint()
        ..style = PaintingStyle.stroke
        ..strokeCap = StrokeCap.round
        ..strokeJoin = StrokeJoin.round
        ..strokeWidth = e.highlighted ? 5 : 2
        ..color = e.highlighted ? AppColors.primary : const Color(0xFF9A9384);
      final midY = (e.from.dy + e.to.dy) / 2;
      final path = Path()
        ..moveTo(e.from.dx, e.from.dy)
        ..lineTo(e.from.dx, midY)
        ..lineTo(e.to.dx, midY)
        ..lineTo(e.to.dx, e.to.dy);
      if (e.dashed) {
        _drawDashed(canvas, path, paint);
      } else {
        canvas.drawPath(path, paint);
      }
    }
  }

  void _drawDashed(Canvas canvas, Path path, Paint paint) {
    const dash = 10.0, gap = 7.0;
    for (final ui.PathMetric metric in path.computeMetrics()) {
      var d = 0.0;
      while (d < metric.length) {
        canvas.drawPath(metric.extractPath(d, math.min(d + dash, metric.length)), paint);
        d += dash + gap;
      }
    }
  }

  @override
  bool shouldRepaint(_EdgePainter old) => old.edges != edges;
}

class _RootBox extends StatelessWidget {
  const _RootBox({required this.title, required this.large});
  final String title;
  final bool large;

  @override
  Widget build(BuildContext context) => Container(
        alignment: Alignment.center,
        padding: const EdgeInsets.symmetric(horizontal: 8),
        decoration: BoxDecoration(
          color: AppColors.primaryDark,
          borderRadius: BorderRadius.circular(18),
          boxShadow: const [BoxShadow(color: Color(0x33000000), blurRadius: 6, offset: Offset(0, 3))],
        ),
        child: Row(
          mainAxisAlignment: MainAxisAlignment.center,
          children: [
            Icon(Icons.account_tree_rounded, color: Colors.white, size: large ? 32 : 26),
            const SizedBox(width: 8),
            Flexible(
              child: Text(
                title,
                maxLines: 2,
                overflow: TextOverflow.ellipsis,
                textAlign: TextAlign.center,
                style: TextStyle(color: Colors.white, fontSize: large ? 24 : 20, fontWeight: FontWeight.w800),
              ),
            ),
          ],
        ),
      );
}

class _NodeBox extends StatelessWidget {
  const _NodeBox({required this.node, required this.large});
  final TreeNodeView node;
  final bool large;

  @override
  Widget build(BuildContext context) {
    final Color bg;
    final Color fg;
    final Color borderColor;
    if (node.isCurrentUser) {
      bg = AppColors.success;
      fg = Colors.white;
      borderColor = AppColors.success;
    } else if (node.isOnPath) {
      bg = node.isPending ? AppColors.warningSoft : AppColors.primary;
      fg = node.isPending ? AppColors.warning : Colors.white;
      borderColor = node.isPending ? AppColors.warning : AppColors.primary;
    } else {
      bg = AppColors.surface;
      fg = AppColors.ink;
      borderColor = node.isPending ? AppColors.warning : const Color(0xFF8A8475);
    }
    final fontSize = large ? 20.0 : 17.0;
    final badge = node.isCurrentUser
        ? FaStrings.you
        : node.isPending
            ? FaStrings.pendingApproval
            : (node.isRegisteredUser ? FaStrings.registeredBadge : null);

    final content = Container(
      alignment: Alignment.center,
      padding: const EdgeInsets.symmetric(horizontal: 8, vertical: 6),
      decoration: BoxDecoration(
        color: bg,
        borderRadius: BorderRadius.circular(16),
        border: node.isPending ? null : Border.all(color: borderColor, width: node.isOnPath ? 3 : 2),
        boxShadow: node.isOnPath
            ? const [BoxShadow(color: Color(0x40000000), blurRadius: 8, offset: Offset(0, 3))]
            : null,
      ),
      child: Column(
        mainAxisAlignment: MainAxisAlignment.center,
        children: [
          Row(
            mainAxisAlignment: MainAxisAlignment.center,
            children: [
              if (node.isCurrentUser) ...[Icon(Icons.star_rounded, color: fg, size: fontSize + 4), const SizedBox(width: 4)],
              Flexible(
                child: Text(
                  node.name,
                  maxLines: 2,
                  overflow: TextOverflow.ellipsis,
                  textAlign: TextAlign.center,
                  style: TextStyle(
                    color: fg,
                    fontSize: fontSize,
                    height: 1.3,
                    fontWeight: node.isOnPath ? FontWeight.w800 : FontWeight.w600,
                  ),
                ),
              ),
            ],
          ),
          if (badge != null)
            Text(
              badge,
              maxLines: 1,
              style: TextStyle(color: fg, fontSize: fontSize - 3, fontWeight: FontWeight.w700, height: 1.3),
            ),
        ],
      ),
    );

    if (!node.isPending) return content;
    return CustomPaint(
      foregroundPainter: _DashedRRectPainter(color: borderColor, strokeWidth: node.isOnPath ? 3.5 : 2.5),
      child: content,
    );
  }
}

class _DashedRRectPainter extends CustomPainter {
  _DashedRRectPainter({required this.color, required this.strokeWidth});
  final Color color;
  final double strokeWidth;

  @override
  void paint(Canvas canvas, Size size) {
    final paint = Paint()
      ..color = color
      ..strokeWidth = strokeWidth
      ..style = PaintingStyle.stroke;
    final rrect = RRect.fromRectAndRadius(Offset.zero & size, const Radius.circular(16));
    final path = Path()..addRRect(rrect.deflate(strokeWidth / 2));
    for (final metric in path.computeMetrics()) {
      var d = 0.0;
      while (d < metric.length) {
        canvas.drawPath(metric.extractPath(d, math.min(d + 9, metric.length)), paint);
        d += 15;
      }
    }
  }

  @override
  bool shouldRepaint(_DashedRRectPainter old) => old.color != color || old.strokeWidth != strokeWidth;
}

class _Legend extends StatelessWidget {
  const _Legend();

  @override
  Widget build(BuildContext context) {
    Widget item(Color color, String label, {bool dashed = false}) => Row(
          mainAxisSize: MainAxisSize.min,
          children: [
            Container(
              width: 26,
              height: 26,
              decoration: BoxDecoration(
                color: dashed ? AppColors.warningSoft : color,
                borderRadius: BorderRadius.circular(6),
                border: Border.all(color: color, width: 2.5),
              ),
            ),
            const SizedBox(width: 8),
            Text(label, style: const TextStyle(fontSize: 18, fontWeight: FontWeight.w600)),
          ],
        );
    return Wrap(
      alignment: WrapAlignment.center,
      spacing: 22,
      runSpacing: 10,
      children: [
        item(AppColors.primary, FaStrings.legendPath),
        item(AppColors.success, FaStrings.legendYou),
        item(AppColors.warning, FaStrings.legendPending, dashed: true),
      ],
    );
  }
}
