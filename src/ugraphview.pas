(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of FPC understand                                        *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit ugraphview;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Controls, Graphics, StdCtrls, Forms, Types, ugraphs;

Const
  Grid_step = 8;
  MinZoom = 0.1;
  MaxZoom = 3;

  ColorUses = TColor($00C86414); // Kanten die von einem Selektierten Knoten weg gehen
  ColorUsedBy = TColor($000078E6); // Kanten die auf einen Selektierten Knoten zeigen
  ColorCycle = TColor($002020C0); // Kanten die Teil eines Zyklus sind
  ColorExternal = TColor($00E8E8E8); // Knoten die nicht zum Projekt gehören

Type

  TNodeTextEvent = Function(Sender: TObject; NodeIndex: Integer): String Of Object;
  TNodeColorEvent = Function(Sender: TObject; NodeIndex: Integer): TColor Of Object;

  TMouseMode = (mmNone, mmClick, mmDragNodes, mmRectangle, mmPan);

  TBezier = Array[0..3] Of TPoint;

  TLegendEntry = Record
    Color: TColor;
    Text: String;
  End;

  { TGraphView }

  (*
   * Erweitert die TGraphBox um alles was es braucht um größere Graphen bedienen zu können:
   *
   *  - Zoom (Strg + Mausrad), Verschieben (mittlere Maustaste oder Leertaste + linke Maustaste)
   *  - Anwahl, Rahmen Anwahl und Verschieben der Knoten
   *  - Hervorheben der Kanten der angewählten Knoten
   *  - Anordnen der Knoten
   *
   * Die Knoten Positionen sind immer in "Welt" Koordinaten (= Pixel bei Zoom 1), damit sind sie zu den alten Projektdateien kompatibel.
   * Bildschirm = Welt * Zoom - Offset
   *)
  TGraphView = Class(TGraphBox)
  private
    fZoom: Double;
    fAutoFit: Boolean; // True, so lange der User den Ausschnitt nicht selbst verändert hat
    fAutoFitMinZoom: Double;
    fMeasure: TBitmap; // Zum Ausmessen der Texte, das geht dann auch wenn das Fenster noch nicht sichtbar ist
    fWidths: Array Of Record // Cache für die Textbreiten
      Caption: String;
      Width: Integer;
    End;
    fRects: Array Of TRect; // Die Knoten in Welt Koordinaten
    fNodeHeight: Integer;
    fIndirect: Array Of Array Of Boolean; // [Knoten, Kante] = True, wenn die Kante nur eine "Abkürzung" ist, siehe HideIndirectEdges
    fIndirectHash: Cardinal;
    fLegend: Array Of TLegendEntry;
    fStripeColors: Array Of TColor; // Von gut nach schlecht

    fMouseMode: TMouseMode;
    fDownPos: TPoint; // Bildschirmkoordinaten
    fMovePos: TPoint; // Bildschirmkoordinaten
    fDownOffset: TPoint;
    fClickedNode: integer;
    fDragRest: TPoint; // Der Anteil der Verschiebung der kleiner als das Raster ist

    fHorzScrollBar, fVertScrollBar: TScrollBar;
    fUpdatingScrollBars: Boolean;
    fShowHiddenNodes: Boolean;
    fHideIndirectEdges: Boolean;

    Procedure SetHideIndirectEdges(AValue: Boolean);
    Procedure SetHorzScrollBar(AValue: TScrollBar);
    Procedure SetShowHiddenNodes(AValue: Boolean);
    Procedure SetVertScrollBar(AValue: TScrollBar);
    Procedure ScrollBarChange(Sender: TObject);

    Procedure UpdateRects;
    Procedure UpdateIndirectEdges;
    Function NodeShown(Index: Integer): Boolean;
    Function EdgeCurve(StartNode, EndNode: Integer; aZoom: Double; Const aOffset: TPoint): TBezier;
    Procedure DrawEdge(Const aCanvas: TCanvas; Const Curve: TBezier; aColor: TColor; aWidth: integer; aZoom: Double);
    Procedure DrawNode(Const aCanvas: TCanvas; Index: Integer; aZoom: Double; Const aOffset: TPoint; aFaded: Boolean);
    Procedure DrawGraph(Const aCanvas: TCanvas; aZoom: Double; Const aOffset: TPoint; Const ClipRect: TRect);
    Procedure DrawLegend;
    Function LegendHeight: Integer;

    Function GraphBounds(OnlyVisible: Boolean): TRect; // In Welt Koordinaten, Leer wenn es keine Knoten gibt
    Procedure SetNodeCenter(Index, X, Y: Integer);
    Function PlaceInRows(Const Nodes: TIntegerDynArray; aLeft, aTop, aWidth: Integer): Integer; // Gibt die Unterkante zurück
    Procedure ArrangeComponent(Const Nodes: TIntegerDynArray);
    Procedure ViewChanged; // Muss nach jeder Änderung am Ausschnitt aufgerufen werden
  protected
    Procedure Paint; override;
    Procedure Resize; override;
    Procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    Procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    Procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
  public
    Grid: Boolean; // True, dann werden die Knoten am Raster ausgerichtet
    EmptyText: String; // Wird angezeigt, wenn es keine Knoten gibt
    LegendStripes: String; // Beschriftung der Legende für die Farbstreifen
    LegendUses, LegendUsedBy: String; // Beschriftung der Legende für die Kanten der Selektierten Knoten

    OnNodesMoved: TNotifyEvent; // Der User hat Knoten verschoben
    OnSelectionChanged: TNotifyEvent;
    OnViewChanged: TNotifyEvent; // Zoom oder Ausschnitt haben sich geändert
    OnGetNodeHint: TNodeTextEvent;
    OnGetNodeStripe: TNodeColorEvent; // Farbe des Streifens links im Knoten, clNone = kein Streifen

    Property Zoom: Double read fZoom;
    Property ShowHiddenNodes: Boolean read fShowHiddenNodes write SetShowHiddenNodes; // Zeigt ausgeblendete Knoten als Umriss
    Property HideIndirectEdges: Boolean read fHideIndirectEdges write SetHideIndirectEdges; // Blendet a -> c aus, wenn es auch a -> b -> c gibt
    Property HorzScrollBar: TScrollBar read fHorzScrollBar write SetHorzScrollBar;
    Property VertScrollBar: TScrollBar read fVertScrollBar write SetVertScrollBar;

    Constructor Create(AOwner: TComponent); override;
    Destructor Destroy; override;

    Procedure AddLegend(aColor: TColor; aText: String);
    Procedure SetLegendStripeColors(Const aColors: Array Of TColor);

    // Ausschnitt
    Procedure ZoomAt(Factor: Double; X, Y: Integer); // X, Y = Bildschirmkoordinaten des Punktes der stehen bleiben soll
    Procedure ZoomBy(Factor: Double); // Zoom um die Mitte
    Procedure ZoomReset;
    Procedure FitToWindow(aMinZoom: Double = MinZoom);
    Procedure ScrollBy(DeltaX, DeltaY: Integer); reintroduce;
    Procedure CenterNode(Index: Integer); // Verschiebt den Ausschnitt so, dass der Knoten sichtbar ist
    Function HandleMouseWheel(Shift: TShiftState; WheelDelta: Integer; ScreenPos: TPoint): Boolean; // False, wenn sich die Maus nicht über dem Graphen befindet

    // Anwahl
    Function NodeAt(X, Y: Integer): Integer; // Bildschirmkoordinaten, -1 = kein Knoten
    Function SelectedCount: Integer;
    Function MarkedCount: Integer;
    Procedure SelectNode(Index: Integer; KeepSelection: Boolean = false); // -1 = Alles Abwählen
    Procedure SelectAll;
    Procedure HideUnrelated; // Blendet alle Knoten aus, die weder angewählt noch direkt mit einem angewählten verbunden sind

    // Anordnen
    Procedure ArrangeByDependency; // Alle sichtbaren Knoten
    Procedure ArrangeAsCircle; // Alle sichtbaren Knoten
    Procedure ArrangeOutOfRange; // Holt alle Knoten die nicht im Ausschnitt zu sehen sind unter die sichtbaren Knoten
    Procedure ArrangeBelow(Const Nodes: TIntegerDynArray); // Stellt die übergebenen Knoten in Zeilen unter alle anderen Sichtbaren
    Procedure SeparateNodes(Const Nodes: TIntegerDynArray); // Wie ArrangeBelow, aber nur wenn die Knoten andere verdecken
    Procedure AlignToGrid;

    Function RenderToPNG: TPortableNetworkGraphic; // Der gesamte Graph als Bild
  End;

  (*
   * Mischt 2 Farben, Percent = Anteil von b
   *)
Function BlendColors(a, b: TColor; Percent: Integer): TColor;

(*
 * Schwarz oder Weis, je nachdem was auf der Hintergrundfarbe besser zu lesen ist
 *)
Function ReadableTextColor(Background: TColor): TColor;

Implementation

Uses math, LCLIntf, LCLType, LvlGraphCtrl;

Const
  NodeBorderX = 10; // Abstand Text zum Rand
  NodeBorderY = 5;
  StripeWidth = 4;
  GraphBorder = 24; // Platz um den Graphen herum
  GapX = 20; // Abstand der Knoten beim Anordnen
  GapY = 44;

Function BlendColors(a, b: TColor; Percent: Integer): TColor;
  Function Mix(x, y: Byte): Byte;
  Begin
    result := (x * (100 - Percent) + y * Percent) Div 100;
  End;
Begin
  a := ColorToRGB(a);
  b := ColorToRGB(b);
  result := RGBToColor(Mix(Red(a), Red(b)), Mix(Green(a), Green(b)), Mix(Blue(a), Blue(b)));
End;

Function ReadableTextColor(Background: TColor): TColor;
Begin
  Background := ColorToRGB(Background);
  If Red(Background) * 299 + Green(Background) * 587 + Blue(Background) * 114 > 128000 Then Begin
    result := clBlack;
  End
  Else Begin
    result := clWhite;
  End;
End;

{ TGraphView }

Constructor TGraphView.Create(AOwner: TComponent);
Begin
  Inherited Create(AOwner);
  Autoselect := false; // Die Maus wird hier komplett selbst ausgewertet
  fMeasure := TBitmap.Create;
  fMeasure.SetSize(1, 1);
  fZoom := 1;
  fAutoFit := true;
  fAutoFitMinZoom := MinZoom;
  fRects := Nil;
  fWidths := Nil;
  fIndirect := Nil;
  fLegend := Nil;
  fMouseMode := mmNone;
  fClickedNode := -1;
  fHorzScrollBar := Nil;
  fVertScrollBar := Nil;
  fUpdatingScrollBars := false;
  fShowHiddenNodes := false;
  fHideIndirectEdges := false;
  Grid := true;
  ShowHint := true;
End;

Destructor TGraphView.Destroy;
Begin
  fMeasure.Free;
  Inherited Destroy;
End;

Procedure TGraphView.AddLegend(aColor: TColor; aText: String);
Begin
  setlength(fLegend, length(fLegend) + 1);
  fLegend[high(fLegend)].Color := aColor;
  fLegend[high(fLegend)].Text := aText;
End;

Procedure TGraphView.SetLegendStripeColors(Const aColors: Array Of TColor);
Var
  i: Integer;
Begin
  setlength(fStripeColors, length(aColors));
  For i := 0 To high(aColors) Do fStripeColors[i] := aColors[i];
End;

Procedure TGraphView.SetHideIndirectEdges(AValue: Boolean);
Begin
  If fHideIndirectEdges = AValue Then Exit;
  fHideIndirectEdges := AValue;
  Invalidate;
End;

Procedure TGraphView.SetShowHiddenNodes(AValue: Boolean);
Begin
  If fShowHiddenNodes = AValue Then Exit;
  fShowHiddenNodes := AValue;
  Invalidate;
End;

Procedure TGraphView.SetHorzScrollBar(AValue: TScrollBar);
Begin
  fHorzScrollBar := AValue;
  fHorzScrollBar.OnChange := @ScrollBarChange;
End;

Procedure TGraphView.SetVertScrollBar(AValue: TScrollBar);
Begin
  fVertScrollBar := AValue;
  fVertScrollBar.OnChange := @ScrollBarChange;
End;

Procedure TGraphView.ScrollBarChange(Sender: TObject);
Var
  p: TPoint;
Begin
  If fUpdatingScrollBars Then exit;
  p := Offset;
  If Sender = fHorzScrollBar Then p.x := fHorzScrollBar.Position;
  If Sender = fVertScrollBar Then p.y := fVertScrollBar.Position;
  If p <> Offset Then fAutoFit := false;
  Offset := p;
End;

Procedure TGraphView.UpdateRects;
Var
  i, h: Integer;
  n: TNode;
Begin
  // Da die Knoten jederzeit von außen geändert werden können wird das immer neu berechnet, teuer sind nur die Texte
  fMeasure.Canvas.Font.Assign(Font);
  h := fMeasure.Canvas.TextHeight('Ag');
  fNodeHeight := h + 2 * NodeBorderY;
  setlength(fRects, Graph.NodeCount);
  setlength(fWidths, Graph.NodeCount);
  For i := 0 To high(fRects) Do Begin
    n := Graph.Node[i];
    If (fWidths[i].Width = 0) Or (fWidths[i].Caption <> n.Caption) Then Begin
      fWidths[i].Caption := n.Caption;
      fWidths[i].Width := fMeasure.Canvas.TextWidth(n.Caption);
    End;
    fRects[i].Left := n.Position.x - fWidths[i].Width Div 2 - NodeBorderX;
    fRects[i].Right := fRects[i].Left + fWidths[i].Width + 2 * NodeBorderX;
    fRects[i].Top := n.Position.y - fNodeHeight Div 2;
    fRects[i].Bottom := fRects[i].Top + fNodeHeight;
  End;
End;

Function TGraphView.NodeShown(Index: Integer): Boolean;
Begin
  result := fShowHiddenNodes Or Graph.IsNodeVisible(Index);
End;

Procedure TGraphView.UpdateIndirectEdges;
Var
  Reach: Array Of Array Of Boolean;
  Nodes: Array Of TNode;

  Procedure Visit(aFrom, aNode: Integer);
  Var
    k, t: Integer;
  Begin
    For k := 0 To high(Nodes[aNode].Edges) Do Begin
      t := Nodes[aNode].Edges[k].EndIndex;
      If Nodes[t].Visible And (Not Reach[aFrom, t]) Then Begin
        Reach[aFrom, t] := true;
        Visit(aFrom, t);
      End;
    End;
  End;

  Function SameCycle(a, b: Integer): Boolean;
  Begin
    result := Reach[a, b] And Reach[b, a];
  End;

Var
  i, j, k, a, b: Integer;
  hash: Cardinal;
Begin
{$PUSH}{$Q-}{$R-}
  Nodes := Nil;
  setlength(Nodes, Graph.NodeCount);
  hash := length(Nodes);
  For i := 0 To high(Nodes) Do Begin
    Nodes[i] := Graph.Node[i];
    hash := hash * 31 + Cardinal(length(Nodes[i].Edges)) * 2 + ord(Nodes[i].Visible);
    For j := 0 To high(Nodes[i].Edges) Do Begin
      hash := hash * 31 + Cardinal(Nodes[i].Edges[j].EndIndex);
    End;
  End;
{$POP}
  If (hash = fIndirectHash) And (length(fIndirect) = length(Nodes)) Then exit;
  fIndirectHash := hash;
  Reach := Nil;
  setlength(Reach, length(Nodes), length(Nodes));
  For i := 0 To high(Nodes) Do Begin
    If Nodes[i].Visible Then Visit(i, i);
  End;
  fIndirect := Nil;
  setlength(fIndirect, length(Nodes));
  For i := 0 To high(Nodes) Do Begin
    setlength(fIndirect[i], length(Nodes[i].Edges));
    For j := 0 To high(Nodes[i].Edges) Do Begin
      fIndirect[i, j] := false;
      a := Nodes[i].Edges[j].EndIndex;
      If (a = i) Or SameCycle(i, a) Then Continue;
      // Gibt es noch einen anderen direkten Nachfolger über den man auch nach a kommt ?
      For k := 0 To high(Nodes[i].Edges) Do Begin
        b := Nodes[i].Edges[k].EndIndex;
        If (b <> a) And (b <> i) And Nodes[b].Visible And Reach[b, a] And
          (Not SameCycle(a, b)) And (Not SameCycle(i, b)) Then Begin
          fIndirect[i, j] := true;
          break;
        End;
      End;
    End;
  End;
End;

Function TGraphView.EdgeCurve(StartNode, EndNode: Integer; aZoom: Double;
  Const aOffset: TPoint): TBezier;
Var
  s, e: TRect;
  sx, ex, d, w: integer;
  i: Integer;
Begin
  s := fRects[StartNode];
  e := fRects[EndNode];
  sx := (s.Left + s.Right) Div 2;
  ex := (e.Left + e.Right) Div 2;
  If StartNode = EndNode Then Begin
    // Zeigt auf sich selbst -> Bogen rechts vom Knoten
    result[0] := point(s.Right, s.Top + fNodeHeight Div 4);
    result[1] := point(s.Right + 28, s.Top - fNodeHeight Div 2);
    result[2] := point(s.Right + 28, s.Bottom + fNodeHeight Div 2);
    result[3] := point(s.Right, s.Bottom - fNodeHeight Div 4);
  End
  Else If e.Top >= s.Bottom + 4 Then Begin
    // Ziel liegt unterhalb
    w := (s.Right - s.Left) Div 3;
    sx := sx + EnsureRange((ex - sx) Div 6, -w, w);
    w := (e.Right - e.Left) Div 3;
    ex := ex + EnsureRange((sx - ex) Div 6, -w, w);
    d := max(12, (e.Top - s.Bottom) Div 2);
    result[0] := point(sx, s.Bottom);
    result[1] := point(sx, s.Bottom + d);
    result[2] := point(ex, e.Top - d);
    result[3] := point(ex, e.Top);
  End
  Else If e.Bottom <= s.Top - 4 Then Begin
    // Ziel liegt oberhalb, etwas nach Rechts versetzt, damit a -> b nicht auf b -> a liegt
    sx := sx + (s.Right - s.Left) Div 4;
    ex := ex + (e.Right - e.Left) Div 4;
    d := max(12, (s.Top - e.Bottom) Div 2);
    result[0] := point(sx, s.Top);
    result[1] := point(sx, s.Top - d);
    result[2] := point(ex, e.Bottom + d);
    result[3] := point(ex, e.Bottom);
  End
  Else Begin
    // Beide in der selben Zeile -> Bogen unten herum, sonst geht die Kante durch die Knoten dazwischen
    d := 16 + abs(ex - sx) Div 10;
    If ex > sx Then Begin
      sx := sx + (s.Right - s.Left) Div 4;
      ex := ex - (e.Right - e.Left) Div 4;
    End
    Else Begin
      sx := sx - (s.Right - s.Left) Div 4;
      ex := ex + (e.Right - e.Left) Div 4;
    End;
    result[0] := point(sx, s.Bottom);
    result[1] := point(sx, max(s.Bottom, e.Bottom) + d);
    result[2] := point(ex, max(s.Bottom, e.Bottom) + d);
    result[3] := point(ex, e.Bottom);
  End;
  For i := 0 To 3 Do Begin
    result[i] := point(round(result[i].x * aZoom) - aOffset.x, round(result[i].y * aZoom) - aOffset.y);
  End;
End;

Procedure TGraphView.DrawEdge(Const aCanvas: TCanvas; Const Curve: TBezier;
  aColor: TColor; aWidth: integer; aZoom: Double);
Var
  dx, dy, l, size: Double;
  p: Array[0..2] Of TPoint;
Begin
  aCanvas.Pen.Style := psSolid;
  aCanvas.Pen.Color := aColor;
  aCanvas.Pen.Width := aWidth;
  aCanvas.PolyBezier(Curve, false, true);
  // Pfeilspitze
  dx := Curve[3].x - Curve[2].x;
  dy := Curve[3].y - Curve[2].y;
  l := sqrt(dx * dx + dy * dy);
  If l < 1 Then exit;
  dx := dx / l;
  dy := dy / l;
  size := EnsureRange(8 * aZoom, 4, 14);
  p[0] := Curve[3];
  p[1] := point(round(Curve[3].x - dx * size - dy * size * 0.45), round(Curve[3].y - dy * size + dx * size * 0.45));
  p[2] := point(round(Curve[3].x - dx * size + dy * size * 0.45), round(Curve[3].y - dy * size - dx * size * 0.45));
  aCanvas.Brush.Style := bsSolid;
  aCanvas.Brush.Color := aColor;
  aCanvas.Pen.Width := 1;
  aCanvas.Polygon(p);
End;

Procedure TGraphView.DrawNode(Const aCanvas: TCanvas; Index: Integer;
  aZoom: Double; Const aOffset: TPoint; aFaded: Boolean);
Var
  n: TNode;
  r: TRect;
  c: TColor;
  s: TSize;
  Style: TTextStyle;
Begin
  n := Graph.Node[Index];
  r := fRects[Index];
  r := rect(
    round(r.Left * aZoom) - aOffset.x, round(r.Top * aZoom) - aOffset.y,
    round(r.Right * aZoom) - aOffset.x, round(r.Bottom * aZoom) - aOffset.y);
  aCanvas.Brush.Style := bsSolid;
  aCanvas.Brush.Color := n.Color;
  aCanvas.Font.Color := clBlack;
  aCanvas.Pen.Style := psSolid;
  aCanvas.Pen.Width := 1;
  aCanvas.Pen.Color := $00606060;
  If n.Marked Then Begin
    aCanvas.Brush.Color := $0090F090;
    aCanvas.Pen.Color := $00207020;
  End;
  If Not n.Visible Then Begin // Nur Umriss
    aCanvas.Brush.Color := clWhite;
    aCanvas.Pen.Style := psDot;
    aCanvas.Pen.Color := clGray;
    aCanvas.Font.Color := clGray;
  End
  Else If aFaded Then Begin
    aCanvas.Brush.Color := BlendColors(aCanvas.Brush.Color, clWhite, 60);
    aCanvas.Pen.Color := $00C8C8C8;
    aCanvas.Font.Color := $00A0A0A0;
  End;
  If n.Selected Then Begin
    If Not n.Marked Then aCanvas.Brush.Color := $00FFEBD6;
    aCanvas.Pen.Style := psSolid;
    aCanvas.Pen.Color := ColorUses;
    aCanvas.Pen.Width := 2;
  End;
  aCanvas.RoundRect(r, max(2, round(8 * aZoom)), max(2, round(8 * aZoom)));
  // Der Farbstreifen
  If assigned(OnGetNodeStripe) And n.Visible Then Begin
    c := OnGetNodeStripe(self, Index);
    If c <> clNone Then Begin
      If aFaded Then c := BlendColors(c, clWhite, 60);
      aCanvas.Brush.Color := c;
      aCanvas.FillRect(rect(r.Left + 2, r.Top + 2 + round(2 * aZoom), r.Left + 2 + max(2, round(StripeWidth * aZoom)), r.Bottom - 2 - round(2 * aZoom)));
    End;
  End;
  If abs(aCanvas.Font.Height) >= 4 Then Begin // Kleiner kann man das eh nicht mehr lesen
    s := aCanvas.TextExtent(n.Caption);
    Style := aCanvas.TextStyle;
    Style.Opaque := false;
    Style.Clipping := true;
    Style.SingleLine := true;
    aCanvas.Brush.Style := bsClear;
    aCanvas.TextRect(r, max(r.Left + 1, (r.Left + r.Right - s.cx) Div 2), (r.Top + r.Bottom - s.cy) Div 2, n.Caption, Style);
  End;
End;

Procedure TGraphView.DrawGraph(Const aCanvas: TCanvas; aZoom: Double;
  Const aOffset: TPoint; Const ClipRect: TRect);
Type
  TEdgeKind = (ekNormal, ekCycle, ekUsedBy, ekUses);
Var
  Nodes: Array Of TNode;
  Related: Array Of Boolean;
  HasSelection: Boolean;

  Function Kind(Const aEdge: TEdge; aStart: Integer): TEdgeKind;
  Begin
    If Nodes[aStart].Selected Then Begin
      result := ekUses;
    End
    Else If Nodes[aEdge.EndIndex].Selected Then Begin
      result := ekUsedBy;
    End
    Else If aEdge.CyclicMark And Nodes[aStart].Marked And Nodes[aEdge.EndIndex].Marked Then Begin
      result := ekCycle;
    End
    Else Begin
      result := ekNormal;
    End;
  End;

Var
  i, j, e, fh: Integer;
  k, aKind: TEdgeKind;
  c: TColor;
  Curve: TBezier;
  bounds, dummy, nr: TRect;
Begin
  UpdateRects;
  If fHideIndirectEdges Then UpdateIndirectEdges;
  dummy := rect(0, 0, 0, 0);
  aCanvas.Brush.Style := bsSolid;
  aCanvas.Brush.Color := clWhite;
  aCanvas.FillRect(ClipRect);
  If Graph.NodeCount = 0 Then exit;

  Nodes := Nil;
  Related := Nil;
  setlength(Nodes, Graph.NodeCount);
  setlength(Related, Graph.NodeCount);
  HasSelection := false;
  For i := 0 To high(Nodes) Do Begin
    Nodes[i] := Graph.Node[i];
    Related[i] := false;
    If Nodes[i].Selected And Nodes[i].Visible Then HasSelection := true;
  End;

  // 1. Die Kanten, die wichtigen zum Schluss damit sie oben liegen
  For k := low(TEdgeKind) To high(TEdgeKind) Do Begin
    For i := 0 To high(Nodes) Do Begin
      If Not Nodes[i].Visible Then Continue;
      For j := 0 To high(Nodes[i].Edges) Do Begin
        e := Nodes[i].Edges[j].EndIndex;
        If Not Nodes[e].Visible Then Continue;
        aKind := Kind(Nodes[i].Edges[j], i);
        If aKind <> k Then Continue;
        If aKind In [ekUses, ekUsedBy] Then Begin
          Related[i] := true;
          Related[e] := true;
        End
        Else If fHideIndirectEdges And fIndirect[i, j] Then Begin
          Continue;
        End;
        Curve := EdgeCurve(i, e, aZoom, aOffset);
        // Eine Bezierkurve verläßt nie die Hülle ihrer 4 Punkte
        bounds.Left := min(min(Curve[0].x, Curve[1].x), min(Curve[2].x, Curve[3].x)) - 8;
        bounds.Right := max(max(Curve[0].x, Curve[1].x), max(Curve[2].x, Curve[3].x)) + 8;
        bounds.Top := min(min(Curve[0].y, Curve[1].y), min(Curve[2].y, Curve[3].y)) - 8;
        bounds.Bottom := max(max(Curve[0].y, Curve[1].y), max(Curve[2].y, Curve[3].y)) + 8;
        If Not IntersectRect(dummy, bounds, ClipRect) Then Continue;
        Case aKind Of
          ekUses: DrawEdge(aCanvas, Curve, ColorUses, 2, aZoom);
          ekUsedBy: DrawEdge(aCanvas, Curve, ColorUsedBy, 2, aZoom);
          ekCycle: DrawEdge(aCanvas, Curve, IfThen(HasSelection, BlendColors(ColorCycle, clWhite, 70), ColorCycle), 2, aZoom);
        Else Begin
            c := BlendColors(Nodes[i].Edges[j].EdgeColor, clWhite, IfThen(HasSelection, 85, 50));
            DrawEdge(aCanvas, Curve, c, 1, aZoom);
          End;
        End;
      End;
    End;
  End;

  // 2. Die Knoten, die Selektierten liegen oben
  aCanvas.Font.Assign(Font);
  fh := Font.Height;
  If fh = 0 Then fh := GetFontData(Font.Reference.Handle).Height;
  aCanvas.Font.Height := round(fh * aZoom);
  If aCanvas.Font.Height = 0 Then aCanvas.Font.Height := -1;
  For j := 0 To 1 Do Begin
    For i := 0 To high(Nodes) Do Begin
      If (Nodes[i].Selected <> (j = 1)) Or (Not NodeShown(i)) Then Continue;
      nr := fRects[i];
      bounds := rect(
        round(nr.Left * aZoom) - aOffset.x - 2, round(nr.Top * aZoom) - aOffset.y - 2,
        round(nr.Right * aZoom) - aOffset.x + 2, round(nr.Bottom * aZoom) - aOffset.y + 2);
      If Not IntersectRect(dummy, bounds, ClipRect) Then Continue;
      DrawNode(aCanvas, i, aZoom, aOffset, HasSelection And (Not Related[i]) And (Not Nodes[i].Selected));
    End;
  End;
  aCanvas.Pen.Width := 1;
  aCanvas.Pen.Style := psSolid;
End;

Function TGraphView.LegendHeight: Integer;
Begin
  result := 0;
  If length(fLegend) = 0 Then exit;
  result := (max(2, length(fLegend)) + ord(length(fStripeColors) > 0)) * (fNodeHeight - 2 * NodeBorderY + 2) + 6;
End;

Procedure TGraphView.DrawLegend;
Var
  x, y, h, w: Integer;

  Procedure Line(aColor: TColor; Const aText: String);
  Begin
    Canvas.Brush.Style := bsSolid;
    Canvas.Brush.Color := aColor;
    Canvas.FillRect(rect(x, y + h Div 2, x + 24, y + h Div 2 + 2));
    Canvas.Brush.Style := bsClear;
    Canvas.TextOut(x + 32, y, aText);
    y := y + h;
  End;

Var
  i, cnt: Integer;
  HasSelection: Boolean;
Begin
  If (Graph.NodeCount = 0) Or (length(fLegend) = 0) Then exit;
  Canvas.Font.Assign(Font);
  Canvas.Font.Color := clGray;
  h := Canvas.TextHeight('Ag') + 2;
  HasSelection := SelectedCount > 0;
  cnt := length(fLegend);
  If HasSelection Then cnt := 2;
  w := max(Canvas.TextWidth(LegendUses), Canvas.TextWidth(LegendUsedBy)) + 32;
  If length(fStripeColors) > 0 Then Begin
    inc(cnt);
    w := max(w, 32 + Canvas.TextWidth(LegendStripes));
  End;
  x := 8;
  y := Height - cnt * h - 6;
  // Der Graph darf die Legende nicht unlesbar machen
  Canvas.Brush.Style := bsSolid;
  Canvas.Brush.Color := clWhite;
  Canvas.FillRect(rect(0, y - 2, x + w + 4, Height));
  If HasSelection Then Begin
    Line(ColorUses, LegendUses);
    Line(ColorUsedBy, LegendUsedBy);
  End
  Else Begin
    For i := 0 To high(fLegend) Do Begin
      Line(BlendColors(fLegend[i].Color, clWhite, 50), fLegend[i].Text);
    End;
  End;
  If length(fStripeColors) > 0 Then Begin
    For i := 0 To high(fStripeColors) Do Begin
      Canvas.Brush.Style := bsSolid;
      Canvas.Brush.Color := fStripeColors[i];
      Canvas.FillRect(rect(x + i * 6, y + 3, x + i * 6 + StripeWidth, y + h - 4));
    End;
    Canvas.Brush.Style := bsClear;
    Canvas.TextOut(x + 32, y, LegendStripes);
  End;
End;

Procedure TGraphView.Paint;
Var
  Style: TTextStyle;
Begin
  If csDesigning In ComponentState Then Begin
    Inherited Paint;
    exit;
  End;
  DrawGraph(Canvas, fZoom, Offset, ClientRect);
  DrawLegend;
  If (Graph.NodeCount = 0) And (EmptyText <> '') Then Begin
    Style := Canvas.TextStyle;
    Style.Alignment := taCenter;
    Style.Layout := tlCenter;
    Style.SingleLine := false;
    Style.Wordbreak := true;
    Canvas.Font.Assign(Font);
    Canvas.Font.Color := clGray;
    Canvas.Brush.Style := bsClear;
    Canvas.TextRect(ClientRect, 0, 0, EmptyText, Style);
  End;
  If fMouseMode = mmRectangle Then Begin
    Canvas.Brush.Style := bsClear;
    Canvas.Pen.Color := ColorUses;
    Canvas.Pen.Style := psDash;
    Canvas.Rectangle(min(fDownPos.x, fMovePos.x), min(fDownPos.y, fMovePos.y), max(fDownPos.x, fMovePos.x), max(fDownPos.y, fMovePos.y));
    Canvas.Pen.Style := psSolid;
  End;
  If assigned(OnPaint) Then OnPaint(self);
End;

Procedure TGraphView.Resize;
Begin
  Inherited Resize;
  If Not assigned(fMeasure) Then exit; // Wird auch schon im Inherited Create aufgerufen
  If fAutoFit Then Begin
    FitToWindow(fAutoFitMinZoom);
  End
  Else Begin
    ViewChanged;
  End;
End;

Function TGraphView.GraphBounds(OnlyVisible: Boolean): TRect;
Var
  i: Integer;
  First: Boolean;
Begin
  result := rect(0, 0, 0, 0);
  First := true;
  For i := 0 To high(fRects) Do Begin
    If OnlyVisible And (Not NodeShown(i)) Then Continue;
    If First Then Begin
      result := fRects[i];
      First := false;
    End
    Else Begin
      result.Left := min(result.Left, fRects[i].Left);
      result.Top := min(result.Top, fRects[i].Top);
      result.Right := max(result.Right, fRects[i].Right);
      result.Bottom := max(result.Bottom, fRects[i].Bottom);
    End;
  End;
End;

Procedure TGraphView.ViewChanged;

  Procedure SetBar(Bar: TScrollBar; aMin, aMax, aPos, aPage: Integer);
  Begin
    If Not assigned(Bar) Then exit;
    // Der Bereich umfasst immer den Graphen und den aktuellen Ausschnitt
    // Kein max(aMax, aPos + aPage), das übersetzt FPC 3.2.2 unter Linux ab -O2 falsch -> "ScrollBar property out of range"
    If aPos < aMin Then aMin := aPos;
    If aPos + aPage > aMax Then aMax := aPos + aPage;
    Bar.Enabled := aMax - aMin > aPage;
    Bar.SetParams(aPos, aMin, aMax, aPage);
    Bar.SmallChange := 24;
    Bar.LargeChange := max(1, aPage - 24);
  End;

Var
  b: TRect;
Begin
  UpdateRects;
  b := GraphBounds(true);
  fUpdatingScrollBars := true;
  Try
    SetBar(fHorzScrollBar, round(b.Left * fZoom) - GraphBorder, round(b.Right * fZoom) + GraphBorder, Offset.x, max(1, Width));
    SetBar(fVertScrollBar, round(b.Top * fZoom) - GraphBorder, round(b.Bottom * fZoom) + GraphBorder, Offset.y, max(1, Height));
  Finally
    fUpdatingScrollBars := false;
  End;
  Invalidate;
  If assigned(OnViewChanged) Then OnViewChanged(self);
End;

Procedure TGraphView.ZoomAt(Factor: Double; X, Y: Integer);
Var
  wx, wy, z: Double;
Begin
  z := EnsureRange(fZoom * Factor, MinZoom, MaxZoom);
  If abs(z - 1) < 0.04 Then z := 1; // Damit man die 100% auch wieder trifft
  wx := (x + Offset.x) / fZoom;
  wy := (y + Offset.y) / fZoom;
  fZoom := z;
  fAutoFit := false;
  Offset := point(round(wx * fZoom) - x, round(wy * fZoom) - y);
  ViewChanged;
End;

Procedure TGraphView.ZoomBy(Factor: Double);
Begin
  ZoomAt(Factor, Width Div 2, Height Div 2);
End;

Procedure TGraphView.ZoomReset;
Begin
  ZoomAt(1 / fZoom, Width Div 2, Height Div 2);
End;

Procedure TGraphView.FitToWindow(aMinZoom: Double);
Var
  b: TRect;
  z: Double;
  p: TPoint;
  h: integer;
Begin
  UpdateRects;
  b := GraphBounds(true);
  fAutoFit := true;
  fAutoFitMinZoom := aMinZoom;
  z := 1;
  h := Height - LegendHeight;
  If (b.Right > b.Left) And (Width > 2 * GraphBorder) And (h > 2 * GraphBorder) Then Begin
    z := min(z, (Width - 2 * GraphBorder) / (b.Right - b.Left));
    z := min(z, (h - 2 * GraphBorder) / (b.Bottom - b.Top));
  End;
  fZoom := EnsureRange(z, aMinZoom, MaxZoom);
  // Mittig, oder wenn es nicht rein passt an der linken oberen Ecke
  p.x := round((b.Left + b.Right) / 2 * fZoom) - Width Div 2;
  p.y := round((b.Top + b.Bottom) / 2 * fZoom) - h Div 2;
  p.y := min(p.y, round(b.Top * fZoom) - GraphBorder);
  If (b.Right - b.Left) * fZoom < Width Then Begin
    p.x := min(p.x, round(b.Left * fZoom) - GraphBorder);
  End;
  Offset := p;
  ViewChanged;
End;

Procedure TGraphView.ScrollBy(DeltaX, DeltaY: Integer);
Begin
  fAutoFit := false;
  Offset := point(Offset.x + DeltaX, Offset.y + DeltaY);
  ViewChanged;
End;

Procedure TGraphView.CenterNode(Index: Integer);
Var
  p: TPoint;
  r: TRect;
Begin
  If (Index < 0) Or (Index >= Graph.NodeCount) Then exit;
  UpdateRects;
  r := fRects[Index];
  // Ist er schon ganz zu sehen, dann bleibt der Ausschnitt stehen
  If (r.Left * fZoom - Offset.x >= 0) And (r.Right * fZoom - Offset.x <= Width) And
    (r.Top * fZoom - Offset.y >= 0) And (r.Bottom * fZoom - Offset.y <= Height) Then exit;
  p := Graph.GetNodePosition(Index);
  fAutoFit := false;
  Offset := point(round(p.x * fZoom) - Width Div 2, round(p.y * fZoom) - Height Div 2);
  ViewChanged;
End;

Function TGraphView.HandleMouseWheel(Shift: TShiftState; WheelDelta: Integer;
  ScreenPos: TPoint): Boolean;
Var
  p: TPoint;
Begin
  p := ScreenToClient(ScreenPos);
  result := (p.x >= 0) And (p.y >= 0) And (p.x < Width) And (p.y < Height);
  If Not result Then exit;
  If ssCtrl In Shift Then Begin
    ZoomAt(IfThen(WheelDelta > 0, 1.15, 1 / 1.15), p.x, p.y);
  End
  Else If ssShift In Shift Then Begin
    ScrollBy(IfThen(WheelDelta > 0, -60, 60), 0);
  End
  Else Begin
    ScrollBy(0, IfThen(WheelDelta > 0, -60, 60));
  End;
End;

Function TGraphView.NodeAt(X, Y: Integer): Integer;
Var
  i, j: Integer;
  p: TPoint;
Begin
  result := -1;
  UpdateRects;
  p := point(round((x + Offset.x) / fZoom), round((y + Offset.y) / fZoom));
  // Genau anders herum wie beim Zeichnen, damit man den Knoten trifft den man sieht
  For j := 1 Downto 0 Do Begin
    For i := high(fRects) Downto 0 Do Begin
      If (Graph.GetSelected(i) = (j = 1)) And NodeShown(i) And PtInRect(fRects[i], p) Then Begin
        result := i;
        exit;
      End;
    End;
  End;
End;

Function TGraphView.MarkedCount: Integer;
Var
  i: Integer;
Begin
  result := 0;
  For i := 0 To Graph.NodeCount - 1 Do Begin
    If Graph.GetMarked(i) Then inc(result);
  End;
End;

Function TGraphView.SelectedCount: Integer;
Var
  i: Integer;
Begin
  result := 0;
  For i := 0 To Graph.NodeCount - 1 Do Begin
    If Graph.GetSelected(i) Then inc(result);
  End;
End;

Procedure TGraphView.SelectNode(Index: Integer; KeepSelection: Boolean);
Begin
  If Not KeepSelection Then Graph.DeSelectAll();
  Graph.Select(Index); // -1 wird ignoriert
  Invalidate;
  If assigned(OnSelectionChanged) Then OnSelectionChanged(self);
End;

Procedure TGraphView.HideUnrelated;
Var
  Related: Array Of Boolean;
  i, j: Integer;
  n: TNode;
Begin
  If SelectedCount = 0 Then exit;
  Related := Nil;
  setlength(Related, Graph.NodeCount);
  For i := 0 To high(Related) Do Related[i] := Graph.Node[i].Selected;
  For i := 0 To high(Related) Do Begin
    n := Graph.Node[i];
    For j := 0 To high(n.Edges) Do Begin
      If n.Selected Then Related[n.Edges[j].EndIndex] := true;
      If Graph.Node[n.Edges[j].EndIndex].Selected Then Related[i] := true;
    End;
  End;
  For i := 0 To high(Related) Do Begin
    If Not Related[i] Then Graph.HideNode(i);
  End;
  FitToWindow;
End;

Procedure TGraphView.SelectAll;
Var
  i: Integer;
Begin
  For i := 0 To Graph.NodeCount - 1 Do Begin
    If Graph.IsNodeVisible(i) Then Graph.Select(i);
  End;
  Invalidate;
  If assigned(OnSelectionChanged) Then OnSelectionChanged(self);
End;

Procedure TGraphView.MouseDown(Button: TMouseButton; Shift: TShiftState; X,
  Y: Integer);
Begin
  // Ein Suchfeld muss den Fokus abgeben, sonst landen dort die Leertaste und STRG + A
  If Parent.CanFocus Then Parent.SetFocus;
  Inherited MouseDown(Button, Shift, X, Y);
  fDownPos := point(x, y);
  fMovePos := fDownPos;
  fDownOffset := Offset;
  fDragRest := point(0, 0);
  fClickedNode := NodeAt(x, y);
  If (Button = mbMiddle) Or ((Button = mbLeft) And (GetKeyState(VK_SPACE) < 0)) Then Begin
    fMouseMode := mmPan;
    Cursor := crSizeAll;
    exit;
  End;
  fMouseMode := mmNone;
  If Button = mbLeft Then fMouseMode := mmClick;
  (*
   * Anwahl: - Click auf nicht selectierte Node (dadurch abwahl aller anderen)
   *         - STRG oder Shift + Click auf Node (alle anderen bleiben angewählt)
   *
   * Abwahl: - Click ins Freie --> Alle Abwählen
   *         - STRG + Click auf Selected --> nur eine abwählen
   *)
  If (ssCtrl In Shift) And (Button = mbLeft) And Graph.GetSelected(fClickedNode) Then Begin
    Graph.DeSelect(fClickedNode);
    fClickedNode := -1;
    fMouseMode := mmNone;
    Invalidate;
    If assigned(OnSelectionChanged) Then OnSelectionChanged(self);
  End
  Else If Not Graph.GetSelected(fClickedNode) Then Begin
    SelectNode(fClickedNode, (ssCtrl In Shift) Or (ssShift In Shift));
  End;
End;

Procedure TGraphView.MouseMove(Shift: TShiftState; X, Y: Integer);
Var
  i, dx, dy: Integer;
  p: TPoint;
  s: String;
Begin
  Inherited MouseMove(Shift, X, Y);
  // Das Menü nach einem Doppelklick bekommt das MouseUp, ohne gedrückte Taste gibt es aber nichts zu verschieben
  If (fMouseMode <> mmNone) And (Not (ssLeft In Shift)) And (Not (ssMiddle In Shift)) Then Begin
    If fMouseMode = mmPan Then Cursor := crDefault;
    fMouseMode := mmNone;
    Invalidate;
  End;
  // Erst ab ein paar Pixeln verschieben, sonst verrutschen die Knoten beim anklicken
  If (fMouseMode = mmClick) And ((abs(x - fDownPos.x) > 3) Or (abs(y - fDownPos.y) > 3)) Then Begin
    If fClickedNode <> -1 Then Begin
      fMouseMode := mmDragNodes;
    End
    Else Begin
      fMouseMode := mmRectangle;
    End;
  End;
  Case fMouseMode Of
    mmPan: Begin
        fAutoFit := false;
        Offset := point(fDownOffset.x + fDownPos.x - x, fDownOffset.y + fDownPos.y - y);
        ViewChanged;
      End;
    mmDragNodes: Begin
        dx := round((x - fDownPos.x) / fZoom) - fDragRest.x;
        dy := round((y - fDownPos.y) / fZoom) - fDragRest.y;
        If Grid Then Begin
          dx := (dx Div Grid_step) * Grid_step;
          dy := (dy Div Grid_step) * Grid_step;
        End;
        If (dx <> 0) Or (dy <> 0) Then Begin
          fDragRest := point(fDragRest.x + dx, fDragRest.y + dy);
          For i := 0 To Graph.NodeCount - 1 Do Begin
            If Graph.GetSelected(i) And NodeShown(i) Then Begin
              p := Graph.GetNodePosition(i);
              Graph.SetNodePosition(i, point(p.x + dx, p.y + dy));
            End;
          End;
          fAutoFit := false;
          Invalidate;
          If assigned(OnNodesMoved) Then OnNodesMoved(self);
        End;
      End;
    mmRectangle: Invalidate;
    mmNone: Begin
        // Kurzinfo zum Knoten unter der Maus
        s := '';
        i := NodeAt(x, y);
        If (i <> -1) And assigned(OnGetNodeHint) Then s := OnGetNodeHint(self, i);
        If s <> Hint Then Begin
          Hint := s;
          Application.CancelHint;
          If s <> '' Then Application.ActivateHint(ClientToScreen(point(x, y)));
        End;
      End;
  End;
  fMovePos := point(x, y);
End;

Procedure TGraphView.MouseUp(Button: TMouseButton; Shift: TShiftState; X,
  Y: Integer);
Var
  i: Integer;
  r, dummy: TRect;
  mode: TMouseMode;
Begin
  mode := fMouseMode;
  fMouseMode := mmNone;
  Case mode Of
    mmPan: Cursor := crDefault;
    mmDragNodes: ViewChanged; // Ggf. ist der Graph nun größer
    mmClick: Begin
        // Waren mehrere Angewählt, dann bleibt nach dem Click nur noch der eine übrig
        If (fClickedNode <> -1) And (SelectedCount > 1) And (Not (ssShift In Shift)) And (Not (ssCtrl In Shift)) Then Begin
          SelectNode(fClickedNode);
        End;
      End;
    mmRectangle: Begin
        dummy := rect(0, 0, 0, 0);
        r := rect(
          round((min(fDownPos.x, x) + Offset.x) / fZoom), round((min(fDownPos.y, y) + Offset.y) / fZoom),
          round((max(fDownPos.x, x) + Offset.x) / fZoom) + 1, round((max(fDownPos.y, y) + Offset.y) / fZoom) + 1);
        UpdateRects;
        For i := 0 To high(fRects) Do Begin
          If NodeShown(i) And IntersectRect(dummy, r, fRects[i]) Then Graph.Select(i);
        End;
        If assigned(OnSelectionChanged) Then OnSelectionChanged(self);
      End;
  End;
  Invalidate;
  Inherited MouseUp(Button, Shift, X, Y);
End;

Procedure TGraphView.SetNodeCenter(Index, X, Y: Integer);
Begin
  If Grid Then Begin
    x := x - x Mod Grid_step;
    y := y - y Mod Grid_step;
  End;
  Graph.SetNodePosition(Index, point(x, y));
End;

Function TGraphView.PlaceInRows(Const Nodes: TIntegerDynArray; aLeft, aTop,
  aWidth: Integer): Integer;
Var
  i, x, w, h: Integer;
Begin
  h := fNodeHeight + 12;
  x := aLeft;
  result := aTop;
  For i := 0 To high(Nodes) Do Begin
    w := fRects[Nodes[i]].Right - fRects[Nodes[i]].Left;
    If (x > aLeft) And (x + w > aLeft + aWidth) Then Begin
      x := aLeft;
      result := result + h;
    End;
    SetNodeCenter(Nodes[i], x + w Div 2, result + fNodeHeight Div 2);
    x := x + w + GapX;
  End;
  If length(Nodes) <> 0 Then result := result + h;
  UpdateRects;
End;

Procedure TGraphView.ArrangeComponent(Const Nodes: TIntegerDynArray);
Const
  HugeGraph = 1000; // Ab so vielen Knoten würden die optischen Feinheiten viele Sekunden dauern
Var
  LvlGraph: TLvlGraph;
  LvlNodes: Array Of TLvlGraphNode;
  i, j, e, w, dist: Integer;
  n: TNode;
Begin
  LvlGraph := TLvlGraph.create;
  LvlNodes := Nil;
  setlength(LvlNodes, Graph.NodeCount);
  For i := 0 To high(LvlNodes) Do Begin
    LvlNodes[i] := Nil;
  End;
  For i := 0 To high(Nodes) Do Begin
    LvlNodes[Nodes[i]] := LvlGraph.GetNode(inttostr(Nodes[i]), True); // Der Index ist im Gegensatz zur Caption immer eindeutig
  End;
  For i := 0 To high(Nodes) Do Begin
    n := Graph.Node[Nodes[i]];
    For j := 0 To high(n.Edges) Do Begin
      e := n.Edges[j].EndIndex;
      If (e <> Nodes[i]) And assigned(LvlNodes[e]) Then Begin
        LvlGraph.GetEdge(LvlNodes[Nodes[i]], LvlNodes[e], True);
      End;
    End;
  End;
  LvlGraph.CreateTopologicalLevels(False, True);
  LvlGraph.MarkBackEdges;
  If length(Nodes) < HugeGraph Then LvlGraph.MinimizeEdgeLens(False);
  LvlGraph.LimitLevelHeights(max(6, ceil(sqrt(length(Nodes)) * 1.2)), 0);
  If length(Nodes) < 250 Then Begin
    LvlGraph.SplitLongEdges(lgesSeparate);
  End
  Else If length(Nodes) < HugeGraph Then Begin
    LvlGraph.SplitLongEdges(lgesMergeHighest); // Viel weniger Hilfsknoten, sonst rechnet MinimizeCrossings zu lange
  End;
  LvlGraph.MinimizeCrossings;
  // Ab hier mit den echten Breiten, die "Hilfsknoten" der langen Kanten halten dabei eine Gasse frei
  For i := 0 To LvlGraph.NodeCount - 1 Do Begin
    LvlGraph.Nodes[i].DrawSize := 8;
  End;
  For i := 0 To high(Nodes) Do Begin
    LvlNodes[Nodes[i]].DrawSize := fRects[Nodes[i]].Right - fRects[Nodes[i]].Left;
  End;
  LvlGraph.MinimizeOverlappings(0, GapX Div 2, GapX Div 2);
  LvlGraph.StraightenGraph;
  w := 0;
  For i := 0 To high(Nodes) Do Begin
    w := max(w, LvlNodes[Nodes[i]].DrawPositionEnd);
  End;
  dist := fNodeHeight + EnsureRange(w Div 20, GapY, 3 * GapY); // Breite Graphen brauchen mehr Abstand, sonst liegen die Kanten zu flach
  For i := 0 To high(Nodes) Do Begin
    SetNodeCenter(Nodes[i], LvlNodes[Nodes[i]].DrawCenter, LvlNodes[Nodes[i]].Level.Index * dist + fNodeHeight);
  End;
  LvlGraph.Free;
End;

Procedure TGraphView.ArrangeByDependency;
Var
  PartOf: Array Of Integer; // Knoten -> Nummer des zusammenhängenden Teilgraphen
  Parts: Array Of TIntegerDynArray;
  Singles: TIntegerDynArray;
  Neighbours: Array Of TIntegerDynArray;

  Procedure Connect(a, b: Integer);
  Begin
    setlength(Neighbours[a], length(Neighbours[a]) + 1);
    Neighbours[a][high(Neighbours[a])] := b;
  End;

  Procedure Collect(Node, Nr: Integer);
  Var
    k: Integer;
  Begin
    PartOf[Node] := Nr;
    setlength(Parts[Nr], length(Parts[Nr]) + 1);
    Parts[Nr][high(Parts[Nr])] := Node;
    For k := 0 To high(Neighbours[Node]) Do Begin
      If PartOf[Neighbours[Node][k]] = -1 Then Collect(Neighbours[Node][k], Nr);
    End;
  End;

  Function BoundsOf(Const Nodes: TIntegerDynArray): TRect;
  Var
    k: Integer;
  Begin
    result := fRects[Nodes[0]];
    For k := 1 To high(Nodes) Do Begin
      result.Left := min(result.Left, fRects[Nodes[k]].Left);
      result.Top := min(result.Top, fRects[Nodes[k]].Top);
      result.Right := max(result.Right, fRects[Nodes[k]].Right);
      result.Bottom := max(result.Bottom, fRects[Nodes[k]].Bottom);
    End;
  End;

Var
  i, j, x, y, RowHeight, MaxWidth: Integer;
  n: TNode;
  tmp: TIntegerDynArray;
  r: TRect;
  p: TPoint;
  Area: Double;
Begin
  If Graph.NodeCount = 0 Then exit;
  UpdateRects;
  // 1. Aufteilen in zusammenhängende Teile, die können dann neben einander platziert werden
  PartOf := Nil;
  Parts := Nil;
  Neighbours := Nil;
  Singles := Nil;
  setlength(PartOf, Graph.NodeCount);
  setlength(Neighbours, Graph.NodeCount);
  For i := 0 To high(PartOf) Do Begin
    PartOf[i] := -1;
  End;
  For i := 0 To high(PartOf) Do Begin
    n := Graph.Node[i];
    If Not n.Visible Then Continue;
    For j := 0 To high(n.Edges) Do Begin
      If (n.Edges[j].EndIndex <> i) And Graph.IsNodeVisible(n.Edges[j].EndIndex) Then Begin
        Connect(i, n.Edges[j].EndIndex);
        Connect(n.Edges[j].EndIndex, i);
      End;
    End;
  End;
  For i := 0 To high(PartOf) Do Begin
    If (PartOf[i] <> -1) Or (Not Graph.IsNodeVisible(i)) Then Continue;
    If length(Neighbours[i]) = 0 Then Begin
      setlength(Singles, length(Singles) + 1);
      Singles[high(Singles)] := i;
    End
    Else Begin
      setlength(Parts, length(Parts) + 1);
      Parts[high(Parts)] := Nil;
      Collect(i, high(Parts));
    End;
  End;
  // Der größte Teil kommt zu erst
  For i := 1 To high(Parts) Do Begin
    For j := i Downto 1 Do Begin
      If length(Parts[j]) <= length(Parts[j - 1]) Then break;
      tmp := Parts[j];
      Parts[j] := Parts[j - 1];
      Parts[j - 1] := tmp;
    End;
  End;
  // 2. Jeden Teil für sich Anordnen
  Area := 0;
  MaxWidth := 0;
  For i := 0 To high(Parts) Do Begin
    ArrangeComponent(Parts[i]);
    UpdateRects;
    r := BoundsOf(Parts[i]);
    MaxWidth := max(MaxWidth, r.Right - r.Left);
    Area := Area + 1.0 * (r.Right - r.Left + 2 * GapX) * (r.Bottom - r.Top + GapY);
  End;
  MaxWidth := max(max(MaxWidth, 600), round(sqrt(Area * 1.6)));
  // 3. Die Teile zeilenweise Platzieren
  x := GraphBorder;
  y := GraphBorder;
  RowHeight := 0;
  For i := 0 To high(Parts) Do Begin
    r := BoundsOf(Parts[i]);
    If (x > GraphBorder) And (x + r.Right - r.Left > GraphBorder + MaxWidth) Then Begin
      x := GraphBorder;
      y := y + RowHeight + GapY;
      RowHeight := 0;
    End;
    For j := 0 To high(Parts[i]) Do Begin
      p := Graph.GetNodePosition(Parts[i][j]);
      SetNodeCenter(Parts[i][j], p.x - r.Left + x, p.y - r.Top + y);
    End;
    x := x + r.Right - r.Left + 2 * GapX;
    RowHeight := max(RowHeight, r.Bottom - r.Top);
  End;
  UpdateRects;
  // 4. Alles was keine Verbindung hat kommt unten hin
  If length(Parts) <> 0 Then y := y + RowHeight + GapY;
  PlaceInRows(Singles, GraphBorder, y, MaxWidth);
End;

Procedure TGraphView.ArrangeAsCircle;
Var
  List: TIntegerDynArray;
  i: Integer;
  r, s, c, l, pos: Double;
Begin
  UpdateRects;
  List := Nil;
  l := 0;
  For i := 0 To Graph.NodeCount - 1 Do Begin
    If Graph.IsNodeVisible(i) Then Begin
      setlength(List, length(List) + 1);
      List[high(List)] := i;
      l := l + fRects[i].Right - fRects[i].Left + GapX;
    End;
  End;
  If length(List) = 0 Then exit;
  r := max(100, l / (2 * pi)); // Alle Knoten müssen auf dem Umfang Platz haben
  pos := 0;
  For i := 0 To high(List) Do Begin
    SinCos(2 * pi * pos / l, s, c);
    pos := pos + fRects[List[i]].Right - fRects[List[i]].Left + GapX;
    SetNodeCenter(List[i], round(r * 1.4 + 60 + r * 1.3 * s), round(r + 40 - r * c));
  End;
  FitToWindow;
End;

Procedure TGraphView.ArrangeBelow(Const Nodes: TIntegerDynArray);
Var
  i: Integer;
  r: TRect;
  Skip: Array Of Boolean;
  First: Boolean;
Begin
  If length(Nodes) = 0 Then exit;
  UpdateRects;
  Skip := Nil;
  setlength(Skip, Graph.NodeCount);
  For i := 0 To high(Skip) Do Skip[i] := false;
  For i := 0 To high(Nodes) Do Skip[Nodes[i]] := true;
  First := true;
  r := rect(GraphBorder, GraphBorder, GraphBorder, GraphBorder - GapY);
  For i := 0 To high(fRects) Do Begin
    If Skip[i] Or (Not Graph.IsNodeVisible(i)) Then Continue;
    If First Then Begin
      r := fRects[i];
      First := false;
    End;
    r.Left := min(r.Left, fRects[i].Left);
    r.Right := max(r.Right, fRects[i].Right);
    r.Bottom := max(r.Bottom, fRects[i].Bottom);
  End;
  PlaceInRows(Nodes, r.Left, r.Bottom + GapY, max(600, r.Right - r.Left));
End;

Procedure TGraphView.SeparateNodes(Const Nodes: TIntegerDynArray);
Var
  i, j: Integer;
  List: TIntegerDynArray;
  dummy: TRect;
Begin
  UpdateRects;
  List := Nil;
  dummy := rect(0, 0, 0, 0);
  For i := 0 To high(Nodes) Do Begin
    For j := 0 To high(fRects) Do Begin
      If (j <> Nodes[i]) And Graph.IsNodeVisible(j) And IntersectRect(dummy, fRects[j], fRects[Nodes[i]]) Then Begin
        setlength(List, length(List) + 1);
        List[high(List)] := Nodes[i];
        break;
      End;
    End;
  End;
  ArrangeBelow(List);
End;

Procedure TGraphView.ArrangeOutOfRange;
Var
  i: Integer;
  List: TIntegerDynArray;
  view, dummy: TRect;
Begin
  UpdateRects;
  view := rect(round(Offset.x / fZoom), round(Offset.y / fZoom), round((Offset.x + Width) / fZoom), round((Offset.y + Height) / fZoom));
  dummy := rect(0, 0, 0, 0);
  List := Nil;
  For i := 0 To high(fRects) Do Begin
    If Graph.IsNodeVisible(i) And (Not IntersectRect(dummy, view, fRects[i])) Then Begin
      setlength(List, length(List) + 1);
      List[high(List)] := i;
    End;
  End;
  ArrangeBelow(List);
  FitToWindow;
End;

Procedure TGraphView.AlignToGrid;
Var
  i: Integer;
  p: TPoint;
Begin
  For i := 0 To Graph.NodeCount - 1 Do Begin
    p := Graph.GetNodePosition(i);
    Graph.SetNodePosition(i, point(p.x - p.x Mod Grid_step, p.y - p.y Mod Grid_step));
  End;
  Invalidate;
End;

Function TGraphView.RenderToPNG: TPortableNetworkGraphic;
Var
  b: TBitmap;
  r: TRect;
Begin
  UpdateRects;
  r := GraphBounds(true);
  b := TBitmap.Create;
  Try
    b.SetSize(r.Right - r.Left + 2 * GraphBorder, r.Bottom - r.Top + 2 * GraphBorder);
    DrawGraph(b.Canvas, 1, point(r.Left - GraphBorder, r.Top - GraphBorder), rect(0, 0, b.Width, b.Height));
    result := TPortableNetworkGraphic.Create;
    result.Assign(b);
  Finally
    b.Free;
  End;
End;

End.

