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
Unit udrawing;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Graphics, Types;

Const
  ColorText = TColor($00333333);
  ColorTextLight = TColor($00777777);
  ColorGridLine = TColor($00E4E4E4);

Type

  TDrawPoint = Record
    x, y: Single;
  End;

  TDrawPoints = Array Of TDrawPoint;

  TDrawRect = Record
    Left, Top, Right, Bottom: Single;
  End;

  TDrawAlign = (daLeft, daCenter, daRight);

  TDrawKind = (dkRect, dkEllipse, dkPolygon, dkPolyline, dkCurve, dkText);

  TDrawItem = Record
    Kind: TDrawKind;
    Points: TDrawPoints; // dkRect, dkEllipse: 2 Ecken, dkCurve: 4 Punkte einer Bezierkurve, dkText: Position
    Bounds: TDrawRect; // Was das Element überdeckt
    Fill, Stroke: TColor; // clNone = nicht
    Width: Single; // Breite der Linie
    Dashed: Boolean;
    Radius: Single; // dkRect: Abgerundete Ecken
    Text: String;
    Size: Single; // Höhe der Schrift in Pixeln
    Bold: Boolean;
    Align: TDrawAlign;
    Vertical: Boolean; // Der Text läuft von unten nach oben
    TextWidth: Single; // Platz den der Text braucht
  End;

  PDrawItem = ^TDrawItem;

  THotSpot = Record // Ein Bereich zu dem es weitere Infos gibt
    Area: TDrawRect;
    Hint: String;
    Filename: String; // Was beim Doppelklick geöffnet wird, '' = nichts
    Line: Integer;
  End;

  { TDrawing }

  (*
   * Eine Zeichnung die sich in jeder Größe geglättet anzeigen und als Vektorgrafik speichern läßt.
   *
   * Alle Koordinaten sind in Pixeln bei 100%, (0, 0) ist Links Oben.
   * Was zuletzt gezeichnet wurde liegt oben.
   *)
  TDrawing = Class
  private
    fItems: Array Of TDrawItem;
    fCount: Integer;
    fHotSpots: Array Of THotSpot;
    fHotSpotCount: Integer;
    fMeasure: TBitmap;
    fMeasureSize: Single;
    fMeasureBold: Boolean;
    Function NewItem(aKind: TDrawKind; aPointCount: Integer): PDrawItem;
    Function GetItem(Index: Integer): PDrawItem;
  public
    Width, Height: Single;

    Property Count: Integer read fCount;
    Property Items[Index: Integer]: PDrawItem read GetItem;

    Constructor Create(aWidth, aHeight: Single);
    Destructor Destroy; override;

    // Zeichnen
    Procedure Rect(aLeft, aTop, aRight, aBottom: Single; aFill: TColor; aStroke: TColor = clNone; aWidth: Single = 1; aRadius: Single = 0);
    Procedure Ellipse(aCenterX, aCenterY, aRadius: Single; aFill: TColor; aStroke: TColor = clNone; aWidth: Single = 1);
    Procedure Line(x1, y1, x2, y2: Single; aStroke: TColor; aWidth: Single = 1; aDashed: Boolean = false);
    Procedure Polygon(Const aPoints: Array Of TDrawPoint; aFill: TColor);
    Procedure Curve(Const p0, p1, p2, p3: TDrawPoint; aStroke: TColor; aWidth: Single = 1; aDashed: Boolean = false);
    Procedure Text(x, y: Single; aText: String; aSize: Single; aColor: TColor = ColorText; aAlign: TDrawAlign = daLeft; aBold: Boolean = false; aVertical: Boolean = false); // y ist die Mitte der Zeile (vertikal: x)

    // Ausmessen
    Function TextWidth(Const aText: String; aSize: Single; aBold: Boolean = false): Single;
    Function FitText(Const aText: String; aMaxWidth, aSize: Single; aBold: Boolean = false): String; // Kürzt den Text mit "..", '' wenn gar nichts sinnvolles mehr passt

    // Infos
    Procedure AddHotSpot(aLeft, aTop, aRight, aBottom: Single; Const aHint: String; Const aFilename: String = ''; aLine: Integer = -1);
    Function HotSpotAt(x, y: Single; Out aHotSpot: THotSpot): Boolean;

    // Ausgeben
    (*
     * Zeichnet den Ausschnitt aDest der um aZoom vergrößerten Zeichnung, Smooth = false ist schneller aber nicht geglättet
     *)
    Procedure PaintTo(Const aCanvas: TCanvas; Const aDest: TRect; aZoom: Double; Const aOffset: TPoint; aSmooth: Boolean = true);
    Function ToBitmap(aZoom: Double = 1): TBitmap;
    Procedure SaveToPNG(Const aFilename: String; aZoom: Double = 1);
    Procedure SaveToSVG(Const aFilename: String);
  End;

Function DrawPoint(x, y: Single): TDrawPoint;
Function DrawRect(aLeft, aTop, aRight, aBottom: Single): TDrawRect;

(*
 * Zerlegt eine Bezierkurve in Linien, aZoom = Vergrößerung mit der sie gezeichnet wird
 *)
Function CurveToPoints(Const aPoints: TDrawPoints; aZoom: Single): TDrawPoints;

(*
 * Die Dateien können in jeder Codierung vorliegen, für XML und PDF muss der Text aber gültiges UTF-8 ohne Steuerzeichen sein
 *)
Function CleanText(Const aText: String): String;

Implementation

Uses Math, GraphType, LCLIntf, LCLType, LazUTF8;

Const
  DashLength = 6;
  GapLength = 4;

Type

  TCoverage = Array Of Single;

  { TRaster }

  (*
   * Zeichnet geglättete Flächen: Für jeden Pixel wird exakt berechnet, wie viel davon überdeckt ist.
   * Dazu trägt jede Kante einer Fläche ein, um wie viel sich die Überdeckung an dieser Stelle ändert,
   * das Aufsummieren einer Zeile ergibt dann die Überdeckung.
   *)
  TRaster = Class
  private
    fWidth, fHeight, fStride: Integer;
    fPixels: PCardinal;
    fCover: TCoverage;
    fRowMin, fRowMax: Array Of Integer;
    fTop, fBottom: Integer; // Der benutzte Bereich von fCover
  public
    Constructor Create(aWidth, aHeight: Integer; aPixels: PCardinal);
    Procedure Clear(aColor: TColor);
    Procedure Edge(x0, y0, x1, y1: Single);
    Procedure Fill(aColor: TColor);
    Procedure AddPolygon(Const p: TDrawPoints);
    Procedure AddStroke(Const p: TDrawPoints; aWidth: Single; aClosed, aDashed: Boolean; aZoom: Single);
  End;

Function DrawPoint(x, y: Single): TDrawPoint;
Begin
  result.x := x;
  result.y := y;
End;

Function DrawRect(aLeft, aTop, aRight, aBottom: Single): TDrawRect;
Begin
  result.Left := aLeft;
  result.Top := aTop;
  result.Right := aRight;
  result.Bottom := aBottom;
End;

Function CleanText(Const aText: String): String;
Var
  i: Integer;
Begin
  result := aText;
  For i := 1 To length(result) Do Begin
    If result[i] < ' ' Then result[i] := ' ';
  End;
  UTF8FixBroken(result); // Hört bei #0 auf, also erst danach
  // Halbe UTF-16 Zeichen, U+FFFE und U+FFFF sind in XML verboten
  For i := 1 To length(result) - 2 Do Begin
    If ((result[i] = #$ED) And (result[i + 1] >= #$A0)) Or ((result[i] = #$EF) And (result[i + 1] = #$BF) And (result[i + 2] >= #$BE)) Then Begin
      result[i] := '?';
      result[i + 1] := '?';
      result[i + 2] := '?';
    End;
  End;
End;

Function CurveToPoints(Const aPoints: TDrawPoints; aZoom: Single): TDrawPoints;
Var
  i, n: Integer;
  t, u, l: Single;
Begin
  l := 0;
  For i := 1 To 3 Do l := l + hypot(aPoints[i].x - aPoints[i - 1].x, aPoints[i].y - aPoints[i - 1].y);
  n := EnsureRange(round(sqrt(l * aZoom) * 1.2), 6, 80);
  result := Nil;
  setlength(result, n + 1);
  For i := 0 To n Do Begin
    t := i / n;
    u := 1 - t;
    result[i].x := u * u * u * aPoints[0].x + 3 * u * u * t * aPoints[1].x + 3 * u * t * t * aPoints[2].x + t * t * t * aPoints[3].x;
    result[i].y := u * u * u * aPoints[0].y + 3 * u * u * t * aPoints[1].y + 3 * u * t * t * aPoints[2].y + t * t * t * aPoints[3].y;
  End;
End;

Function EllipsePoints(Const aItem: TDrawItem; aZoom: Single): TDrawPoints;
Var
  cx, cy, rx, ry: Single;
  i, n: Integer;
Begin
  cx := (aItem.Points[0].x + aItem.Points[1].x) / 2;
  cy := (aItem.Points[0].y + aItem.Points[1].y) / 2;
  rx := (aItem.Points[1].x - aItem.Points[0].x) / 2;
  ry := (aItem.Points[1].y - aItem.Points[0].y) / 2;
  n := EnsureRange(round(4 * sqrt(max(rx, ry) * aZoom)) + 8, 12, 200);
  result := Nil;
  setlength(result, n);
  For i := 0 To n - 1 Do Begin
    result[i] := DrawPoint(cx + rx * cos(2 * pi * i / n), cy + ry * sin(2 * pi * i / n));
  End;
End;

Function RoundRectPoints(Const aItem: TDrawItem; aZoom: Single): TDrawPoints;
Var
  r: Single;
  i, c, n: Integer;
  x, y, a: Single;
Begin
  result := Nil;
  r := min(aItem.Radius, min(aItem.Points[1].x - aItem.Points[0].x, aItem.Points[1].y - aItem.Points[0].y) / 2);
  If r * aZoom < 0.5 Then Begin
    setlength(result, 4);
    result[0] := aItem.Points[0];
    result[1] := DrawPoint(aItem.Points[1].x, aItem.Points[0].y);
    result[2] := aItem.Points[1];
    result[3] := DrawPoint(aItem.Points[0].x, aItem.Points[1].y);
    exit;
  End;
  n := EnsureRange(round(2 * sqrt(r * aZoom)), 2, 16);
  setlength(result, 4 * (n + 1));
  For c := 0 To 3 Do Begin // Links Oben, Rechts Oben, Rechts Unten, Links Unten
    x := aItem.Points[0].x + r;
    If c In [1, 2] Then x := aItem.Points[1].x - r;
    y := aItem.Points[0].y + r;
    If c In [2, 3] Then y := aItem.Points[1].y - r;
    For i := 0 To n Do Begin
      a := pi + (c + i / n) * pi / 2;
      result[c * (n + 1) + i] := DrawPoint(x + r * cos(a), y + r * sin(a));
    End;
  End;
End;

{ TRaster }

Constructor TRaster.Create(aWidth, aHeight: Integer; aPixels: PCardinal);
Var
  i: Integer;
Begin
  Inherited Create;
  fWidth := aWidth;
  fHeight := aHeight;
  fStride := aWidth + 3;
  fPixels := aPixels;
  setlength(fCover, fStride * fHeight);
  setlength(fRowMin, fHeight);
  setlength(fRowMax, fHeight);
  For i := 0 To fHeight - 1 Do Begin
    fRowMin[i] := fStride;
    fRowMax[i] := -1;
  End;
  fTop := fHeight;
  fBottom := -1;
End;

Procedure TRaster.Clear(aColor: TColor);
Begin
  aColor := ColorToRGB(aColor);
  FillDWord(fPixels^, fWidth * fHeight, $FF000000 Or (Red(aColor) Shl 16) Or (Green(aColor) Shl 8) Or Blue(aColor));
End;

Procedure TRaster.Edge(x0, y0, x1, y1: Single);
Var
  Dir, dxdy, x, xNext, dy, d, xa, xb, s, xf, a0, am, a1, xmf: Single;
  y, i, i0, i1, o, yEnd: Integer;
Begin
  If y0 = y1 Then exit;
  Dir := 1;
  If y0 > y1 Then Begin
    Dir := -1;
    s := x0;
    x0 := x1;
    x1 := s;
    s := y0;
    y0 := y1;
    y1 := s;
  End;
  If (y1 <= 0) Or (y0 >= fHeight) Then exit;
  dxdy := (x1 - x0) / (y1 - y0);
  If y0 < 0 Then Begin
    x0 := x0 - y0 * dxdy;
    y0 := 0;
  End;
  If y1 > fHeight Then y1 := fHeight;
  yEnd := min(fHeight, ceil(y1)) - 1;
  x := x0;
  fTop := min(fTop, trunc(y0));
  fBottom := max(fBottom, yEnd);
  For y := trunc(y0) To yEnd Do Begin
    dy := min(y + 1, y1) - max(y, y0);
    xNext := x + dxdy * dy;
    d := dy * Dir;
    xa := EnsureRange(min(x, xNext), 0, fWidth); // Was links daneben liegt wirkt ab der 1. Spalte, rechts daneben gar nicht
    xb := EnsureRange(max(x, xNext), 0, fWidth);
    i0 := trunc(xa);
    i1 := ceil(xb);
    o := y * fStride;
    If i1 <= i0 + 1 Then Begin
      xmf := (xa + xb) / 2 - i0;
      fCover[o + i0] := fCover[o + i0] + d - d * xmf;
      fCover[o + i0 + 1] := fCover[o + i0 + 1] + d * xmf;
      i1 := i0 + 1;
    End
    Else Begin
      s := 1 / (xb - xa);
      xf := xa - i0;
      a0 := 0.5 * s * (1 - xf) * (1 - xf);
      am := 0.5 * s * sqr(xb - i1 + 1);
      fCover[o + i0] := fCover[o + i0] + d * a0;
      If i1 = i0 + 2 Then Begin
        fCover[o + i0 + 1] := fCover[o + i0 + 1] + d * (1 - a0 - am);
      End
      Else Begin
        a1 := s * (1.5 - xf);
        fCover[o + i0 + 1] := fCover[o + i0 + 1] + d * (a1 - a0);
        For i := i0 + 2 To i1 - 2 Do fCover[o + i] := fCover[o + i] + d * s;
        fCover[o + i1 - 1] := fCover[o + i1 - 1] + d * (1 - (a1 + (i1 - i0 - 3) * s) - am);
      End;
      fCover[o + i1] := fCover[o + i1] + d * am;
    End;
    If i0 < fRowMin[y] Then fRowMin[y] := i0;
    If i1 > fRowMax[y] Then fRowMax[y] := i1;
    x := xNext;
  End;
End;

Procedure TRaster.Fill(aColor: TColor);
Var
  y, x, a: Integer;
  r, g, b, Full, c: Cardinal;
  Sum: Single;
  p: PCardinal;
  q: PSingle;
Begin
  aColor := ColorToRGB(aColor);
  r := Red(aColor);
  g := Green(aColor);
  b := Blue(aColor);
  Full := $FF000000 Or (r Shl 16) Or (g Shl 8) Or b;
  For y := fTop To fBottom Do Begin
    If fRowMax[y] < 0 Then Continue;
    Sum := 0;
    p := fPixels + y * fWidth + fRowMin[y];
    q := @fCover[y * fStride + fRowMin[y]];
    For x := fRowMin[y] To fRowMax[y] Do Begin
      Sum := Sum + q^;
      q^ := 0;
      inc(q);
      If x < fWidth Then Begin
        a := round(min(1, abs(Sum)) * 255);
        If a = 255 Then Begin
          p^ := Full;
        End
        Else If a > 0 Then Begin
          c := p^;
          p^ := $FF000000 Or
            (((((c Shr 16) And $FF) * Cardinal(255 - a) + r * Cardinal(a) + 127) Div 255) Shl 16) Or
            (((((c Shr 8) And $FF) * Cardinal(255 - a) + g * Cardinal(a) + 127) Div 255) Shl 8) Or
            (((c And $FF) * Cardinal(255 - a) + b * Cardinal(a) + 127) Div 255);
        End;
        inc(p);
      End;
    End;
    fRowMin[y] := fStride;
    fRowMax[y] := -1;
  End;
  fTop := fHeight;
  fBottom := -1;
End;

Procedure TRaster.AddPolygon(Const p: TDrawPoints);
Var
  i: Integer;
Begin
  If length(p) < 3 Then exit;
  For i := 0 To high(p) - 1 Do Edge(p[i].x, p[i].y, p[i + 1].x, p[i + 1].y);
  Edge(p[high(p)].x, p[high(p)].y, p[0].x, p[0].y);
End;

Procedure TRaster.AddStroke(Const p: TDrawPoints; aWidth: Single; aClosed,
  aDashed: Boolean; aZoom: Single);
Var
  h: Single;

  (*
   * Alle Teile laufen in die selbe Richtung, damit verstärken sie sich beim Überlappen anstatt sich aufzuheben
   *)
  Procedure Segment(Const a, b: TDrawPoint);
  Var
    l, nx, ny: Single;
  Begin
    l := hypot(b.x - a.x, b.y - a.y);
    If l < 0.001 Then exit;
    nx := -(b.y - a.y) / l * h;
    ny := (b.x - a.x) / l * h;
    Edge(a.x + nx, a.y + ny, b.x + nx, b.y + ny);
    Edge(b.x + nx, b.y + ny, b.x - nx, b.y - ny);
    Edge(b.x - nx, b.y - ny, a.x - nx, a.y - ny);
    Edge(a.x - nx, a.y - ny, a.x + nx, a.y + ny);
  End;

  Procedure Joint(Const a: TDrawPoint);
  Var
    k: Integer;
    c, n: TDrawPoint;
  Begin
    c := DrawPoint(a.x + h, a.y);
    For k := 1 To 8 Do Begin
      n := DrawPoint(a.x + h * cos(k * pi / 4), a.y - h * sin(k * pi / 4));
      Edge(c.x, c.y, n.x, n.y);
      c := n;
    End;
  End;

Var
  i, Last: Integer;
  a, b, c: TDrawPoint;
  l, Done, Rest, Step: Single;
  Pen: Boolean;
Begin
  h := max(0.35, aWidth / 2); // Dünnere Linien sieht man nicht mehr
  Last := high(p);
  If aClosed Then inc(Last);
  Pen := true;
  Rest := DashLength * aZoom;
  For i := 1 To Last Do Begin
    a := p[i - 1];
    b := p[i Mod length(p)];
    If Not aDashed Then Begin
      Segment(a, b);
      If (aWidth > 1.2) And (aClosed Or (i < Last)) Then Joint(b);
      Continue;
    End;
    l := hypot(b.x - a.x, b.y - a.y);
    If l < 0.001 Then Continue;
    Done := 0;
    c := a;
    While Done < l Do Begin
      Step := min(Rest, l - Done);
      Done := Done + Step;
      Rest := Rest - Step;
      If l - Done < 0.001 Then Done := l; // Sonst endet die Schleife bei Rundungsfehlern nie
      b := DrawPoint(a.x + (p[i Mod length(p)].x - a.x) * Done / l, a.y + (p[i Mod length(p)].y - a.y) * Done / l);
      If Pen Then Segment(c, b);
      c := b;
      If Rest <= 0.001 Then Begin
        Pen := Not Pen;
        Rest := DashLength * aZoom;
        If Not Pen Then Rest := GapLength * aZoom;
      End;
    End;
  End;
End;

{ TDrawing }

Constructor TDrawing.Create(aWidth, aHeight: Single);
Begin
  Inherited Create;
  Width := aWidth;
  Height := aHeight;
  fItems := Nil;
  fCount := 0;
  fHotSpots := Nil;
  fHotSpotCount := 0;
  fMeasure := TBitmap.Create;
  fMeasure.SetSize(1, 1);
  fMeasureSize := 0;
End;

Destructor TDrawing.Destroy;
Begin
  fMeasure.Free;
  Inherited Destroy;
End;

Function TDrawing.NewItem(aKind: TDrawKind; aPointCount: Integer): PDrawItem;
Begin
  If fCount > high(fItems) Then setlength(fItems, max(256, 2 * fCount));
  result := @fItems[fCount];
  inc(fCount);
  result^ := Default(TDrawItem);
  result^.Kind := aKind;
  result^.Fill := clNone;
  result^.Stroke := clNone;
  setlength(result^.Points, aPointCount);
End;

Function TDrawing.GetItem(Index: Integer): PDrawItem;
Begin
  result := @fItems[Index];
End;

Procedure CalcBounds(aItem: PDrawItem);
Var
  i: Integer;
  b: Single;
Begin
  b := 1;
  If aItem^.Stroke <> clNone Then b := b + aItem^.Width / 2;
  aItem^.Bounds := DrawRect(aItem^.Points[0].x, aItem^.Points[0].y, aItem^.Points[0].x, aItem^.Points[0].y);
  For i := 1 To high(aItem^.Points) Do Begin
    aItem^.Bounds.Left := min(aItem^.Bounds.Left, aItem^.Points[i].x);
    aItem^.Bounds.Top := min(aItem^.Bounds.Top, aItem^.Points[i].y);
    aItem^.Bounds.Right := max(aItem^.Bounds.Right, aItem^.Points[i].x);
    aItem^.Bounds.Bottom := max(aItem^.Bounds.Bottom, aItem^.Points[i].y);
  End;
  aItem^.Bounds.Left := aItem^.Bounds.Left - b;
  aItem^.Bounds.Top := aItem^.Bounds.Top - b;
  aItem^.Bounds.Right := aItem^.Bounds.Right + b;
  aItem^.Bounds.Bottom := aItem^.Bounds.Bottom + b;
End;

Procedure TDrawing.Rect(aLeft, aTop, aRight, aBottom: Single; aFill: TColor;
  aStroke: TColor; aWidth: Single; aRadius: Single);
Var
  p: PDrawItem;
Begin
  p := NewItem(dkRect, 2);
  p^.Points[0] := DrawPoint(min(aLeft, aRight), min(aTop, aBottom));
  p^.Points[1] := DrawPoint(max(aLeft, aRight), max(aTop, aBottom));
  p^.Fill := aFill;
  p^.Stroke := aStroke;
  p^.Width := aWidth;
  p^.Radius := aRadius;
  CalcBounds(p);
End;

Procedure TDrawing.Ellipse(aCenterX, aCenterY, aRadius: Single; aFill: TColor;
  aStroke: TColor; aWidth: Single);
Var
  p: PDrawItem;
Begin
  p := NewItem(dkEllipse, 2);
  p^.Points[0] := DrawPoint(aCenterX - aRadius, aCenterY - aRadius);
  p^.Points[1] := DrawPoint(aCenterX + aRadius, aCenterY + aRadius);
  p^.Fill := aFill;
  p^.Stroke := aStroke;
  p^.Width := aWidth;
  CalcBounds(p);
End;

Procedure TDrawing.Line(x1, y1, x2, y2: Single; aStroke: TColor;
  aWidth: Single; aDashed: Boolean);
Var
  p: PDrawItem;
Begin
  p := NewItem(dkPolyline, 2);
  p^.Points[0] := DrawPoint(x1, y1);
  p^.Points[1] := DrawPoint(x2, y2);
  p^.Stroke := aStroke;
  p^.Width := aWidth;
  p^.Dashed := aDashed;
  CalcBounds(p);
End;

Procedure TDrawing.Polygon(Const aPoints: Array Of TDrawPoint; aFill: TColor);
Var
  p: PDrawItem;
  i: Integer;
Begin
  If length(aPoints) < 3 Then exit;
  p := NewItem(dkPolygon, length(aPoints));
  For i := 0 To high(aPoints) Do p^.Points[i] := aPoints[i];
  p^.Fill := aFill;
  CalcBounds(p);
End;

Procedure TDrawing.Curve(Const p0, p1, p2, p3: TDrawPoint; aStroke: TColor;
  aWidth: Single; aDashed: Boolean);
Var
  p: PDrawItem;
Begin
  p := NewItem(dkCurve, 4);
  p^.Points[0] := p0;
  p^.Points[1] := p1;
  p^.Points[2] := p2;
  p^.Points[3] := p3;
  p^.Stroke := aStroke;
  p^.Width := aWidth;
  p^.Dashed := aDashed;
  CalcBounds(p); // Eine Bezierkurve verläßt nie die Hülle ihrer 4 Punkte
End;

Procedure TDrawing.Text(x, y: Single; aText: String; aSize: Single;
  aColor: TColor; aAlign: TDrawAlign; aBold: Boolean; aVertical: Boolean);
Var
  p: PDrawItem;
  w, a, h: Single;
Begin
  aText := CleanText(aText);
  If trim(aText) = '' Then exit;
  p := NewItem(dkText, 1);
  p^.Points[0] := DrawPoint(x, y);
  p^.Text := aText;
  p^.Size := aSize;
  p^.Fill := aColor;
  p^.Align := aAlign;
  p^.Bold := aBold;
  p^.Vertical := aVertical;
  w := TextWidth(aText, aSize, aBold);
  p^.TextWidth := w;
  a := 0;
  If aAlign = daCenter Then a := w / 2;
  If aAlign = daRight Then a := w;
  h := aSize * 0.75;
  If aVertical Then Begin
    p^.Bounds := DrawRect(x - h, y + a - w, x + h, y + a);
  End
  Else Begin
    p^.Bounds := DrawRect(x - a, y - h, x - a + w, y + h);
  End;
End;

Function TDrawing.TextWidth(Const aText: String; aSize: Single; aBold: Boolean
  ): Single;
Const
  MeasureSize = 40; // Groß messen, sonst wird bei kleinen Schriften zu viel gerundet
Begin
  If (fMeasureSize = 0) Or (fMeasureBold <> aBold) Then Begin
    fMeasureSize := MeasureSize;
    fMeasureBold := aBold;
    fMeasure.Canvas.Font.Height := -MeasureSize;
    fMeasure.Canvas.Font.Bold := aBold;
  End;
  result := fMeasure.Canvas.TextWidth(aText) * aSize / MeasureSize;
End;

Function TDrawing.FitText(Const aText: String; aMaxWidth, aSize: Single;
  aBold: Boolean): String;
Var
  lo, hi, m: Integer;
  s: String;
Begin
  s := CleanText(aText);
  If TextWidth(s, aSize, aBold) <= aMaxWidth Then exit(s);
  lo := 0;
  hi := UTF8Length(s) - 1;
  While lo < hi Do Begin
    m := (lo + hi + 1) Div 2;
    If TextWidth(UTF8Copy(s, 1, m) + '..', aSize, aBold) <= aMaxWidth Then lo := m
    Else hi := m - 1;
  End;
  result := '';
  If lo >= 3 Then result := UTF8Copy(s, 1, lo) + '..';
End;

Procedure TDrawing.AddHotSpot(aLeft, aTop, aRight, aBottom: Single;
  Const aHint: String; Const aFilename: String; aLine: Integer);
Begin
  If fHotSpotCount > high(fHotSpots) Then setlength(fHotSpots, max(64, 2 * fHotSpotCount));
  fHotSpots[fHotSpotCount].Area := DrawRect(aLeft, aTop, aRight, aBottom);
  fHotSpots[fHotSpotCount].Hint := aHint;
  fHotSpots[fHotSpotCount].Filename := aFilename;
  fHotSpots[fHotSpotCount].Line := aLine;
  inc(fHotSpotCount);
End;

Function TDrawing.HotSpotAt(x, y: Single; Out aHotSpot: THotSpot): Boolean;
Var
  i: Integer;
Begin
  result := false;
  aHotSpot := Default(THotSpot);
  For i := fHotSpotCount - 1 Downto 0 Do Begin // Der oberste gewinnt
    With fHotSpots[i].Area Do result := (x >= Left) And (x < Right) And (y >= Top) And (y < Bottom);
    If result Then Begin
      aHotSpot := fHotSpots[i];
      exit;
    End;
  End;
End;

Procedure TDrawing.PaintTo(Const aCanvas: TCanvas; Const aDest: TRect;
  aZoom: Double; Const aOffset: TPoint; aSmooth: Boolean);

  Function Transform(Const p: TDrawPoints): TDrawPoints;
  Var
    k: Integer;
  Begin
    result := Nil;
    setlength(result, length(p));
    For k := 0 To high(p) Do Begin
      result[k].x := p[k].x * aZoom - aOffset.x;
      result[k].y := p[k].y * aZoom - aOffset.y;
    End;
  End;

  // RestoreDC stellt auch Schrift und Pinsel zurück, davon weiß der Canvas aber nichts und würde die falschen weiter benutzen
  Procedure ForgetState;
  Begin
    aCanvas.Font.Height := aCanvas.Font.Height - 1;
    aCanvas.Brush.Style := bsSolid;
    aCanvas.Brush.Style := bsClear;
  End;

  Function ToPixels(Const p: TDrawPoints; dx, dy: Integer): TPointArray;
  Var
    k: Integer;
  Begin
    result := Nil;
    setlength(result, length(p));
    For k := 0 To high(p) Do result[k] := point(round(EnsureRange(p[k].x, -30000, 30000)) + dx, round(EnsureRange(p[k].y, -30000, 30000)) + dy);
  End;

Var
  Raw: TRawImage;
  Bitmap: TBitmap;
  Raster: TRaster;
  i, j, k, w, h, saved, x, y, fs: Integer;
  View, b: TDrawRect;
  p: TDrawPoints;
  px: TPointArray;
  r: TRect;
  Covers: Array Of Integer; // Alle gefüllten Rechtecke, diese können Texte verdecken
  CoverCount: Integer;
  Style: TTextStyle;
Begin
  w := aDest.Right - aDest.Left;
  h := aDest.Bottom - aDest.Top;
  If (w <= 0) Or (h <= 0) Then exit;
  View := DrawRect(aOffset.x / aZoom, aOffset.y / aZoom, (aOffset.x + w) / aZoom, (aOffset.y + h) / aZoom);
  Covers := Nil;
  setlength(Covers, fCount);
  CoverCount := 0;
  Raster := Nil;
  Bitmap := Nil;
  Raw.Init;
  saved := SaveDC(aCanvas.Handle);
  Try
    If aSmooth Then Begin
      Raw.Description.Init_BPP32_B8G8R8_BIO_TTB(w, h);
      Raw.CreateData(false);
      Raster := TRaster.Create(w, h, PCardinal(Raw.Data));
      Raster.Clear(clWhite);
    End
    Else Begin
      aCanvas.Brush.Style := bsSolid;
      aCanvas.Brush.Color := clWhite;
      aCanvas.FillRect(aDest);
      IntersectClipRect(aCanvas.Handle, aDest.Left, aDest.Top, aDest.Right, aDest.Bottom);
    End;
    // 1. Die Formen
    For i := 0 To fCount - 1 Do Begin
      With fItems[i] Do Begin
        If (Kind = dkText) Or (Bounds.Right < View.Left) Or (Bounds.Left > View.Right) Or (Bounds.Bottom < View.Top) Or (Bounds.Top > View.Bottom) Then Continue;
        Case Kind Of
          dkRect: p := Transform(RoundRectPoints(fItems[i], aZoom));
          dkEllipse: p := Transform(EllipsePoints(fItems[i], aZoom));
          dkCurve: p := Transform(CurveToPoints(Points, aZoom));
        Else p := Transform(Points);
        End;
        If (Kind = dkRect) And (Fill <> clNone) Then Begin
          Covers[CoverCount] := i;
          inc(CoverCount);
        End;
        If aSmooth Then Begin
          If Fill <> clNone Then Begin
            Raster.AddPolygon(p);
            Raster.Fill(Fill);
          End;
          If Stroke <> clNone Then Begin
            Raster.AddStroke(p, Width * aZoom, Kind In [dkRect, dkEllipse, dkPolygon], Dashed, aZoom);
            Raster.Fill(Stroke);
          End;
        End
        Else Begin
          px := ToPixels(p, aDest.Left, aDest.Top);
          aCanvas.Pen.Style := psSolid;
          If Dashed Then aCanvas.Pen.Style := psDash;
          aCanvas.Pen.Width := max(1, round(Width * aZoom));
          aCanvas.Pen.Color := Stroke;
          aCanvas.Brush.Style := bsSolid;
          aCanvas.Brush.Color := Fill;
          If Kind In [dkPolyline, dkCurve] Then Begin
            aCanvas.Polyline(px);
          End
          Else Begin
            If Fill = clNone Then aCanvas.Brush.Style := bsClear;
            If Stroke = clNone Then aCanvas.Pen.Color := Fill;
            aCanvas.Polygon(px);
          End;
        End;
      End;
    End;
    If aSmooth Then Begin
      Bitmap := TBitmap.Create;
      Bitmap.LoadFromRawImage(Raw, true);
      Raw.Init; // Die Daten gehören jetzt dem Bitmap
      aCanvas.Draw(aDest.Left, aDest.Top, Bitmap);
      IntersectClipRect(aCanvas.Handle, aDest.Left, aDest.Top, aDest.Right, aDest.Bottom);
    End;
    // 2. Die Texte
    Style := aCanvas.TextStyle;
    aCanvas.Brush.Style := bsClear;
    For i := 0 To fCount - 1 Do Begin
      With fItems[i] Do Begin
        If (Kind <> dkText) Or (Bounds.Right < View.Left) Or (Bounds.Left > View.Right) Or (Bounds.Bottom < View.Top) Or (Bounds.Top > View.Bottom) Then Continue;
        fs := round(Size * aZoom);
        If fs < 4 Then Continue; // Kleiner kann man das eh nicht mehr lesen
        // Alles was nach dem Text gezeichnet wurde verdeckt ihn
        k := -1;
        For j := CoverCount - 1 Downto 0 Do Begin
          If Covers[j] < i Then break;
          b := fItems[Covers[j]].Bounds;
          If (b.Right <= Bounds.Left) Or (b.Left >= Bounds.Right) Or (b.Bottom <= Bounds.Top) Or (b.Top >= Bounds.Bottom) Then Continue;
          If k = -1 Then k := SaveDC(aCanvas.Handle);
          r := Classes.Rect(round(b.Left * aZoom) - aOffset.x, round(b.Top * aZoom) - aOffset.y, round(b.Right * aZoom) - aOffset.x, round(b.Bottom * aZoom) - aOffset.y);
          ExcludeClipRect(aCanvas.Handle, r.Left + aDest.Left, r.Top + aDest.Top, r.Right + aDest.Left, r.Bottom + aDest.Top);
        End;
        aCanvas.Font.Height := -fs;
        aCanvas.Font.Bold := Bold;
        aCanvas.Font.Color := Fill;
        x := round(Points[0].x * aZoom) - aOffset.x + aDest.Left;
        y := round(Points[0].y * aZoom) - aOffset.y + aDest.Top;
        w := 0;
        If Align <> daLeft Then w := aCanvas.TextWidth(Text);
        If Align = daCenter Then w := w Div 2;
        h := aCanvas.TextHeight('Ag') Div 2;
        If Vertical Then Begin
          aCanvas.Font.Orientation := 900;
          aCanvas.TextOut(x - h, y + w, Text);
          aCanvas.Font.Orientation := 0;
        End
        Else Begin
          aCanvas.TextOut(x - w, y - h, Text);
        End;
        If k <> -1 Then Begin
          RestoreDC(aCanvas.Handle, k);
          ForgetState;
        End;
      End;
    End;
    aCanvas.TextStyle := Style;
  Finally
    RestoreDC(aCanvas.Handle, saved);
    ForgetState;
    Raster.Free;
    Bitmap.Free;
    Raw.FreeData;
  End;
End;

Function TDrawing.ToBitmap(aZoom: Double): TBitmap;
Const
  MaxPixels = 150 * 1000 * 1000; // Braucht beim Zeichnen schon etwa 1,6 GB
Begin
  If (Width * aZoom) * (Height * aZoom) > MaxPixels Then Begin
    Raise Exception.CreateFmt('The picture is too large for pixels (%.0f x %.0f), please save it as SVG.', [Width * aZoom, Height * aZoom]);
  End;
  result := TBitmap.Create;
  Try
    result.PixelFormat := pf24bit;
    result.SetSize(max(1, ceil(Width * aZoom)), max(1, ceil(Height * aZoom)));
    PaintTo(result.Canvas, Classes.Rect(0, 0, result.Width, result.Height), aZoom, point(0, 0));
  Except
    result.Free;
    Raise;
  End;
End;

Procedure TDrawing.SaveToPNG(Const aFilename: String; aZoom: Double);
Var
  b: TBitmap;
  png: TPortableNetworkGraphic;
Begin
  b := ToBitmap(aZoom);
  png := TPortableNetworkGraphic.Create;
  Try
    png.Assign(b);
    png.SaveToFile(aFilename);
  Finally
    png.Free;
    b.Free;
  End;
End;

Procedure TDrawing.SaveToSVG(Const aFilename: String);
Var
  sl: TStringList;
  fmt: TFormatSettings;

  Function N(aValue: Single): String;
  Begin
    result := FormatFloat('0.##', aValue, fmt);
  End;

  Function C(aColor: TColor): String;
  Begin
    If aColor = clNone Then exit('none');
    aColor := ColorToRGB(aColor);
    result := '#' + lowercase(IntToHex(Red(aColor), 2) + IntToHex(Green(aColor), 2) + IntToHex(Blue(aColor), 2));
  End;

  Function Escape(Const s: String): String;
  Begin
    result := StringReplace(s, '&', '&amp;', [rfReplaceAll]);
    result := StringReplace(result, '<', '&lt;', [rfReplaceAll]);
    result := StringReplace(result, '>', '&gt;', [rfReplaceAll]);
    result := StringReplace(result, '"', '&quot;', [rfReplaceAll]);
  End;

  Function Paint(Const aItem: TDrawItem): String;
  Begin
    result := format(' fill="%s"', [C(aItem.Fill)]);
    If aItem.Stroke <> clNone Then Begin
      result := result + format(' stroke="%s" stroke-width="%s"', [C(aItem.Stroke), N(aItem.Width)]);
      If aItem.Dashed Then result := result + format(' stroke-dasharray="%d %d"', [DashLength, GapLength]);
    End;
  End;

  Function PointList(Const p: TDrawPoints): String;
  Var
    k: Integer;
  Begin
    result := '';
    For k := 0 To high(p) Do Begin
      If k > 0 Then result := result + ' ';
      result := result + N(p[k].x) + ',' + N(p[k].y);
    End;
  End;

Const
  Anchors: Array[TDrawAlign] Of String = ('start', 'middle', 'end');
Var
  i: Integer;
  s: String;
Begin
  fmt := DefaultFormatSettings;
  fmt.DecimalSeparator := '.';
  sl := TStringList.Create;
  Try
    sl.Add('<?xml version="1.0" encoding="UTF-8"?>');
    sl.Add(format('<svg xmlns="http://www.w3.org/2000/svg" width="%s" height="%s" viewBox="0 0 %s %s" font-family="''Segoe UI'', ''DejaVu Sans'', Arial, sans-serif">',
      [N(Width), N(Height), N(Width), N(Height)]));
    sl.Add(format('<rect width="%s" height="%s" fill="#ffffff"/>', [N(Width), N(Height)]));
    For i := 0 To fCount - 1 Do Begin
      With fItems[i] Do Begin
        Case Kind Of
          dkRect: Begin
              s := format('<rect x="%s" y="%s" width="%s" height="%s"', [N(Points[0].x), N(Points[0].y), N(Points[1].x - Points[0].x), N(Points[1].y - Points[0].y)]);
              If Radius > 0 Then s := s + format(' rx="%s"', [N(Radius)]);
              sl.Add(s + Paint(fItems[i]) + '/>');
            End;
          dkEllipse: sl.Add(format('<ellipse cx="%s" cy="%s" rx="%s" ry="%s"', [N((Points[0].x + Points[1].x) / 2), N((Points[0].y + Points[1].y) / 2),
              N((Points[1].x - Points[0].x) / 2), N((Points[1].y - Points[0].y) / 2)]) + Paint(fItems[i]) + '/>');
          dkPolygon: sl.Add('<polygon points="' + PointList(Points) + '"' + Paint(fItems[i]) + '/>');
          dkPolyline: sl.Add('<polyline points="' + PointList(Points) + '"' + Paint(fItems[i]) + '/>');
          dkCurve: sl.Add(format('<path d="M%s C%s %s %s"', [PointList([Points[0]]), PointList([Points[1]]), PointList([Points[2]]), PointList([Points[3]])]) + Paint(fItems[i]) + '/>');
          dkText: Begin
              // textLength, damit auch eine andere Schriftart nicht über den Rand läuft
              If Vertical Then Begin
                s := format('<text transform="translate(%s %s) rotate(-90)"', [N(Points[0].x + Size * 0.35), N(Points[0].y)]);
              End
              Else Begin
                s := format('<text x="%s" y="%s"', [N(Points[0].x), N(Points[0].y + Size * 0.35)]);
              End;
              s := s + format(' font-size="%s" fill="%s" text-anchor="%s" textLength="%s" lengthAdjust="spacingAndGlyphs"', [N(Size), C(Fill), Anchors[Align], N(TextWidth)]);
              If Bold Then s := s + ' font-weight="bold"';
              sl.Add(s + '>' + Escape(Text) + '</text>');
            End;
        End;
      End;
    End;
    sl.Add('</svg>');
    sl.SaveToFile(aFilename);
  Finally
    sl.Free;
  End;
End;

End.
