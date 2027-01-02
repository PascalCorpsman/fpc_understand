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
Unit Unit11;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  Types, ufpc_understand, uprojectcharts, udrawing;

Type

  TChartCell = Record
    Kind: TChartKind;
    Area: TRect; // Inklusive Überschrift
    Chart: TRect;
    Drawing: TDrawing;
  End;

  { TForm11 }

  TForm11 = Class(TForm)
    Button1: TButton;
    ListBox1: TListBox;
    PaintBox1: TPaintBox;
    Panel1: TPanel;
    SaveDialog1: TSaveDialog;
    ScrollBox1: TScrollBox;
    Splitter1: TSplitter;
    Procedure Button1Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure ListBox1Click(Sender: TObject);
    Procedure PaintBox1DblClick(Sender: TObject);
    Procedure PaintBox1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure PaintBox1MouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    Procedure PaintBox1Paint(Sender: TObject);
    Procedure ScrollBox1Resize(Sender: TObject);
  private
    fProject: TProject;
    fCharts: TProjectCharts;
    fCells: Array Of TChartCell;
    fBuffer: TBitmap; // Das fertige Bild, damit beim Scrollen nicht neu gezeichnet werden muss
    fMousePos: TPoint;
    fResizeTimer: TTimer; // Beim Ziehen am Fensterrand nicht jedes mal alles neu berechnen
    fClientSize: TSize; // Dafür wurde fCells berechnet
    fIgnoreDblClick: Boolean; // Der 1. Klick hat das Diagramm gewechselt, der 2. gehört noch dazu
    Procedure ResizeTimerTimer(Sender: TObject);
    Procedure PaintBox1ShowHint(Sender: TObject; HintInfo: PHintInfo);
    Procedure ClearCells;
    Procedure CreateCells;
    Procedure ShowChart(aIndex: Integer);
    Function CellAt(X, Y: Integer): Integer; // -1 = keine
    Function HotSpotAt(X, Y: Integer; Out aHotSpot: THotSpot): Boolean; // Area ist in Koordinaten der PaintBox
  public
    (*
     * aAllFiles: Alle Dateien des Projektes, nur damit stimmen die Beziehungen zwischen den Units
     * aList    : Was angezeigt werden soll
     *)
    Procedure InitCharts(aAllFiles, aList: TProjectFilesInfo; Const aProject: TProject);
  End;

Var
  Form11: TForm11;

Implementation

{$R *.lfm}

Uses math, LCLType
  , Unit13 // Code Window
  ;

Const
  CellSpace = 8;
  TitleHeight = 44;
  OverviewCharts: Array[0..8] Of TChartKind = (
    ckLines, ckComplexity, ckScatter,
    ckTreemap, ckComplexMethods, ckLargeMethods,
    ckCoupling, ckComplexFiles, ckLargeFiles);

  { TForm11 }

Procedure TForm11.FormCreate(Sender: TObject);
Var
  k: TChartKind;
Begin
  caption := 'Chart statistics';
  fCharts := Nil;
  fCells := Nil;
  fProject := Nil;
  fBuffer := TBitmap.Create;
  fIgnoreDblClick := false;
  fClientSize := Size(0, 0);
  fResizeTimer := TTimer.Create(self);
  fResizeTimer.Enabled := false;
  fResizeTimer.Interval := 100;
  fResizeTimer.OnTimer := @ResizeTimerTimer;
  PaintBox1.OnShowHint := @PaintBox1ShowHint; // Gibt es nicht im Objektinspektor
  ListBox1.Items.Add('Overview');
  For k In TChartKind Do ListBox1.Items.Add(ChartTitle(k));
  ListBox1.ItemIndex := 0;
End;

Procedure TForm11.FormDestroy(Sender: TObject);
Begin
  ClearCells;
  fCharts.Free;
  fCharts := Nil;
  fBuffer.Free;
  fBuffer := Nil;
End;

Procedure TForm11.FormKeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If (Key = VK_ESCAPE) And (Shift = []) Then Begin
    // Erst wieder die Übersicht zeigen, dann das Fenster schließen
    If ListBox1.ItemIndex <= 0 Then Begin
      Close;
    End
    Else Begin
      ShowChart(0);
    End;
    Key := 0;
  End;
End;

Procedure TForm11.ListBox1Click(Sender: TObject);
Begin
  ShowChart(ListBox1.ItemIndex);
End;

Procedure TForm11.ShowChart(aIndex: Integer);
Begin
  ListBox1.ItemIndex := max(0, aIndex);
  Button1.Enabled := ListBox1.ItemIndex > 0;
  ScrollBox1.HorzScrollBar.Position := 0;
  ScrollBox1.VertScrollBar.Position := 0;
  CreateCells;
End;

Procedure TForm11.ClearCells;
Var
  i: Integer;
Begin
  For i := 0 To high(fCells) Do fCells[i].Drawing.Free;
  setlength(fCells, 0);
End;

Procedure TForm11.CreateCells;
Var
  i, w, h: Integer;
  aSize: TSize;
Begin
  ClearCells;
  If Not assigned(fCharts) Then exit;
  aSize := Size(ScrollBox1.ClientWidth, ScrollBox1.ClientHeight);
  fClientSize := aSize;
  If ListBox1.ItemIndex <= 0 Then Begin
    // Unterhalb einer gewissen Größe ist nichts mehr zu erkennen, dann lieber scrollen
    aSize.cx := max(aSize.cx, 900);
    aSize.cy := max(aSize.cy, 690);
    setlength(fCells, length(OverviewCharts));
    w := aSize.cx Div 3;
    h := aSize.cy Div 3;
    For i := 0 To high(fCells) Do Begin
      fCells[i].Kind := OverviewCharts[i];
      fCells[i].Area := Bounds((i Mod 3) * w, (i Div 3) * h, w, h);
    End;
  End
  Else Begin
    setlength(fCells, 1);
    fCells[0].Kind := TChartKind(ListBox1.ItemIndex - 1);
    If fCells[0].Kind = ckMatrix Then Begin
      aSize.cx := max(aSize.cx, min(8000, round(fCharts.MatrixSize)));
      aSize.cy := max(aSize.cy, min(8000, round(fCharts.MatrixSize)));
    End;
    fCells[0].Area := Rect(0, 0, aSize.cx, aSize.cy);
  End;
  For i := 0 To high(fCells) Do Begin
    With fCells[i] Do Begin
      Chart := Rect(Area.Left + CellSpace, Area.Top + TitleHeight, max(Area.Left + CellSpace + 1, Area.Right - CellSpace), max(Area.Top + TitleHeight + 1, Area.Bottom - CellSpace));
      Drawing := fCharts.Chart(Kind, Chart.Width, Chart.Height);
    End;
  End;
  PaintBox1.SetBounds(PaintBox1.Left, PaintBox1.Top, aSize.cx, aSize.cy);

  fBuffer.SetSize(aSize.cx, aSize.cy);
  fBuffer.Canvas.Brush.Style := bsSolid;
  fBuffer.Canvas.Brush.Color := clWhite;
  fBuffer.Canvas.FillRect(0, 0, aSize.cx, aSize.cy);
  For i := 0 To high(fCells) Do Begin
    fCells[i].Drawing.PaintTo(fBuffer.Canvas, fCells[i].Chart, 1, Point(0, 0));
    With fBuffer.Canvas Do Begin
      Font.Assign(self.Font);
      Brush.Style := bsClear;
      Font.Color := ColorText;
      Font.Height := -16;
      Font.Style := [fsBold];
      TextOut(fCells[i].Area.Left + CellSpace, fCells[i].Area.Top + 4, ChartTitle(fCells[i].Kind));
      Font.Height := -12;
      Font.Style := [];
      Font.Color := ColorTextLight;
      TextOut(fCells[i].Area.Left + CellSpace, fCells[i].Area.Top + 25, fCharts.Info(fCells[i].Kind));
      Brush.Style := bsSolid;
      If length(fCells) > 1 Then Begin
        Pen.Color := ColorGridLine;
        Line(fCells[i].Area.Right - 1, fCells[i].Area.Top, fCells[i].Area.Right - 1, fCells[i].Area.Bottom);
        Line(fCells[i].Area.Left, fCells[i].Area.Bottom - 1, fCells[i].Area.Right, fCells[i].Area.Bottom - 1);
      End;
    End;
  End;
  PaintBox1.Invalidate;
End;

Function TForm11.CellAt(X, Y: Integer): Integer;
Var
  i: Integer;
Begin
  result := -1;
  For i := 0 To high(fCells) Do Begin
    If PtInRect(fCells[i].Area, Point(x, y)) Then exit(i);
  End;
End;

Function TForm11.HotSpotAt(X, Y: Integer; Out aHotSpot: THotSpot): Boolean;
Var
  i: Integer;
Begin
  result := false;
  aHotSpot := Default(THotSpot);
  i := CellAt(x, y);
  If i = -1 Then exit;
  If Not fCells[i].Drawing.HotSpotAt(x - fCells[i].Chart.Left, y - fCells[i].Chart.Top, aHotSpot) Then exit;
  result := true;
  aHotSpot.Area.Left := aHotSpot.Area.Left + fCells[i].Chart.Left;
  aHotSpot.Area.Right := aHotSpot.Area.Right + fCells[i].Chart.Left;
  aHotSpot.Area.Top := aHotSpot.Area.Top + fCells[i].Chart.Top;
  aHotSpot.Area.Bottom := aHotSpot.Area.Bottom + fCells[i].Chart.Top;
End;

Procedure TForm11.PaintBox1Paint(Sender: TObject);
Begin
  PaintBox1.Canvas.Draw(0, 0, fBuffer);
End;

Procedure TForm11.PaintBox1MouseMove(Sender: TObject; Shift: TShiftState; X,
  Y: Integer);
Var
  Spot: THotSpot;
Begin
  fMousePos := Point(x, y);
  If HotSpotAt(x, y, Spot) And (Spot.Filename <> '') Or
    ((length(fCells) > 1) And (CellAt(x, y) <> -1) And (y < fCells[CellAt(x, y)].Chart.Top)) Then Begin
    PaintBox1.Cursor := crHandPoint;
  End
  Else Begin
    PaintBox1.Cursor := crDefault;
  End;
End;

Procedure TForm11.PaintBox1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  i: Integer;
Begin
  // In der Übersicht öffnet ein Klick auf die Überschrift das Diagramm in groß
  fMousePos := Point(x, y);
  i := CellAt(x, y);
  If Not (ssDouble In Shift) Then fIgnoreDblClick := false;
  If (Button = mbLeft) And (length(fCells) > 1) And (i <> -1) Then Begin
    If y < fCells[i].Chart.Top Then Begin
      ShowChart(ord(fCells[i].Kind) + 1);
      fIgnoreDblClick := true;
    End;
  End;
End;

Procedure TForm11.PaintBox1DblClick(Sender: TObject);
Var
  Spot: THotSpot;
Begin
  If fIgnoreDblClick Then exit;
  If Not HotSpotAt(fMousePos.x, fMousePos.y, Spot) Then exit;
  If Spot.Filename = '' Then exit;
  If Spot.Line >= 0 Then Begin
    Form13.OpenFile(fProject, Spot.Filename, Spot.Line);
  End
  Else Begin
    Form13.OpenFile(fProject, Spot.Filename);
  End;
End;

Procedure TForm11.PaintBox1ShowHint(Sender: TObject; HintInfo: PHintInfo);
Var
  Spot: THotSpot;
  i: Integer;
Begin
  i := CellAt(HintInfo^.CursorPos.x, HintInfo^.CursorPos.y);
  If HotSpotAt(HintInfo^.CursorPos.x, HintInfo^.CursorPos.y, Spot) And (Spot.Hint <> '') Then Begin
    HintInfo^.HintStr := Spot.Hint;
    If Spot.Filename <> '' Then HintInfo^.HintStr := HintInfo^.HintStr + LineEnding + 'Double click = show code';
    // Auf dem nächsten Element steht etwas anderes
    HintInfo^.CursorRect := Rect(floor(Spot.Area.Left), floor(Spot.Area.Top), ceil(Spot.Area.Right), ceil(Spot.Area.Bottom));
  End
  Else If (length(fCells) > 1) And (i <> -1) And (HintInfo^.CursorPos.y < fCells[i].Chart.Top) Then Begin
    HintInfo^.HintStr := 'Click = enlarge, Esc = back to the overview';
    HintInfo^.CursorRect := Rect(fCells[i].Area.Left, fCells[i].Area.Top, fCells[i].Area.Right, fCells[i].Chart.Top);
  End
  Else Begin
    HintInfo^.HintStr := '';
    HintInfo^.CursorRect := Bounds(HintInfo^.CursorPos.x, HintInfo^.CursorPos.y, 1, 1);
  End;
End;

Procedure TForm11.ScrollBox1Resize(Sender: TObject);
Begin
  // Kommt auch aus CreateCells heraus, wenn die Scrollbalken erscheinen oder verschwinden
  If Not assigned(fResizeTimer) Then exit;
  fResizeTimer.Enabled := false;
  fResizeTimer.Enabled := true;
End;

Procedure TForm11.ResizeTimerTimer(Sender: TObject);
Begin
  fResizeTimer.Enabled := false;
  If (fClientSize.cx <> ScrollBox1.ClientWidth) Or (fClientSize.cy <> ScrollBox1.ClientHeight) Then CreateCells;
End;

Procedure TForm11.Button1Click(Sender: TObject);
Var
  Kind: TChartKind;
  Drawing: TDrawing;
Begin
  If Not assigned(fCharts) Or (ListBox1.ItemIndex <= 0) Then exit;
  Kind := TChartKind(ListBox1.ItemIndex - 1);
  SaveDialog1.FileName := fProject.Name + ' - ' + ChartTitle(Kind) + '.svg';
  If Not SaveDialog1.Execute Then exit;
  Drawing := fCharts.Chart(Kind, fCells[0].Chart.Width, fCells[0].Chart.Height);
  Try
    Try
      If lowercase(ExtractFileExt(SaveDialog1.FileName)) = '.png' Then Begin
        Drawing.SaveToPNG(SaveDialog1.FileName, 2);
      End
      Else Begin
        Drawing.SaveToSVG(SaveDialog1.FileName);
      End;
    Except
      On av: Exception Do showmessage('Could not save the chart: ' + av.Message);
    End;
  Finally
    Drawing.Free;
  End;
End;

Procedure TForm11.InitCharts(aAllFiles, aList: TProjectFilesInfo;
  Const aProject: TProject);
Begin
  ClearCells;
  fCharts.Free;
  fProject := aProject;
  fCharts := TProjectCharts.Create(aAllFiles, aList, aProject);
  ShowChart(ListBox1.ItemIndex); // Beim Aktualisieren soll das selbe Diagramm offen bleiben
End;

End.

