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
Unit uprojectcharts;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Graphics, Types, ufpc_understand, uprojectrisks, udrawing;

Type

  TChartKind = (
    ckLines // Aufteilung in Code, Kommentar und Leerzeilen
    , ckComplexity // Wie viele Methoden fallen in welche Stufe
    , ckTreemap // Ordner / Unit / Methode
    , ckComplexMethods
    , ckLargeMethods
    , ckScatter // Zeilen gegen CC
    , ckComplexFiles
    , ckLargeFiles
    , ckCoupling // Benutzt / Wird benutzt von
    , ckMatrix // Welche Unit benutzt welche
    );

  { TProjectCharts }

  (*
   * Erzeugt alle Diagramme zu einem Projekt, die Zeichnungen muss der Aufrufer wieder freigeben
   *)
  TProjectCharts = Class
  private
    fFiles: TProjectFilesInfo; // Was angezeigt werden soll
    fAllFiles: TProjectFilesInfo;
    fProject: TProject;
    fRelations: TUnitRelations; // Zu fAllFiles
    fAllIndex: TIntegerDynArray; // fFiles -> fAllFiles
    Function LevelColor(aCC: Integer): TColor;
    Function NoData(aWidth, aHeight: Single; Const aText: String): TDrawing;
    Procedure DrawLevelLegend(Const aDrawing: TDrawing; x, y: Single);

    Function Lines(aWidth, aHeight: Single): TDrawing;
    Function Complexity(aWidth, aHeight: Single): TDrawing;
    Function Treemap(aWidth, aHeight: Single): TDrawing;
    Function Methods(aWidth, aHeight: Single; aByLines: Boolean): TDrawing;
    Function Files(aWidth, aHeight: Single; aByLines: Boolean): TDrawing;
    Function Scatter(aWidth, aHeight: Single): TDrawing;
    Function Coupling(aWidth, aHeight: Single): TDrawing;
    Function Matrix(aWidth, aHeight: Single): TDrawing;
  public
    ShrinkToFit: Boolean; // True, dann werden Balkendiagramme mit wenigen Einträgen niedriger als verlangt
    Constructor Create(aAllFiles, aFiles: TProjectFilesInfo; aProject: TProject);
    Function Chart(aKind: TChartKind; aWidth, aHeight: Single): TDrawing;
    Function Info(aKind: TChartKind): String; // Was genau ist zu sehen
    Function MatrixSize: Single; // So groß muss die Matrix sein, damit alle Namen lesbar sind
  End;

Function ChartTitle(aKind: TChartKind): String;

Implementation

Uses Math, ugraphview;

Const
  FontSize = 12;
  SmallFont = 11;
  MinBarHeight = 18;
  MaxBarHeight = 30;
  ColorBar = TColor($00B98C4E); // Blau, für alles was keine Wertung ist
  ColorComment = TColor($0070B87A);
  ColorEmpty = TColor($00D0D0D0);

Type

  TBar = Record
    Caption: String;
    Value: Double;
    ValueText: String;
    Color: TColor;
    Hint: String;
    Filename: String;
    Line: Integer;
  End;

  TBars = Array Of TBar;

Function ChartTitle(aKind: TChartKind): String;
Const
  Titles: Array[TChartKind] Of String = ('Lines', 'Complexity levels', 'Project map', 'Most complex methods', 'Largest methods',
    'Size and complexity', 'Most complex files', 'Largest files', 'Coupling of the units', 'Dependency matrix');
Begin
  result := Titles[aKind];
End;

Procedure SortBars(Var aBars: TBars; li, re: Integer);
Var
  l, r: Integer;
  p: Double;
  h: TBar;
Begin
  If li >= re Then exit;
  p := aBars[(li + re) Div 2].Value;
  l := li;
  r := re;
  While l <= r Do Begin
    While aBars[l].Value > p Do inc(l);
    While aBars[r].Value < p Do dec(r);
    If l <= r Then Begin
      h := aBars[l];
      aBars[l] := aBars[r];
      aBars[r] := h;
      inc(l);
      dec(r);
    End;
  End;
  SortBars(aBars, li, r);
  SortBars(aBars, l, re);
End;

(*
 * Waagerechte Balken, von oben nach unten. Es werden so viele angezeigt wie Platz haben
 *)
Procedure DrawBars(Const aDrawing: TDrawing; Const aArea: TDrawRect;
  Const aBars: TBars);
Var
  i, cnt: Integer;
  w, v, h, y, m, x, Len: Single;
  s: String;
Begin
  If length(aBars) = 0 Then exit;
  cnt := min(length(aBars), max(1, trunc((aArea.Bottom - aArea.Top) / MinBarHeight)));
  If cnt < length(aBars) Then cnt := max(1, trunc((aArea.Bottom - aArea.Top - MinBarHeight) / MinBarHeight)); // Platz für den Hinweis
  w := 0;
  v := 0;
  m := 0;
  For i := 0 To cnt - 1 Do Begin
    w := max(w, aDrawing.TextWidth(aBars[i].Caption, FontSize));
    v := max(v, aDrawing.TextWidth(aBars[i].ValueText, FontSize));
    m := max(m, aBars[i].Value);
  End;
  If m <= 0 Then m := 1;
  w := min(w, (aArea.Right - aArea.Left) * 0.45);
  h := (aArea.Bottom - aArea.Top) / cnt;
  If cnt < length(aBars) Then h := (aArea.Bottom - aArea.Top - MinBarHeight) / cnt;
  h := min(h, MaxBarHeight);
  x := aArea.Left + w + 8;
  For i := 0 To cnt - 1 Do Begin
    y := aArea.Top + i * h;
    s := aDrawing.FitText(aBars[i].Caption, w + 1, FontSize);
    aDrawing.Text(x - 8, y + h / 2, s, FontSize, ColorText, daRight);
    Len := max(1, (aArea.Right - x - v - 8) * aBars[i].Value / m);
    aDrawing.Rect(x, y + h * 0.15, x + Len, y + h * 0.85, aBars[i].Color, clNone, 1, 2);
    aDrawing.Text(x + Len + 6, y + h / 2, aBars[i].ValueText, FontSize, ColorTextLight);
    aDrawing.AddHotSpot(aArea.Left, y, aArea.Right, y + h, aBars[i].Hint, aBars[i].Filename, aBars[i].Line);
  End;
  If cnt < length(aBars) Then Begin
    aDrawing.Text(x, aArea.Top + cnt * h + MinBarHeight / 2, format('.. and %d more', [length(aBars) - cnt]), SmallFont, ColorTextLight);
  End;
End;

{ TProjectCharts }

Constructor TProjectCharts.Create(aAllFiles, aFiles: TProjectFilesInfo;
  aProject: TProject);
Var
  i, j: Integer;
  Names: TStringList;
Begin
  Inherited Create;
  ShrinkToFit := false;
  fFiles := aFiles;
  fAllFiles := aAllFiles;
  fProject := aProject;
  fRelations := CalcRelations(aAllFiles);
  fAllIndex := Nil;
  setlength(fAllIndex, length(fFiles));
  Names := TStringList.Create;
  Try
    Names.CaseSensitive := true;
    Names.UseLocale := false;
    Names.Sorted := true;
    For i := 0 To high(fAllFiles) Do Names.AddObject(fAllFiles[i].Filename, TObject(PtrInt(i)));
    For i := 0 To high(fFiles) Do Begin
      j := Names.IndexOf(fFiles[i].Filename);
      fAllIndex[i] := PtrInt(Names.Objects[j]);
    End;
  Finally
    Names.Free;
  End;
End;

Function TProjectCharts.LevelColor(aCC: Integer): TColor;
Begin
  result := CCToColor(fProject.CCColors, aCC);
End;

Function TProjectCharts.NoData(aWidth, aHeight: Single; Const aText: String
  ): TDrawing;
Begin
  If ShrinkToFit Then aHeight := min(aHeight, 40);
  result := TDrawing.Create(aWidth, aHeight);
  result.Text(aWidth / 2, aHeight / 2, aText, FontSize, ColorTextLight, daCenter);
End;

Procedure TProjectCharts.DrawLevelLegend(Const aDrawing: TDrawing; x, y: Single);
Var
  i: Integer;
  s: String;
Begin
  aDrawing.Text(x, y, 'CC', SmallFont, ColorTextLight);
  x := x + aDrawing.TextWidth('CC', SmallFont) + 8;
  For i := 0 To 3 Do Begin
    Case i Of
      0: s := format('1 - %d', [fProject.CCColors.LevelGood]);
      1: s := format('%d - %d', [fProject.CCColors.LevelGood + 1, fProject.CCColors.LevelModerate]);
      2: s := format('%d - %d', [fProject.CCColors.LevelModerate + 1, fProject.CCColors.LevelComplex]);
    Else s := format('> %d', [fProject.CCColors.LevelComplex]);
    End;
    aDrawing.Rect(x, y - 5, x + 10, y + 5, CCLevelToColor(fProject.CCColors, i), clNone, 1, 2);
    aDrawing.Text(x + 14, y, s, SmallFont, ColorTextLight);
    x := x + 14 + aDrawing.TextWidth(s, SmallFont) + 12;
  End;
End;

Function TProjectCharts.Lines(aWidth, aHeight: Single): TDrawing;
Var
  Code, Comment, Empty, Total: Int64;
  y, Step: Single;

  Procedure Bar(Const aCaption: String; aValue: Int64; aColor: TColor);
  Var
    w: Single;
  Begin
    result.Text(8, y, aCaption, FontSize);
    result.Text(aWidth - 8, y, format('%.0n  (%d%%)', [1.0 * aValue, round(100 * aValue / max(1, Total))]), FontSize, ColorText, daRight);
    w := (aWidth - 16) * min(1, aValue / max(1, Total));
    result.Rect(8, y + 12, aWidth - 8, y + 24, ColorGridLine, clNone, 1, 3);
    If w >= 1 Then result.Rect(8, y + 12, 8 + w, y + 24, aColor, clNone, 1, 3);
    y := y + Step;
  End;

Var
  i: Integer;
Begin
  Code := 0;
  Comment := 0;
  Empty := 0;
  Total := 0;
  For i := 0 To high(fFiles) Do Begin
    Code := Code + fFiles[i].FileInfo.NumberOfCodeLines;
    Comment := Comment + fFiles[i].FileInfo.NumberofCommentLines;
    Empty := Empty + fFiles[i].FileInfo.NumberOfEmptyLines;
    Total := Total + fFiles[i].FileInfo.NumberOfTotalLines;
  End;
  result := TDrawing.Create(aWidth, aHeight);
  y := 24;
  result.Text(8, y, format('%.0n', [1.0 * Total]), 26, ColorText, daLeft, true);
  result.Text(8 + result.TextWidth(format('%.0n', [1.0 * Total]), 26, true) + 8, y + 5, format('lines in %d files', [length(fFiles)]), FontSize, ColorTextLight);
  y := y + 42;
  Step := EnsureRange((aHeight - y - 14) / 3, 30, 46); // In der Übersicht ist wenig Platz
  Bar('Code', Code, ColorBar);
  Bar('Comment', Comment, ColorComment);
  Bar('Empty', Empty, clGray);
  result.Text(8, y - 4, 'Code and comment can share a line.', SmallFont, ColorTextLight);
End;

Function TProjectCharts.Complexity(aWidth, aHeight: Single): TDrawing;
Const
  Names: Array[0..3] Of String = ('little risk', 'moderate risk', 'high risk', 'very high risk');
Var
  Counts: Array[0..3] Of Integer;
  i, j, Total, m: Integer;
  w, x, h, Bottom: Single;
  s: String;
Begin
  For i := 0 To 3 Do Counts[i] := 0;
  Total := 0;
  For i := 0 To high(fFiles) Do Begin
    For j := 0 To high(fFiles[i].Methods) Do Begin
      inc(Counts[CCToLevel(fProject.CCColors, fFiles[i].Methods[j].CC)]);
      inc(Total);
    End;
  End;
  If Total = 0 Then exit(NoData(aWidth, aHeight, 'There are no methods.'));
  m := 1;
  For i := 0 To 3 Do m := max(m, Counts[i]);
  result := TDrawing.Create(aWidth, aHeight);
  Bottom := aHeight - 40;
  w := (aWidth - 16) / 4;
  For i := 0 To 3 Do Begin
    x := 8 + i * w;
    h := (Bottom - 42) * Counts[i] / m;
    If Counts[i] > 0 Then h := max(h, 2);
    If h > 0 Then result.Rect(x + w * 0.15, Bottom - h, x + w * 0.85, Bottom, CCLevelToColor(fProject.CCColors, i), clNone, 1, 2);
    s := format('%d', [Counts[i]]);
    result.Text(x + w / 2, Bottom - h - 24, s, 15, ColorText, daCenter, true);
    result.Text(x + w / 2, Bottom - h - 9, format('%0.1f%%', [100 * Counts[i] / Total]), SmallFont, ColorTextLight, daCenter);
    Case i Of
      0: s := format('CC 1 - %d', [fProject.CCColors.LevelGood]);
      1: s := format('CC %d - %d', [fProject.CCColors.LevelGood + 1, fProject.CCColors.LevelModerate]);
      2: s := format('CC %d - %d', [fProject.CCColors.LevelModerate + 1, fProject.CCColors.LevelComplex]);
    Else s := format('CC > %d', [fProject.CCColors.LevelComplex]);
    End;
    result.Text(x + w / 2, Bottom + 12, result.FitText(s, w, FontSize), FontSize, ColorText, daCenter);
    result.Text(x + w / 2, Bottom + 27, result.FitText(Names[i], w, SmallFont), SmallFont, ColorTextLight, daCenter);
    result.AddHotSpot(x, 0, x + w, aHeight, format('%d of %d methods: %s', [Counts[i], Total, CCLevelToString(fProject.CCColors, i)]));
  End;
  result.Line(8, Bottom, aWidth - 8, Bottom, ColorTextLight);
End;

Type

  TTreeNode = Record
    Caption: String;
    Value: Double; // Fläche
    Color: TColor;
    Hint: String;
    Filename: String;
    Line: Integer;
    IsGroup: Boolean;
    Children: TIntegerDynArray;
  End;

  (*
   * "Squarified Treemap": Teilt ein Rechteck so auf, dass die Flächen den Werten entsprechen und möglichst quadratisch sind
   *)
Procedure SplitArea(Const aValues: TDoubleDynArray; aArea: TDrawRect;
  Var aResult: Array Of TDrawRect);
Var
  i, First, Last: Integer;
  Total, Scale, Side, Sum, Best, Worst, x, y, Thick, Len: Double;

  Function Ratio(aFirst, aLast: Integer; aSum: Double): Double;
  Var
    k: Integer;
    a, b: Double;
  Begin
    result := 0;
    a := aSum / Side; // Dicke der Reihe
    For k := aFirst To aLast Do Begin
      b := aValues[k] * Scale / a;
      If b > 0 Then result := max(result, max(a / b, b / a));
    End;
  End;

Begin
  Total := 0;
  For i := 0 To high(aValues) Do Total := Total + aValues[i];
  If Total <= 0 Then exit;
  Scale := (aArea.Right - aArea.Left) * (aArea.Bottom - aArea.Top) / Total;
  First := 0;
  While First <= high(aValues) Do Begin
    Side := max(0.001, min(aArea.Right - aArea.Left, aArea.Bottom - aArea.Top));
    Last := First;
    Sum := aValues[First] * Scale;
    Best := Ratio(First, Last, max(1E-6, Sum));
    While Last < high(aValues) Do Begin
      Worst := Ratio(First, Last + 1, max(1E-6, Sum + aValues[Last + 1] * Scale));
      If Worst > Best Then break;
      inc(Last);
      Sum := Sum + aValues[Last] * Scale;
      Best := Worst;
    End;
    Thick := Sum / Side;
    x := aArea.Left;
    y := aArea.Top;
    For i := First To Last Do Begin
      Len := 0;
      If Thick > 0 Then Len := aValues[i] * Scale / Thick;
      If aArea.Right - aArea.Left >= aArea.Bottom - aArea.Top Then Begin // Reihe an der linken Seite
        aResult[i] := DrawRect(x, y, x + Thick, y + Len);
        y := y + Len;
      End
      Else Begin // Reihe an der oberen Seite
        aResult[i] := DrawRect(x, y, x + Len, y + Thick);
        x := x + Len;
      End;
    End;
    If aArea.Right - aArea.Left >= aArea.Bottom - aArea.Top Then Begin
      aArea.Left := aArea.Left + Thick;
    End
    Else Begin
      aArea.Top := aArea.Top + Thick;
    End;
    First := Last + 1;
  End;
End;

Function TProjectCharts.Treemap(aWidth, aHeight: Single): TDrawing;
Const
  HeaderHeight = 16;
Var
  Nodes: Array Of TTreeNode;
  NodeCount: Integer;
  Dirs: TStringList;
  Drawing: TDrawing;

  Function NewNode(aParent: Integer; Const aCaption: String; aValue: Double): Integer;
  Begin
    If NodeCount > high(Nodes) Then setlength(Nodes, max(256, 2 * NodeCount));
    result := NodeCount;
    inc(NodeCount);
    Nodes[result] := Default(TTreeNode);
    Nodes[result].Caption := aCaption;
    Nodes[result].Value := aValue;
    Nodes[result].Line := -1;
    Nodes[result].Color := ColorEmpty;
    If aParent <> -1 Then Begin
      setlength(Nodes[aParent].Children, length(Nodes[aParent].Children) + 1);
      Nodes[aParent].Children[high(Nodes[aParent].Children)] := result;
    End;
  End;

  Function DirNode(Const aDir: String): Integer;
  Var
    k, p: Integer;
    Parent, aName: String;
  Begin
    k := Dirs.IndexOf(aDir);
    If k <> -1 Then exit(PtrInt(Dirs.Objects[k]));
    Parent := ExtractFileDir(aDir);
    If Parent = aDir Then Parent := ''; // Anderes Laufwerk: über "D:\" gibt es nichts mehr
    p := DirNode(Parent); // '' gibt es immer
    aName := ExtractFileName(aDir);
    If aName = '' Then aName := aDir;
    result := NewNode(p, aName, 0);
    Nodes[result].IsGroup := true;
    Nodes[result].Color := $00EFEFEF;
    Nodes[result].Hint := aDir;
    Dirs.AddObject(aDir, TObject(PtrInt(result)));
  End;

  Function SumUp(aNode: Integer): Double;
  Var
    k: Integer;
  Begin
    If Nodes[aNode].IsGroup And (length(Nodes[aNode].Children) > 0) And (Nodes[aNode].Value = 0) Then Begin
      For k := 0 To high(Nodes[aNode].Children) Do Nodes[aNode].Value := Nodes[aNode].Value + SumUp(Nodes[aNode].Children[k]);
    End;
    result := Nodes[aNode].Value;
  End;

  Procedure SortChildren(aNode: Integer);
  Var
    Keys: TBars;
    k: Integer;
  Begin
    Keys := Nil;
    setlength(Keys, length(Nodes[aNode].Children));
    For k := 0 To high(Keys) Do Begin
      Keys[k].Value := Nodes[Nodes[aNode].Children[k]].Value;
      Keys[k].Line := Nodes[aNode].Children[k];
    End;
    SortBars(Keys, 0, high(Keys));
    For k := 0 To high(Keys) Do Nodes[aNode].Children[k] := Keys[k].Line;
  End;

  Procedure Draw(aNode: Integer; aArea: TDrawRect; aDepth: Integer);
  Var
    Values: TDoubleDynArray;
    Areas: Array Of TDrawRect;
    k: Integer;
    w, h: Single;
    s: String;
    Inner: TDrawRect;
    aHeader: Boolean;
  Begin
    w := aArea.Right - aArea.Left;
    h := aArea.Bottom - aArea.Top;
    If (w < 1) Or (h < 1) Then exit;
    With Nodes[aNode] Do Begin
      Drawing.Rect(aArea.Left, aArea.Top, aArea.Right, aArea.Bottom, Color, clWhite, 1);
      Drawing.AddHotSpot(aArea.Left, aArea.Top, aArea.Right, aArea.Bottom, Hint, Filename, Line);
      If (length(Children) = 0) Or (w < 14) Or (h < 14) Then Begin
        If (h > FontSize + 2) And (Caption <> '') Then Begin
          s := Drawing.FitText(Caption, w - 6, SmallFont);
          Drawing.Text((aArea.Left + aArea.Right) / 2, (aArea.Top + aArea.Bottom) / 2, s, SmallFont, ReadableTextColor(Color), daCenter);
        End;
        exit;
      End;
      Inner := DrawRect(aArea.Left + 2, aArea.Top + 2, aArea.Right - 2, aArea.Bottom - 2);
      aHeader := (Caption <> '') And (h > 2.5 * HeaderHeight) And (w > 40);
      If aHeader Then Begin
        s := Drawing.FitText(Caption, w - 8, SmallFont, true);
        If s <> '' Then Begin
          Drawing.Text(aArea.Left + 4, aArea.Top + 1 + HeaderHeight / 2, s, SmallFont, ReadableTextColor(Color), daLeft, true);
          Inner.Top := aArea.Top + HeaderHeight + 1;
        End;
      End;
      Values := Nil;
      Areas := Nil;
      setlength(Values, length(Children));
      setlength(Areas, length(Children));
      For k := 0 To high(Children) Do Values[k] := Nodes[Children[k]].Value;
      SplitArea(Values, Inner, Areas);
    End;
    For k := 0 To high(Areas) Do Draw(Nodes[aNode].Children[k], Areas[k], aDepth + 1);
  End;

Var
  i, j, n, m, Rest: Integer;
Begin
  Nodes := Nil;
  NodeCount := 0;
  Dirs := TStringList.Create;
  Try
    Dirs.CaseSensitive := true;
    Dirs.UseLocale := false;
    Dirs.Sorted := true;
    n := NewNode(-1, '', 0);
    Nodes[n].IsGroup := true;
    Nodes[n].Color := clWhite;
    Dirs.AddObject('', TObject(PtrInt(n)));
    For i := 0 To high(fFiles) Do Begin
      n := DirNode(ExtractFileDir(fFiles[i].Filename));
      n := NewNode(n, fFiles[i].UnitName, max(1, fFiles[i].FileInfo.NumberOfTotalLines));
      Nodes[n].Filename := fFiles[i].Filename;
      Nodes[n].Color := BlendColors(LevelColor(MaxCC(fFiles[i])), clWhite, 65);
      If length(fFiles[i].Methods) = 0 Then Nodes[n].Color := ColorGridLine;
      Nodes[n].Hint := format('%s' + LineEnding + '%d lines, %d methods, highest complexity: %d', [fFiles[i].Filename, fFiles[i].FileInfo.NumberOfTotalLines, length(fFiles[i].Methods), MaxCC(fFiles[i])]);
      Rest := fFiles[i].FileInfo.NumberOfTotalLines;
      For j := 0 To high(fFiles[i].Methods) Do Begin
        m := NewNode(n, fFiles[i].Methods[j].Name, MethodLines(fFiles[i], j));
        Rest := Rest - MethodLines(fFiles[i], j);
        Nodes[m].Filename := fFiles[i].Filename;
        Nodes[m].Line := fFiles[i].Methods[j].BeginLineInFile;
        Nodes[m].Color := LevelColor(fFiles[i].Methods[j].CC);
        Nodes[m].Hint := format('%s' + LineEnding + '%s' + LineEnding + '%d lines, complexity: %d', [MethodFullName(fFiles[i], j), fFiles[i].Filename, MethodLines(fFiles[i], j), fFiles[i].Methods[j].CC]);
      End;
      If (Rest > 0) And (length(fFiles[i].Methods) > 0) Then Begin
        m := NewNode(n, '', Rest);
        Nodes[m].Color := Nodes[n].Color;
        Nodes[m].Filename := fFiles[i].Filename;
        Nodes[m].Hint := format('%s' + LineEnding + '%d lines outside of methods', [fFiles[i].Filename, Rest]);
      End;
    End;
    SumUp(0);
    For i := 0 To NodeCount - 1 Do SortChildren(i);
    // Gemeinsame Oberordner kosten nur Platz
    n := 0;
    While (length(Nodes[n].Children) = 1) And Nodes[Nodes[n].Children[0]].IsGroup Do n := Nodes[n].Children[0];
    Nodes[n].Caption := '';
    Nodes[n].Color := clWhite;
    Nodes[n].Hint := '';
    Drawing := TDrawing.Create(aWidth, aHeight);
    result := Drawing;
    Draw(n, DrawRect(0, 0, aWidth, aHeight - 20), 0);
    DrawLevelLegend(Drawing, 4, aHeight - 9);
  Finally
    Dirs.Free;
  End;
End;

Function TProjectCharts.Methods(aWidth, aHeight: Single; aByLines: Boolean
  ): TDrawing;
Var
  Bars: TBars;
  i, j, n, cnt: Integer;
Begin
  Bars := Nil;
  cnt := 0;
  For i := 0 To high(fFiles) Do Begin
    For j := 0 To high(fFiles[i].Methods) Do Begin
      If aByLines Then Begin
        n := MethodLines(fFiles[i], j);
        If n <= fProject.ChartStatisticSettings.BoarderForLargestFunction Then Continue;
      End
      Else Begin
        n := fFiles[i].Methods[j].CC;
        If n <= fProject.ChartStatisticSettings.BoarderForMostComplexFunction Then Continue;
      End;
      If cnt > high(Bars) Then setlength(Bars, max(64, 2 * cnt));
      Bars[cnt].Caption := MethodFullName(fFiles[i], j);
      Bars[cnt].Value := n;
      Bars[cnt].ValueText := inttostr(n);
      Bars[cnt].Color := LevelColor(fFiles[i].Methods[j].CC);
      Bars[cnt].Filename := fFiles[i].Filename;
      Bars[cnt].Line := fFiles[i].Methods[j].BeginLineInFile;
      Bars[cnt].Hint := format('%s' + LineEnding + '%s' + LineEnding + '%d lines, complexity: %d (%d by "case")',
        [Bars[cnt].Caption, fFiles[i].Filename, MethodLines(fFiles[i], j), fFiles[i].Methods[j].CC, fFiles[i].Methods[j].CaseCC]);
      inc(cnt);
    End;
  End;
  If cnt = 0 Then exit(NoData(aWidth, aHeight, 'No method is above the limit.'));
  setlength(Bars, cnt);
  SortBars(Bars, 0, cnt - 1);
  If ShrinkToFit Then aHeight := min(aHeight, 30 + cnt * MaxBarHeight);
  result := TDrawing.Create(aWidth, aHeight);
  DrawBars(result, DrawRect(4, 4, aWidth - 4, aHeight - 22), Bars);
  DrawLevelLegend(result, 4, aHeight - 9);
End;

Function TProjectCharts.Files(aWidth, aHeight: Single; aByLines: Boolean
  ): TDrawing;
Var
  Bars: TBars;
  i, cnt: Integer;
Begin
  Bars := Nil;
  cnt := 0;
  setlength(Bars, length(fFiles));
  For i := 0 To high(fFiles) Do Begin
    If aByLines Then Begin
      If fFiles[i].FileInfo.NumberOfTotalLines <= fProject.ChartStatisticSettings.BoarderForLargestFiles Then Continue;
      Bars[cnt].Value := fFiles[i].FileInfo.NumberOfTotalLines;
      Bars[cnt].ValueText := format('%.0n', [Bars[cnt].Value]);
    End
    Else Begin
      If AverageCC(fFiles[i]) <= fProject.ChartStatisticSettings.BoarderForAverageMostComplexFiles Then Continue;
      Bars[cnt].Value := AverageCC(fFiles[i]);
      Bars[cnt].ValueText := format('%0.1f', [Bars[cnt].Value]);
    End;
    Bars[cnt].Caption := fFiles[i].UnitName;
    Bars[cnt].Color := LevelColor(MaxCC(fFiles[i]));
    Bars[cnt].Filename := fFiles[i].Filename;
    Bars[cnt].Line := -1;
    Bars[cnt].Hint := format('%s' + LineEnding + '%d lines, %d methods' + LineEnding + 'complexity: average %0.1f, highest %d',
      [fFiles[i].Filename, fFiles[i].FileInfo.NumberOfTotalLines, length(fFiles[i].Methods), AverageCC(fFiles[i]), MaxCC(fFiles[i])]);
    inc(cnt);
  End;
  If cnt = 0 Then exit(NoData(aWidth, aHeight, 'No file is above the limit.'));
  setlength(Bars, cnt);
  SortBars(Bars, 0, cnt - 1);
  If ShrinkToFit Then aHeight := min(aHeight, 30 + cnt * MaxBarHeight);
  result := TDrawing.Create(aWidth, aHeight);
  DrawBars(result, DrawRect(4, 4, aWidth - 4, aHeight - 22), Bars);
  DrawLevelLegend(result, 4, aHeight - 9);
End;

Function TProjectCharts.Scatter(aWidth, aHeight: Single): TDrawing;
Const
  Ticks: Array[0..14] Of Integer = (1, 2, 5, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000, 10000, 20000, 50000);
Var
  MaxLines, MaxC: Integer;
  Area: TDrawRect;

  // Logarithmisch, sonst drängen sich fast alle Methoden in der linken unteren Ecke
  Function PosX(aLines: Double): Single;
  Begin
    result := Area.Left + (Area.Right - Area.Left) * ln(aLines) / ln(MaxLines);
  End;

  Function PosY(aCC: Double): Single;
  Begin
    result := Area.Bottom - (Area.Bottom - Area.Top) * ln(max(1, aCC)) / ln(MaxC);
  End;

Var
  i, j, Level, cnt: Integer;
  x, y, r, LastX: Single;
  c: TColor;
Begin
  MaxLines := 10;
  MaxC := 10;
  cnt := 0;
  For i := 0 To high(fFiles) Do Begin
    For j := 0 To high(fFiles[i].Methods) Do Begin
      MaxLines := max(MaxLines, MethodLines(fFiles[i], j));
      MaxC := max(MaxC, fFiles[i].Methods[j].CC);
      inc(cnt);
    End;
  End;
  If cnt = 0 Then exit(NoData(aWidth, aHeight, 'There are no methods.'));
  MaxLines := round(MaxLines * 1.3);
  MaxC := round(MaxC * 1.3);
  result := TDrawing.Create(aWidth, aHeight);
  Area := DrawRect(44, 10, aWidth - 12, aHeight - 36);
  LastX := -100;
  For i := 0 To high(Ticks) Do Begin
    If Ticks[i] <= MaxLines Then Begin
      x := PosX(Ticks[i]);
      result.Line(x, Area.Top, x, Area.Bottom, ColorGridLine);
      If x - LastX > 26 Then Begin // Sonst überlappen sich die Zahlen
        result.Text(x, Area.Bottom + 10, inttostr(Ticks[i]), SmallFont, ColorTextLight, daCenter);
        LastX := x;
      End;
    End;
    If Ticks[i] <= MaxC Then Begin
      y := PosY(Ticks[i]);
      result.Line(Area.Left, y, Area.Right, y, ColorGridLine);
      result.Text(Area.Left - 6, y, inttostr(Ticks[i]), SmallFont, ColorTextLight, daRight);
    End;
  End;
  result.Text((Area.Left + Area.Right) / 2, aHeight - 9, 'Lines', SmallFont, ColorTextLight, daCenter);
  result.Text(8, (Area.Top + Area.Bottom) / 2, 'Complexity (CC)', SmallFont, ColorTextLight, daCenter, false, true);
  // Die Grenzen ab denen es ein Risiko ist
  If fProject.CCColors.LevelModerate < MaxC Then Begin
    result.Line(Area.Left, PosY(fProject.CCColors.LevelModerate), Area.Right, PosY(fProject.CCColors.LevelModerate), ColorTextLight, 1, true);
  End;
  If (fProject.RiskSettings.MethodLines < MaxLines) And (fProject.RiskSettings.MethodLines > 0) Then Begin
    result.Line(PosX(fProject.RiskSettings.MethodLines), Area.Top, PosX(fProject.RiskSettings.MethodLines), Area.Bottom, ColorTextLight, 1, true);
  End;
  r := 3;
  If cnt < 1000 Then r := 4;
  For Level := 0 To 3 Do Begin // Das Wichtige liegt oben
    For i := 0 To high(fFiles) Do Begin
      For j := 0 To high(fFiles[i].Methods) Do Begin
        If CCToLevel(fProject.CCColors, fFiles[i].Methods[j].CC) <> Level Then Continue;
        x := PosX(MethodLines(fFiles[i], j));
        y := PosY(fFiles[i].Methods[j].CC);
        c := CCLevelToColor(fProject.CCColors, Level);
        result.Ellipse(x, y, r, c, clWhite, 0.8);
        result.AddHotSpot(x - r - 1, y - r - 1, x + r + 1, y + r + 1, format('%s' + LineEnding + '%s' + LineEnding + '%d lines, complexity: %d',
          [MethodFullName(fFiles[i], j), fFiles[i].Filename, MethodLines(fFiles[i], j), fFiles[i].Methods[j].CC]), fFiles[i].Filename, fFiles[i].Methods[j].BeginLineInFile);
      End;
    End;
  End;
End;

Function TProjectCharts.Coupling(aWidth, aHeight: Single): TDrawing;
Var
  Bars: TBars;
  i, n, cnt, m, NumUses, NumUsedBy: Integer;
  w, h, x, y, Left, Right: Single;
Begin
  Bars := Nil;
  setlength(Bars, length(fFiles));
  cnt := 0;
  For i := 0 To high(fFiles) Do Begin
    n := length(fRelations.UsesList[fAllIndex[i]]) + length(fRelations.UsedByList[fAllIndex[i]]);
    If n = 0 Then Continue;
    Bars[cnt].Value := length(fRelations.UsedByList[fAllIndex[i]]) + n / 10000; // Sortiert nach "wird benutzt von"
    Bars[cnt].Line := i;
    inc(cnt);
  End;
  If cnt = 0 Then exit(NoData(aWidth, aHeight, 'No unit uses another one.'));
  setlength(Bars, cnt);
  SortBars(Bars, 0, cnt - 1);
  If ShrinkToFit Then aHeight := min(aHeight, 46 + cnt * MaxBarHeight);
  result := TDrawing.Create(aWidth, aHeight);
  m := 1;
  cnt := min(cnt, max(1, trunc((aHeight - 46) / MinBarHeight)));
  w := 0;
  For i := 0 To cnt - 1 Do Begin
    n := fAllIndex[Bars[i].Line];
    m := max(m, max(length(fRelations.UsesList[n]), length(fRelations.UsedByList[n])));
    w := max(w, result.TextWidth(fFiles[Bars[i].Line].UnitName, FontSize));
  End;
  w := min(w, aWidth * 0.35);
  Left := (aWidth - w) / 2 - 6; // Die Namen stehen in der Mitte
  Right := (aWidth + w) / 2 + 6;
  result.Text(Left, 10, 'used by', FontSize, ColorUsedBy, daRight, true);
  result.Text(Right, 10, 'uses', FontSize, ColorUses, daLeft, true);
  h := min(MaxBarHeight, (aHeight - 46) / cnt);
  For i := 0 To cnt - 1 Do Begin
    n := fAllIndex[Bars[i].Line];
    NumUses := length(fRelations.UsesList[n]);
    NumUsedBy := length(fRelations.UsedByList[n]);
    y := 22 + i * h;
    result.Text(aWidth / 2, y + h / 2, result.FitText(fFiles[Bars[i].Line].UnitName, w + 1, FontSize), FontSize, ColorText, daCenter);
    x := (Left - 34) * NumUsedBy / m;
    If NumUsedBy > 0 Then result.Rect(Left - x, y + h * 0.15, Left, y + h * 0.85, ColorUsedBy, clNone, 1, 2);
    result.Text(Left - x - 5, y + h / 2, inttostr(NumUsedBy), SmallFont, ColorTextLight, daRight);
    x := (aWidth - Right - 34) * NumUses / m;
    If NumUses > 0 Then result.Rect(Right, y + h * 0.15, Right + x, y + h * 0.85, ColorUses, clNone, 1, 2);
    result.Text(Right + x + 5, y + h / 2, inttostr(NumUses), SmallFont, ColorTextLight);
    result.AddHotSpot(0, y, aWidth, y + h, format('%s' + LineEnding + 'used by %d units, uses %d units of the project', [fFiles[Bars[i].Line].Filename, NumUsedBy, NumUses]), fFiles[Bars[i].Line].Filename);
  End;
  If cnt < length(Bars) Then Begin
    result.Text(aWidth / 2, aHeight - 10, format('.. and %d more', [length(Bars) - cnt]), SmallFont, ColorTextLight, daCenter);
  End;
End;

Function TProjectCharts.MatrixSize: Single;
Begin
  result := 180 + 14 * length(fFiles);
End;

Function TProjectCharts.Matrix(aWidth, aHeight: Single): TDrawing;
Var
  Order: TIntegerDynArray; // Zeile -> Index in fFiles
  Depth: TIntegerDynArray; // Index in fAllFiles -> Länge des längsten Weges nach unten
  State: Array Of Byte;

  (*
   * Units die nur andere benutzen stehen oben, die von allen benutzten unten.
   * Damit liegt ohne Zyklen alles rechts oberhalb der Diagonalen.
   *)
  Procedure CalcDepth(aNode: Integer);
  Var
    k, c: Integer;
  Begin
    State[aNode] := 1;
    For k := 0 To high(fRelations.UsesList[aNode]) Do Begin
      c := fRelations.UsesList[aNode][k];
      If State[c] = 0 Then CalcDepth(c);
      If State[c] = 2 Then Depth[aNode] := max(Depth[aNode], Depth[c] + 1);
    End;
    State[aNode] := 2;
  End;

Var
  Bars: TBars;
  RowOf: TIntegerDynArray; // Index in fAllFiles -> Zeile, -1 = nicht zu sehen
  i, j, n, c: Integer;
  w, Cell, x, y, fs, Left, Top: Single;
  Color: TColor;
  s: String;
  InCycle: Boolean;
Begin
  If length(fFiles) < 2 Then exit(NoData(aWidth, aHeight, 'The matrix needs at least two units.'));
  Depth := Nil;
  State := Nil;
  RowOf := Nil;
  Order := Nil;
  Bars := Nil;
  setlength(Depth, length(fAllFiles));
  setlength(State, length(fAllFiles));
  setlength(RowOf, length(fAllFiles));
  For i := 0 To high(fAllFiles) Do Begin
    Depth[i] := 0;
    State[i] := 0;
    RowOf[i] := -1;
  End;
  For i := 0 To high(fAllFiles) Do Begin
    If State[i] = 0 Then CalcDepth(i);
  End;
  setlength(Bars, length(fFiles));
  For i := 0 To high(fFiles) Do Begin
    Bars[i].Value := Depth[fAllIndex[i]] + 0.5 * i / length(fFiles); // Eindeutig, damit die Reihenfolge immer gleich ist
    Bars[i].Line := i;
  End;
  SortBars(Bars, 0, high(Bars));
  setlength(Order, length(fFiles));
  For i := 0 To high(Order) Do Begin
    Order[i] := Bars[i].Line;
    RowOf[fAllIndex[Order[i]]] := i;
  End;
  result := TDrawing.Create(aWidth, aHeight);
  w := 0;
  For i := 0 To high(fFiles) Do w := max(w, result.TextWidth(fFiles[i].UnitName, SmallFont));
  w := min(w + 8, min(aWidth, aHeight) * 0.3);
  Cell := min((aWidth - w - 8) / length(Order), (aHeight - w - 28) / length(Order));
  Cell := min(Cell, 24);
  fs := min(SmallFont, Cell * 0.85);
  Left := w;
  Top := w;
  n := length(Order);
  For i := 0 To n - 1 Do Begin
    // Nur so viele Namen wie lesbar sind
    If fs >= 5 Then Begin
      s := result.FitText(fFiles[Order[i]].UnitName, w - 8, fs);
      result.Text(Left - 5, Top + (i + 0.5) * Cell, s, fs, ColorText, daRight);
      result.Text(Left + (i + 0.5) * Cell, Top - 5, s, fs, ColorText, daLeft, false, true);
    End;
    result.Rect(Left + i * Cell, Top + i * Cell, Left + (i + 1) * Cell, Top + (i + 1) * Cell, ColorEmpty);
    result.AddHotSpot(0, Top + i * Cell, Left, Top + (i + 1) * Cell, fFiles[Order[i]].Filename, fFiles[Order[i]].Filename);
  End;
  If Cell >= 4 Then Begin
    For i := 0 To n Do Begin
      result.Line(Left, Top + i * Cell, Left + n * Cell, Top + i * Cell, ColorGridLine);
      result.Line(Left + i * Cell, Top, Left + i * Cell, Top + n * Cell, ColorGridLine);
    End;
  End;
  For i := 0 To n - 1 Do Begin
    c := fAllIndex[Order[i]];
    For j := 0 To high(fRelations.UsesList[c]) Do Begin
      If RowOf[fRelations.UsesList[c][j]] = -1 Then Continue;
      InCycle := (fRelations.CycleOf[c] <> -1) And (fRelations.CycleOf[c] = fRelations.CycleOf[fRelations.UsesList[c][j]]);
      Color := ColorUses;
      If InCycle Then Color := ColorCycle;
      x := Left + RowOf[fRelations.UsesList[c][j]] * Cell;
      y := Top + i * Cell;
      result.Rect(x + Cell * 0.12, y + Cell * 0.12, x + Cell * 0.88, y + Cell * 0.88, Color, clNone, 1, Cell * 0.15);
      s := format('%s uses %s', [fFiles[Order[i]].UnitName, fAllFiles[fRelations.UsesList[c][j]].UnitName]);
      If InCycle Then s := s + LineEnding + 'both are part of the same cycle';
      result.AddHotSpot(x, y, x + Cell, y + Cell, s, fFiles[Order[i]].Filename);
    End;
  End;
  y := Top + n * Cell + 16;
  result.Rect(Left, y - 5, Left + 10, y + 5, ColorUses, clNone, 1, 2);
  s := 'the unit of the row uses the unit of the column';
  result.Text(Left + 14, y, s, SmallFont, ColorTextLight);
  x := Left + 14 + result.TextWidth(s, SmallFont) + 14;
  result.Rect(x, y - 5, x + 10, y + 5, ColorCycle, clNone, 1, 2);
  result.Text(x + 14, y, 'part of a cycle', SmallFont, ColorTextLight);
End;

Function TProjectCharts.Chart(aKind: TChartKind; aWidth, aHeight: Single
  ): TDrawing;
Begin
  aWidth := max(aWidth, 200);
  aHeight := max(aHeight, 150);
  Case aKind Of
    ckLines: result := Lines(aWidth, aHeight);
    ckComplexity: result := Complexity(aWidth, aHeight);
    ckTreemap: result := Treemap(aWidth, aHeight);
    ckComplexMethods: result := Methods(aWidth, aHeight, false);
    ckLargeMethods: result := Methods(aWidth, aHeight, true);
    ckScatter: result := Scatter(aWidth, aHeight);
    ckComplexFiles: result := Files(aWidth, aHeight, false);
    ckLargeFiles: result := Files(aWidth, aHeight, true);
    ckCoupling: result := Coupling(aWidth, aHeight);
    ckMatrix: result := Matrix(aWidth, aHeight);
  End;
End;

Function TProjectCharts.Info(aKind: TChartKind): String;
Begin
  Case aKind Of
    ckLines: result := '';
    ckComplexity: result := 'Number of methods per level';
    ckTreemap: result := 'Area = lines, color = complexity';
    ckComplexMethods: result := format('Complexity greater than %d', [fProject.ChartStatisticSettings.BoarderForMostComplexFunction]);
    ckLargeMethods: result := format('More than %d lines', [fProject.ChartStatisticSettings.BoarderForLargestFunction]);
    ckScatter: result := 'Dot = method, top right = large and complex';
    ckComplexFiles: result := format('Average complexity > %d, color = worst method', [fProject.ChartStatisticSettings.BoarderForAverageMostComplexFiles]);
    ckLargeFiles: result := format('More than %d lines, color = worst method', [fProject.ChartStatisticSettings.BoarderForLargestFiles]);
    ckCoupling: result := 'Many users = changes affect many units';
    ckMatrix: result := 'Below the diagonal = against the order of the layers';
  End;
End;

End.
