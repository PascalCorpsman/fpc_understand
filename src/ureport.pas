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
Unit ureport;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Types, ufpc_understand, udrawing;

Type

  TReportData = Record
    Files: TProjectFilesInfo;
    Project: TProject;
    Graph: TDrawing; // Der Abhängigkeitsgraph so wie ihn der User angeordnet hat, darf Nil sein
    ProgramVersion: String;
    MissingFiles: Integer; // Dateien die zum Projekt gehören, aber nicht gefunden wurden
    FailedFiles: Integer; // Dateien die nicht gelesen werden konnten
  End;

  TPosterSettings = Record
    A3: Boolean; // Sonst A4
    Zoom: Integer; // In %, bei 100 ist die Schrift so groß wie in einem normalen Text
  End;

  TPosterLayout = Record
    Columns, Rows: Integer;
    Landscape: Boolean;
  End;

  (*
   * Erstellt einen Bericht über das ganze Projekt, die Endung bestimmt das Format:
   *   .md  = Markdown, die Grafiken liegen als SVG im Ordner "<Name>_files" daneben
   *   sonst PDF/A-2b
   *
   * aComplete = false, dann ohne die Details zu jeder Unit
   *)
Procedure CreateReport(Const aFilename: String; Const aData: TReportData; aComplete: Boolean);

(*
 * Verteilt eine Zeichnung zum Zusammenkleben auf mehrere Blätter (als PDF)
 *)
Procedure CreatePoster(Const aFilename: String; Const aDrawing: TDrawing; Const aTitle, aProgramVersion: String; Const aSettings: TPosterSettings);

(*
 * Wie viele Blätter braucht das Poster
 *)
Function CalcPosterLayout(Const aDrawing: TDrawing; Const aSettings: TPosterSettings): TPosterLayout;

Implementation

Uses Math, Graphics, LazUTF8, LazFileUtils, uprojectrisks, uprojectcharts, uclasstree, ucallgraph, updf, ugraphview;

Type

  TTableRow = Record
    Cells: TStringArray;
    Color: TColor; // Farbfeld vor der 1. Spalte, clNone = keins
    Target: String; // Ziel auf das die Spalte LinkColumn verweist, '' = keins
  End;

  { TReportTable }

  TReportTable = Class
  public
    Captions: TStringArray;
    RightAlign: Array Of Boolean;
    Rows: Array Of TTableRow;
    RowCount: Integer;
    LinkColumn: Integer;
    Constructor Create(Const aCaptions: Array Of String); // Beginnt eine Überschrift mit '>' ist die Spalte Rechtsbündig
    Procedure AddRow(Const aCells: Array Of String; aColor: TColor = clNone; Const aTarget: String = '');
  End;

  { TReportWriter }

  TReportWriter = Class
  public
    Procedure Cover(Const aTitle, aSubTitle: String; Const aFacts: TReportTable); virtual; abstract;
    Procedure Heading(aLevel: Integer; Const aText: String; Const aTarget: String = ''); virtual; abstract; // aLevel = 1..3
    Procedure Paragraph(Const aText: String; aLight: Boolean = false); virtual; abstract;
    Procedure Table(Const aTable: TReportTable); virtual; abstract; // Gibt aTable frei
    Procedure Drawing(Const aDrawing: TDrawing; Const aCaption: String; aFree: Boolean = true); virtual; abstract;
    Procedure Finish; virtual; abstract; // Speichert den Bericht
  End;

  { TMarkdownWriter }

  TMarkdownWriter = Class(TReportWriter)
  private
    fFilename: String;
    fText: TStringList;
    fImageCount: Integer;
    Function Escape(Const aText: String): String;
  public
    Constructor Create(Const aFilename: String);
    Destructor Destroy; override;
    Procedure Cover(Const aTitle, aSubTitle: String; Const aFacts: TReportTable); override;
    Procedure Heading(aLevel: Integer; Const aText: String; Const aTarget: String = ''); override;
    Procedure Paragraph(Const aText: String; aLight: Boolean = false); override;
    Procedure Table(Const aTable: TReportTable); override;
    Procedure Drawing(Const aDrawing: TDrawing; Const aCaption: String; aFree: Boolean = true); override;
    Procedure Finish; override;
  End;

  { TPDFReportWriter }

  TPDFReportWriter = Class(TReportWriter)
  private
    fPDF: TPDFWriter;
    fFilename: String;
    fTitle: String;
    y: Single; // Ab hier ist auf der aktuellen Seite noch Platz
    fHeadings: Array Of Record
      Level: Integer;
      Caption, Target: String;
    End;
    fPageIsFull: Boolean; // Auf einer übergroßen Seite steht nur die Grafik
    fPending: Record // Eine Überschrift die noch nicht gezeichnet wurde, sie soll auf der selben Seite stehen wie das was danach kommt
      Level: Integer; // 0 = keine
      Caption, Target: String;
    End;
    Function PendingHeight: Single;
    Procedure DrawPending;
    Procedure NewPage;
    Procedure Need(aHeight: Single); // Neue Seite wenn nicht mehr genug Platz ist
    Function Wrap(Const aText: String; aWidth, aSize: Single; aBold: Boolean = false): TStringArray;
    Procedure AddTableOfContents;
  public
    Constructor Create(Const aFilename, aCreator: String);
    Destructor Destroy; override;
    Procedure Cover(Const aTitle, aSubTitle: String; Const aFacts: TReportTable); override;
    Procedure Heading(aLevel: Integer; Const aText: String; Const aTarget: String = ''); override;
    Procedure Paragraph(Const aText: String; aLight: Boolean = false); override;
    Procedure Table(Const aTable: TReportTable); override;
    Procedure Drawing(Const aDrawing: TDrawing; Const aCaption: String; aFree: Boolean = true); override;
    Procedure Finish; override;
  End;

Const
  A4Width = 210 * PDFPointsPerMM;
  A4Height = 297 * PDFPointsPerMM;
  MarginX = 20 * PDFPointsPerMM;
  MarginTop = 20 * PDFPointsPerMM;
  MarginBottom = 22 * PDFPointsPerMM;
  PointsPerPixel = 0.75; // Eine 12 Pixel Schrift ist dann 9 Punkte groß
  MinScale = 0.42; // Noch kleiner kann man die Texte einer Grafik nicht mehr lesen
  ColorHeading = TColor($00703C14);
  ColorTableHead = TColor($00F0E8E0);

  PosterMargin = 10 * PDFPointsPerMM; // Den Rand kann kaum ein Drucker bedrucken
  PosterOverlap = 10 * PDFPointsPerMM;

  ChartWidth = 640;

  { TReportTable }

Constructor TReportTable.Create(Const aCaptions: Array Of String);
Var
  i: Integer;
Begin
  Inherited Create;
  setlength(Captions, length(aCaptions));
  setlength(RightAlign, length(aCaptions));
  For i := 0 To high(aCaptions) Do Begin
    Captions[i] := aCaptions[i];
    RightAlign[i] := copy(aCaptions[i], 1, 1) = '>';
    If RightAlign[i] Then delete(Captions[i], 1, 1);
  End;
  Rows := Nil;
  RowCount := 0;
  LinkColumn := 0;
End;

Procedure TReportTable.AddRow(Const aCells: Array Of String; aColor: TColor;
  Const aTarget: String);
Var
  i: Integer;
Begin
  If RowCount > high(Rows) Then setlength(Rows, max(16, 2 * RowCount));
  setlength(Rows[RowCount].Cells, length(Captions));
  For i := 0 To high(aCells) Do Rows[RowCount].Cells[i] := aCells[i];
  Rows[RowCount].Color := aColor;
  Rows[RowCount].Target := aTarget;
  inc(RowCount);
End;

{ TMarkdownWriter }

Constructor TMarkdownWriter.Create(Const aFilename: String);
Begin
  Inherited Create;
  fFilename := aFilename;
  fText := TStringList.Create;
  fText.LineBreak := #10;
  fImageCount := 0;
End;

Destructor TMarkdownWriter.Destroy;
Begin
  fText.Free;
  Inherited Destroy;
End;

Function TMarkdownWriter.Escape(Const aText: String): String;
Var
  s: String;
  i: Integer;
Begin
  s := StringReplace(aText, #13#10, #10, [rfReplaceAll]);
  result := '';
  For i := 1 To length(s) Do Begin
    Case s[i] Of
      '\', '|', '*', '_', '`', '[', ']', '#': result := result + '\' + s[i];
      '<': result := result + '&lt;';
      '>': result := result + '&gt;';
      '&': result := result + '&amp;';
      #10, #13: result := result + '<br>';
    Else result := result + s[i];
    End;
  End;
  result := CleanText(result);
End;

Procedure TMarkdownWriter.Cover(Const aTitle, aSubTitle: String;
  Const aFacts: TReportTable);
Begin
  fText.Add('# ' + Escape(aTitle));
  fText.Add('');
  fText.Add(Escape(aSubTitle));
  fText.Add('');
  Table(aFacts);
End;

Procedure TMarkdownWriter.Heading(aLevel: Integer; Const aText: String;
  Const aTarget: String);
Begin
  If aTarget <> '' Then Begin
    fText.Add('<a id="' + aTarget + '"></a>');
    fText.Add('');
  End;
  fText.Add(StringOfChar('#', aLevel + 1) + ' ' + Escape(aText));
  fText.Add('');
End;

Procedure TMarkdownWriter.Paragraph(Const aText: String; aLight: Boolean);
Begin
  fText.Add(Escape(aText));
  fText.Add('');
End;

Procedure TMarkdownWriter.Table(Const aTable: TReportTable);
Var
  i, j: Integer;
  s, t, c: String;
Begin
  Try
    s := '|';
    t := '|';
    For i := 0 To high(aTable.Captions) Do Begin
      s := s + ' ' + Escape(aTable.Captions[i]) + ' |';
      If aTable.RightAlign[i] Then t := t + ' ---: |'
      Else t := t + ' --- |';
    End;
    fText.Add(s);
    fText.Add(t);
    For i := 0 To aTable.RowCount - 1 Do Begin
      s := '|';
      For j := 0 To high(aTable.Rows[i].Cells) Do Begin
        c := Escape(aTable.Rows[i].Cells[j]);
        // Die Einrückung eines Baumes soll erhalten bleiben
        t := '';
        While copy(c, 1, 1) = ' ' Do Begin
          delete(c, 1, 1);
          t := t + '&nbsp;';
        End;
        If (j = aTable.LinkColumn) And (aTable.Rows[i].Target <> '') And (c <> '') Then c := '[' + c + '](#' + aTable.Rows[i].Target + ')';
        s := s + ' ' + t + c + ' |';
      End;
      fText.Add(s);
    End;
    fText.Add('');
  Finally
    aTable.Free;
  End;
End;

Procedure TMarkdownWriter.Drawing(Const aDrawing: TDrawing;
  Const aCaption: String; aFree: Boolean);

  Function URL(Const aText: String): String; // Nur was im Verweis eine eigene Bedeutung hat
  Var
    c: Char;
  Begin
    result := '';
    For c In aText Do Begin
      If c In ['%', '#', '?', '<', '>', '\'] Then result := result + '%' + IntToHex(ord(c), 2)
      Else result := result + c;
    End;
  End;

Var
  Folder, aName: String;
Begin
  Try
    Folder := ExtractFileNameOnly(fFilename) + '_files';
    If Not ForceDirectoriesUTF8(ExtractFilePath(fFilename) + Folder) Then Raise Exception.Create('Could not create the folder: ' + Folder);
    inc(fImageCount);
    aName := format('image%.2d.svg', [fImageCount]);
    aDrawing.SaveToSVG(ExtractFilePath(fFilename) + Folder + PathDelim + aName);
    fText.Add('![' + Escape(aCaption) + '](<' + URL(Folder) + '/' + aName + '>)');
    fText.Add('');
    fText.Add('*' + Escape(aCaption) + '*');
    fText.Add('');
  Finally
    If aFree Then aDrawing.Free;
  End;
End;

Procedure TMarkdownWriter.Finish;
Var
  s: String;
Begin
  fText.SaveToFile(fFilename);
  // Was ein früherer, längerer Bericht an Bildern übrig gelassen hat
  Repeat
    inc(fImageCount);
    s := ExtractFilePath(fFilename) + ExtractFileNameOnly(fFilename) + '_files' + PathDelim + format('image%.2d.svg', [fImageCount]);
  Until Not (FileExistsUTF8(s) And DeleteFileUTF8(s));
End;

Function Shorten(aPDF: TPDFWriter; Const aText: String; aWidth, aSize: Single; aBold: Boolean): String;
Begin
  result := aText;
  If UTF8Length(result) > 500 Then result := UTF8Copy(result, 1, 500) + '..';
  While (aPDF.TextWidth(result, aSize, aBold) > aWidth) And (UTF8Length(result) > 3) Do Begin
    result := UTF8Copy(result, 1, UTF8Length(result) - 3) + '..';
  End;
End;

{ TPDFReportWriter }

Constructor TPDFReportWriter.Create(Const aFilename, aCreator: String);
Begin
  Inherited Create;
  fFilename := aFilename;
  fHeadings := Nil;
  fPageIsFull := false;
  fPending.Level := 0;
  fPDF := TPDFWriter.Create;
  fPDF.Creator := aCreator;
End;

Destructor TPDFReportWriter.Destroy;
Begin
  fPDF.Free;
  Inherited Destroy;
End;

Procedure TPDFReportWriter.NewPage;
Begin
  fPDF.AddPage(A4Width, A4Height);
  y := MarginTop;
  fPageIsFull := false;
End;

Procedure TPDFReportWriter.Need(aHeight: Single);
Begin
  If fPageIsFull Or ((y + aHeight > A4Height - MarginBottom) And (y > MarginTop)) Then NewPage;
End;

Function TPDFReportWriter.Wrap(Const aText: String; aWidth, aSize: Single;
  aBold: Boolean): TStringArray;

  Procedure AddLine(Const s: String);
  Begin
    setlength(result, length(result) + 1);
    result[high(result)] := s;
  End;

Var
  Parts: TStringList;
  i, n, j, k, m: Integer;
  Row, aWord, Rest: String;
Begin
  result := Nil;
  Parts := TStringList.Create;
  Try
    Parts.Text := aText;
    If Parts.Count = 0 Then AddLine('');
    For i := 0 To Parts.Count - 1 Do Begin
      Rest := Parts[i];
      If fPDF.TextWidth(Rest, aSize, aBold) <= aWidth Then Begin
        AddLine(Rest);
        Continue;
      End;
      Row := '';
      While Rest <> '' Do Begin
        n := 1;
        // Nach einem Punkt oder Ordner darf auch getrennt werden: TForm1.Button1Click
        While (n < length(Rest)) And (Rest[n] <> ' ') And Not ((n > 1) And (Rest[n] In ['.', '/', '\']) And (Rest[n + 1] In ['A'..'Z', 'a'..'z'])) Do inc(n);
        aWord := copy(Rest, 1, n); // Inklusive dem Leerzeichen
        delete(Rest, 1, n);
        If fPDF.TextWidth(Row + TrimRight(aWord), aSize, aBold) > aWidth Then Begin
          If trim(Row) <> '' Then AddLine(TrimRight(Row));
          Row := '';
          // Zu lange Wörter (Dateinamen) hart umbrechen
          While (fPDF.TextWidth(TrimRight(aWord), aSize, aBold) > aWidth) And (UTF8Length(aWord) > 1) Do Begin
            j := 1; // So viele Zeichen passen, mindestens eines
            k := UTF8Length(aWord) - 1;
            While j < k Do Begin
              m := (j + k + 1) Div 2;
              If fPDF.TextWidth(UTF8Copy(aWord, 1, m), aSize, aBold) > aWidth Then k := m - 1
              Else j := m;
            End;
            AddLine(UTF8Copy(aWord, 1, j));
            UTF8Delete(aWord, 1, j);
          End;
        End;
        Row := Row + aWord;
      End;
      If trim(Row) <> '' Then AddLine(TrimRight(Row));
    End;
  Finally
    Parts.Free;
  End;
End;

Procedure TPDFReportWriter.Cover(Const aTitle, aSubTitle: String;
  Const aFacts: TReportTable);
Var
  i: Integer;
  Rows: TStringArray;
Begin
  fTitle := aTitle;
  fPDF.Title := aTitle + ' - ' + aSubTitle;
  NewPage;
  fPDF.FillRect(0, 0, A4Width, 12, ColorHeading);
  y := 200;
  Rows := Wrap(aTitle, A4Width - 2 * MarginX, 30, true);
  For i := 0 To min(high(Rows), 7) Do Begin
    fPDF.Text(MarginX, y, Rows[i], 30, true, ColorHeading);
    y := y + 36;
  End;
  fPDF.Text(MarginX, y, aSubTitle, 15, false, ColorTextLight);
  y := y + 50;
  Table(aFacts);
  fPageIsFull := true;
End;

Const
  HeadingSizes: Array[1..3] Of Single = (19, 13, 10.5);

Procedure TPDFReportWriter.Heading(aLevel: Integer; Const aText: String;
  Const aTarget: String);
Begin
  If fPending.Level <> 0 Then Begin
    Need(PendingHeight + HeadingSizes[aLevel] * 2);
    DrawPending;
  End;
  If (aLevel = 1) And ((y > MarginTop) Or fPageIsFull) Then NewPage;
  fPending.Level := aLevel;
  fPending.Caption := aText;
  fPending.Target := aTarget;
  If fPending.Target = '' Then fPending.Target := format('section%d', [length(fHeadings)]);
  If aLevel <= 2 Then Begin
    setlength(fHeadings, length(fHeadings) + 1);
    fHeadings[high(fHeadings)].Level := aLevel;
    fHeadings[high(fHeadings)].Caption := aText;
    fHeadings[high(fHeadings)].Target := fPending.Target;
    fPDF.AddBookmark(aLevel - 1, aText, fPending.Target);
  End;
End;

Function TPDFReportWriter.PendingHeight: Single;
Begin
  result := 0;
  If fPending.Level = 0 Then exit;
  result := 16 + HeadingSizes[fPending.Level] * 1.3 * length(Wrap(fPending.Caption, A4Width - 2 * MarginX, HeadingSizes[fPending.Level], true));
End;

Procedure TPDFReportWriter.DrawPending;
Var
  i: Integer;
  Rows: TStringArray;
  aSize: Single;
Begin
  If fPending.Level = 0 Then exit;
  aSize := HeadingSizes[fPending.Level];
  If y > MarginTop Then y := y + 10;
  fPDF.AddTarget(fPending.Target, y - 6);
  Rows := Wrap(fPending.Caption, A4Width - 2 * MarginX, aSize, true);
  For i := 0 To high(Rows) Do Begin
    y := y + aSize;
    fPDF.Text(MarginX, y, Rows[i], aSize, true, ColorHeading);
    y := y + aSize * 0.3;
  End;
  y := y + 6;
  fPending.Level := 0;
End;

Procedure TPDFReportWriter.Paragraph(Const aText: String; aLight: Boolean);
Const
  aSize = 9.5;
Var
  i: Integer;
  Rows: TStringArray;
  c: TColor;
Begin
  c := ColorText;
  If aLight Then c := ColorTextLight;
  Rows := Wrap(aText, A4Width - 2 * MarginX, aSize);
  Need(PendingHeight + min(2, length(Rows)) * aSize * 1.4);
  DrawPending;
  For i := 0 To high(Rows) Do Begin
    Need(aSize * 1.4);
    fPDF.Text(MarginX, y + aSize, Rows[i], aSize, false, c);
    y := y + aSize * 1.4;
  End;
  y := y + 6;
End;

Procedure TPDFReportWriter.Table(Const aTable: TReportTable);
Const
  aSize = 8.5;
  LineHeight = 11;
  PadX = 4;
  PadY = 3;
  ColorBox = 11; // Platz für das Farbfeld
Var
  Widths: Array Of Single;
  aBox: Single;

  Function CellWidth(Const aText: String): Single; // Die breiteste Zeile
  Var
    s: String;
  Begin
    If pos(#10, aText) = 0 Then exit(fPDF.TextWidth(aText, aSize));
    result := 0;
    For s In aText.Split([#10]) Do result := max(result, fPDF.TextWidth(TrimRight(s), aSize));
  End;

  Procedure CalcWidths;
  Var
    i, j: Integer;
    Sum, Avail, Limit, LongSum: Single;
  Begin
    setlength(Widths, length(aTable.Captions));
    aBox := 0;
    For i := 0 To aTable.RowCount - 1 Do Begin
      If aTable.Rows[i].Color <> clNone Then aBox := ColorBox;
    End;
    Sum := 0;
    For j := 0 To high(Widths) Do Begin
      Widths[j] := fPDF.TextWidth(aTable.Captions[j], aSize, true);
      For i := 0 To aTable.RowCount - 1 Do Widths[j] := max(Widths[j], CellWidth(aTable.Rows[i].Cells[j]));
      If j = 0 Then Widths[j] := Widths[j] + aBox;
      Widths[j] := Widths[j] + 2 * PadX + 1;
      Sum := Sum + Widths[j];
    End;
    Avail := A4Width - 2 * MarginX;
    If Sum <= Avail Then exit;
    // Schmale Spalten bleiben, die anderen teilen sich den Rest
    Limit := Avail / length(Widths);
    LongSum := 0;
    For j := 0 To high(Widths) Do Begin
      Widths[j] := min(Widths[j], 3 * (A4Width - 2 * MarginX)); // Ein einzelner Roman soll die anderen nicht erdrücken
      If Widths[j] <= Limit Then Avail := Avail - Widths[j]
      Else LongSum := LongSum + sqrt(Widths[j]); // Sonst bekommt eine sehr lange Spalte den ganzen Platz
    End;
    For j := 0 To high(Widths) Do Begin
      If Widths[j] > Limit Then Widths[j] := Avail * sqrt(Widths[j]) / LongSum;
    End;
  End;

  Procedure DrawHead;
  Var
    j: Integer;
    x, w: Single;
    Sum: Single;
  Begin
    Sum := 0;
    For j := 0 To high(Widths) Do Sum := Sum + Widths[j];
    fPDF.FillRect(MarginX, y, MarginX + Sum, y + LineHeight + 2 * PadY, ColorTableHead);
    x := MarginX;
    For j := 0 To high(Widths) Do Begin
      w := 0;
      If aTable.RightAlign[j] Then w := Widths[j] - 2 * PadX - fPDF.TextWidth(aTable.Captions[j], aSize, true);
      fPDF.Text(x + PadX + w, y + PadY + aSize, aTable.Captions[j], aSize, true, ColorText);
      x := x + Widths[j];
    End;
    y := y + LineHeight + 2 * PadY;
  End;

Var
  i, j, k, n, First, Lines: Integer;
  Cells: Array Of TStringArray;
  x, w, Sum: Single;
  c: TColor;
Begin
  Try
    Widths := Nil;
    Cells := Nil;
    CalcWidths;
    Sum := 0;
    For j := 0 To high(Widths) Do Sum := Sum + Widths[j];
    setlength(Cells, length(Widths));
    Need(PendingHeight + (min(aTable.RowCount, 8) + 1) * (LineHeight + 2 * PadY)); // Kleine Tabellen nicht trennen
    DrawPending;
    DrawHead;
    For i := 0 To aTable.RowCount - 1 Do Begin
      Lines := 1;
      For j := 0 To high(Cells) Do Begin
        w := Widths[j] - 2 * PadX;
        If j = 0 Then w := w - aBox;
        Cells[j] := Wrap(aTable.Rows[i].Cells[j], w, aSize);
        Lines := max(Lines, length(Cells[j]));
      End;
      First := 0;
      While First < Lines Do Begin
        n := trunc((A4Height - MarginBottom - y - 2 * PadY) / LineHeight); // So viele Zeilen passen noch
        // Umgebrochen wird eine Tabellenzeile nur, wenn sie alleine schon (fast) eine Seite braucht
        If (n < 1) Or ((n < Lines - First) And (Lines < 40)) Then Begin
          NewPage;
          DrawHead;
          Continue;
        End;
        n := min(n, Lines - First);
        x := MarginX;
        For j := 0 To high(Cells) Do Begin
          c := ColorText;
          If (j = 0) And (aBox > 0) Then Begin
            If (aTable.Rows[i].Color <> clNone) And (First = 0) Then fPDF.FillRect(x + PadX, y + PadY + 2, x + PadX + 7, y + PadY + 9, aTable.Rows[i].Color);
            x := x + aBox;
          End;
          If (j = aTable.LinkColumn) And (aTable.Rows[i].Target <> '') Then Begin
            c := ColorUses;
            fPDF.AddLink(x, y, MarginX + Sum, y + n * LineHeight + 2 * PadY, aTable.Rows[i].Target);
          End;
          For k := First To min(First + n - 1, high(Cells[j])) Do Begin
            w := 0;
            If aTable.RightAlign[j] Then w := Widths[j] - 2 * PadX - fPDF.TextWidth(Cells[j][k], aSize);
            fPDF.Text(x + PadX + w, y + PadY + (k - First) * LineHeight + aSize, Cells[j][k], aSize, false, c);
          End;
          x := x + Widths[j];
          If (j = 0) And (aBox > 0) Then x := x - aBox;
        End;
        y := y + n * LineHeight + 2 * PadY;
        First := First + n;
        fPDF.Line(MarginX, y, MarginX + Sum, y, ColorGridLine);
      End;
    End;
    y := y + 10;
  Finally
    aTable.Free;
  End;
End;

Procedure TPDFReportWriter.Drawing(Const aDrawing: TDrawing;
  Const aCaption: String; aFree: Boolean);
Const
  CaptionHeight = 20;
Var
  s, w, h, Head: Single;
Begin
  Try
    w := A4Width - 2 * MarginX;
    Head := PendingHeight;
    h := A4Height - MarginTop - MarginBottom - CaptionHeight - Head;
    s := min(PointsPerPixel, min(w / aDrawing.Width, h / aDrawing.Height));
    If s >= MinScale Then Begin
      // Passt in den normalen Text
      If fPageIsFull Then NewPage;
      h := A4Height - MarginBottom - CaptionHeight - Head - y;
      If h < aDrawing.Height * s Then Begin
        // Ein wenig kleiner ist besser als eine halbleere Seite
        If h / aDrawing.Height >= max(MinScale, s * 0.8) Then s := h / aDrawing.Height
        Else If y > MarginTop Then NewPage;
      End;
      DrawPending;
      fPDF.Draw(aDrawing, MarginX + (w - aDrawing.Width * s) / 2, y, s);
      y := y + aDrawing.Height * s + 4;
      fPDF.Text(MarginX, y + 8.5, aCaption, 8.5, false, ColorTextLight);
      y := y + CaptionHeight;
      exit;
    End;
    // Quer ?
    h := MarginTop + MarginBottom + CaptionHeight + Head; // Alles außer der Grafik
    s := min(PointsPerPixel, min((A4Height - 2 * MarginX) / aDrawing.Width, (A4Width - h) / aDrawing.Height));
    If s >= MinScale Then Begin
      fPDF.AddPage(A4Height, A4Width);
    End
    Else Begin
      // Eine Seite die groß genug ist, am Bildschirm kann man hinein zoomen und nach den Texten suchen
      s := min(PointsPerPixel, min((PDFMaxPageSize - 2 * MarginX) / aDrawing.Width, (PDFMaxPageSize - h) / aDrawing.Height));
      fPDF.AddPage(max(A4Width, aDrawing.Width * s + 2 * MarginX), max(A4Width, aDrawing.Height * s + h));
    End;
    y := MarginTop;
    DrawPending;
    fPDF.Text(MarginX, y + 8.5, aCaption, 8.5, false, ColorTextLight);
    fPDF.Draw(aDrawing, MarginX, y + CaptionHeight, s);
    fPageIsFull := true;
  Finally
    If aFree Then aDrawing.Free;
  End;
End;

Procedure TPDFReportWriter.AddTableOfContents;
Const
  RowHeight = 15;
  MaxEntries = 90;
Var
  i, n, Levels, PerPage, aPages, aPage: Integer;
  s, aCaption: String;
  x, w: Single;
  b: Boolean;
Begin
  Levels := 2;
  If length(fHeadings) > MaxEntries Then Levels := 1;
  n := 0;
  For i := 0 To high(fHeadings) Do Begin
    If fHeadings[i].Level <= Levels Then inc(n);
  End;
  PerPage := trunc((A4Height - MarginTop - MarginBottom - 40) / RowHeight);
  aPages := (n + PerPage - 1) Div PerPage;
  // Erst alle Seiten einfügen, sonst stimmen die Seitenzahlen nicht
  For i := 1 To aPages Do fPDF.AddPage(A4Width, A4Height, i);
  n := 0;
  For i := 0 To high(fHeadings) Do Begin
    If fHeadings[i].Level > Levels Then Continue;
    If n Mod PerPage = 0 Then Begin
      fPDF.SelectPage(fPDF.Pages[1 + n Div PerPage]);
      fPDF.Text(MarginX, MarginTop + 19, 'Contents', 19, true, ColorHeading);
      y := MarginTop + 40;
    End;
    b := fHeadings[i].Level = 1;
    x := MarginX + (fHeadings[i].Level - 1) * 14;
    aPage := fPDF.PageOfTarget(fHeadings[i].Target) + 1;
    s := inttostr(aPage);
    w := fPDF.TextWidth(s, 9.5, b);
    fPDF.Text(A4Width - MarginX - w, y + 9.5, s, 9.5, b, ColorText);
    aCaption := Shorten(fPDF, fHeadings[i].Caption, A4Width - MarginX - 40 - x, 9.5, b);
    fPDF.Text(x, y + 9.5, aCaption, 9.5, b, ColorText);
    fPDF.AddLink(x, y, A4Width - MarginX, y + RowHeight, fHeadings[i].Target);
    y := y + RowHeight;
    inc(n);
  End;
End;

Procedure TPDFReportWriter.Finish;
Var
  i: Integer;
  p: TPDFPage;
  s: String;
Begin
  If fPending.Level <> 0 Then Begin
    Need(PendingHeight);
    DrawPending;
  End;
  AddTableOfContents;
  For i := 1 To fPDF.PageCount - 1 Do Begin // Nicht auf dem Deckblatt
    p := fPDF.Pages[i];
    fPDF.SelectPage(p);
    fPDF.Line(MarginX, p.Height - 40, p.Width - MarginX, p.Height - 40, ColorGridLine);
    fPDF.Text(MarginX, p.Height - 28, Shorten(fPDF, fTitle, p.Width - 2 * MarginX - 60, 8, false), 8, false, ColorTextLight);
    s := format('%d / %d', [i + 1, fPDF.PageCount]);
    fPDF.Text(p.Width - MarginX - fPDF.TextWidth(s, 8), p.Height - 28, s, 8, false, ColorTextLight);
  End;
  fPDF.SaveToFile(fFilename);
End;

(*
 * Der Commit auf dem der Ordner steht, '' wenn er nicht zu einem Git Repository gehört
 *)
Function GitCommit(aFolder: String): String;

  Function FirstLine(Const aFilename: String): String;
  Var
    sl: TStringList;
  Begin
    result := '';
    If Not FileExistsUTF8(aFilename) Then exit;
    sl := TStringList.Create;
    Try
      sl.LoadFromFile(aFilename);
      If sl.Count > 0 Then result := trim(sl[0]);
    Finally
      sl.Free;
    End;
  End;

Var
  Git, Common, Ref, s: String;
  sl: TStringList;
  i: Integer;
Begin
  result := '';
  If aFolder = '' Then exit; // Wäre sonst das aktuelle Verzeichnis
  Try
    aFolder := ChompPathDelim(ExpandFileNameUTF8(aFolder));
    While Not (DirectoryExistsUTF8(aFolder + PathDelim + '.git') Or FileExistsUTF8(aFolder + PathDelim + '.git')) Do Begin
      s := ExtractFileDir(aFolder);
      If (s = aFolder) Or (s = '') Then exit;
      aFolder := s;
    End;
    Git := aFolder + PathDelim + '.git';
    If FileExistsUTF8(Git) And Not DirectoryExistsUTF8(Git) Then Begin // Worktree oder Submodul
      s := FirstLine(Git);
      If copy(s, 1, 8) <> 'gitdir: ' Then exit;
      Git := CreateAbsolutePath(SetDirSeparators(copy(s, 9, length(s))), aFolder);
    End;
    Common := Git;
    s := FirstLine(Git + PathDelim + 'commondir');
    If s <> '' Then Common := CreateAbsolutePath(SetDirSeparators(s), Git);
    s := FirstLine(Git + PathDelim + 'HEAD');
    If copy(s, 1, 5) <> 'ref: ' Then exit(copy(s, 1, 12));
    Ref := copy(s, 6, length(s));
    result := FirstLine(Common + PathDelim + SetDirSeparators(Ref));
    If (result = '') And FileExistsUTF8(Common + PathDelim + 'packed-refs') Then Begin
      sl := TStringList.Create;
      Try
        sl.LoadFromFile(Common + PathDelim + 'packed-refs');
        For i := 0 To sl.Count - 1 Do Begin
          If copy(sl[i], 42, length(sl[i])) = Ref Then result := copy(sl[i], 1, 40);
        End;
      Finally
        sl.Free;
      End;
    End;
    result := copy(result, 1, 12);
    If copy(Ref, 1, 11) = 'refs/heads/' Then delete(Ref, 1, 11);
    If result <> '' Then result := result + ' (' + Ref + ')';
  Except
    result := ''; // Der Bericht geht auch ohne
  End;
End;

Type

  { TReportBuilder }

  TReportBuilder = Class
  private
    fData: TReportData;
    fWriter: TReportWriter;
    fCharts: TProjectCharts;
    fRelations: TUnitRelations;
    fRisks: TRisks;
    fFileIndex: TStringList; // Dateiname -> Index in fData.Files
    fComplete: Boolean;
    fLines, fMethods, fClasses: Integer;
    Function UnitTarget(Const aFilename: String): String;
    Function UnitNames(Const aList: TIntegerDynArray): String;
    Function RiskColor(aLevel: TRiskLevel): TColor;
    Procedure AddChart(aKind: TChartKind; aHeight: Single; aHeading: Boolean = false);
    Procedure AddRisks(aMax: Integer; aAccepted: Boolean);
    Procedure Cover;
    Procedure Summary;
    Procedure Risks;
    Procedure Dependencies;
    Procedure Charts;
    Procedure Units;
    Procedure Classes_;
    Procedure Calls;
    Procedure Comments;
    Procedure Appendix;
  public
    Constructor Create(Const aData: TReportData; aWriter: TReportWriter; aComplete: Boolean);
    Destructor Destroy; override;
    Procedure Run;
  End;

Function Number(aValue: Int64): String;
Begin
  result := format('%.0n', [1.0 * aValue]);
End;

Constructor TReportBuilder.Create(Const aData: TReportData;
  aWriter: TReportWriter; aComplete: Boolean);
Var
  i: Integer;
Begin
  Inherited Create;
  fData := aData;
  fWriter := aWriter;
  fComplete := aComplete;
  fCharts := TProjectCharts.Create(aData.Files, aData.Files, aData.Project);
  fCharts.ShrinkToFit := true;
  fRelations := CalcRelations(aData.Files);
  fRisks := FindRisks(aData.Files, aData.Files, aData.Project);
  fFileIndex := TStringList.Create;
  fFileIndex.CaseSensitive := true;
  fFileIndex.UseLocale := false;
  fFileIndex.Sorted := true;
  fLines := 0;
  fMethods := 0;
  fClasses := 0;
  For i := 0 To high(aData.Files) Do Begin
    fFileIndex.AddObject(aData.Files[i].Filename, TObject(PtrInt(i)));
    fLines := fLines + aData.Files[i].FileInfo.NumberOfTotalLines;
    fMethods := fMethods + length(aData.Files[i].Methods);
    fClasses := fClasses + length(aData.Files[i].FileInfo.aClasses);
  End;
End;

Destructor TReportBuilder.Destroy;
Begin
  fFileIndex.Free;
  fCharts.Free;
  Inherited Destroy;
End;

Function TReportBuilder.UnitTarget(Const aFilename: String): String;
Var
  i: Integer;
Begin
  result := '';
  If Not fComplete Then exit;
  i := fFileIndex.IndexOf(aFilename);
  If i <> -1 Then result := format('unit%d', [PtrInt(fFileIndex.Objects[i])]);
End;

Function TReportBuilder.UnitNames(Const aList: TIntegerDynArray): String;
Var
  i: Integer;
Begin
  result := '';
  For i := 0 To high(aList) Do Begin
    If i > 0 Then result := result + ', ';
    result := result + fData.Files[aList[i]].UnitName;
  End;
  If result = '' Then result := '-';
End;

Function TReportBuilder.RiskColor(aLevel: TRiskLevel): TColor;
Begin
  result := CCLevelToColor(fData.Project.CCColors, RiskLevelToCCLevel(aLevel));
End;

Procedure TReportBuilder.AddChart(aKind: TChartKind; aHeight: Single;
  aHeading: Boolean);
Var
  s: String;
Begin
  s := ChartTitle(aKind);
  If aHeading Then fWriter.Heading(2, s);
  If fCharts.Info(aKind) <> '' Then s := s + ': ' + fCharts.Info(aKind);
  fWriter.Drawing(fCharts.Chart(aKind, ChartWidth, aHeight), s);
End;

Procedure TReportBuilder.AddRisks(aMax: Integer; aAccepted: Boolean);
Var
  t: TReportTable;
  i, j: Integer;
  s: String;
Begin
  If aAccepted Then t := TReportTable.Create(['Level', 'Where', 'Why', 'Accepted because'])
  Else t := TReportTable.Create(['Level', 'Where', 'Why', 'Advice']);
  t.LinkColumn := 1;
  For i := 0 To high(fRisks) Do Begin
    If fRisks[i].Accepted <> aAccepted Then Continue;
    If t.RowCount >= aMax Then break;
    s := '';
    For j := 0 To high(fRisks[i].Reasons) Do Begin
      If j > 0 Then s := s + LineEnding;
      s := s + fRisks[i].Reasons[j];
    End;
    If aAccepted Then Begin
      t.AddRow([RiskLevelToString(fRisks[i].Level), fRisks[i].Name, s, fRisks[i].AcceptReason], RiskColor(fRisks[i].Level), UnitTarget(fRisks[i].Filename));
    End
    Else Begin
      t.AddRow([RiskLevelToString(fRisks[i].Level), fRisks[i].Name, s, fRisks[i].Advice], RiskColor(fRisks[i].Level), UnitTarget(fRisks[i].Filename));
    End;
  End;
  fWriter.Table(t);
End;

Procedure TReportBuilder.Cover;
Var
  t: TReportTable;
  s: String;
Begin
  t := TReportTable.Create(['Report', '']);
  t.AddRow(['Date', FormatDateTime('yyyy"-"mm"-"dd hh":"nn', Now)]);
  t.AddRow(['Created with', 'FPC Understand ' + fData.ProgramVersion]);
  s := GitCommit(fData.Project.RootFolder);
  If s <> '' Then t.AddRow(['Git commit', s]);
  If fData.Project.LPISource <> '' Then t.AddRow(['Lazarus project', fData.Project.LPISource]);
  t.AddRow(['Content', BoolToStr(fComplete, 'Complete, with the details of each unit', 'Short, without the details of each unit')]);
  s := fData.Project.Name;
  If s = '' Then s := 'Unnamed project';
  fWriter.Cover(s, 'Code analysis report', t);
End;

Procedure TReportBuilder.Summary;
Var
  t: TReportTable;
  c: TRiskCounts;
Begin
  fWriter.Heading(1, 'Summary');
  c := CountRisks(fRisks, false);
  t := TReportTable.Create(['Key figure', '>Value']);
  t.AddRow(['Units', Number(length(fData.Files))]);
  t.AddRow(['Lines', Number(fLines)]);
  t.AddRow(['Classes and interfaces', Number(fClasses)]);
  t.AddRow(['Methods', Number(fMethods)]);
  t.AddRow(['Groups of units that use each other (cycles)', Number(length(fRelations.Cycles))]);
  t.AddRow(['Risks: very high', Number(c[rlVeryHigh])]);
  t.AddRow(['Risks: high', Number(c[rlHigh])]);
  t.AddRow(['Risks: moderate', Number(c[rlModerate])]);
  fWriter.Table(t);
  If fData.MissingFiles > 0 Then fWriter.Paragraph(format('%d files of the project were not found, they are not part of this report.', [fData.MissingFiles]));
  If fData.FailedFiles > 0 Then fWriter.Paragraph(format('%d files could not be analyzed, they are not part of this report.', [fData.FailedFiles]));
  AddChart(ckLines, 240);
  AddChart(ckComplexity, 260);
End;

Procedure TReportBuilder.Risks;
Const
  TopCount = 10;
Var
  c, a: TRiskCounts;
  t: TReportTable;
  l: TRiskLevel;
  Open, Accepted: Integer;
Begin
  fWriter.Heading(1, 'Risks');
  fWriter.Paragraph('These are places that are hard to maintain and where changes easily cause errors. They are not found bugs or security holes.');
  c := CountRisks(fRisks, false);
  a := CountRisks(fRisks, true);
  Open := 0;
  Accepted := 0;
  t := TReportTable.Create(['Level', '>Open', '>Accepted']);
  For l := high(TRiskLevel) Downto low(TRiskLevel) Do Begin
    t.AddRow([RiskLevelToString(l), Number(c[l]), Number(a[l])], RiskColor(l));
    Open := Open + c[l];
    Accepted := Accepted + a[l];
  End;
  fWriter.Table(t);
  If Open > 0 Then Begin
    If Open > TopCount Then fWriter.Heading(2, format('The %d most important risks', [TopCount]))
    Else fWriter.Heading(2, 'Open risks');
    AddRisks(TopCount, false);
    If Open > TopCount Then fWriter.Paragraph('The appendix contains the complete list.', true);
  End
  Else Begin
    fWriter.Paragraph('There are no open risks with the limits of this project.');
  End;
  fWriter.Heading(2, 'Where are they');
  AddChart(ckTreemap, 420);
  If Accepted > 0 Then Begin
    fWriter.Heading(2, 'Accepted risks');
    AddRisks(MaxInt, true);
  End;
End;

Procedure TReportBuilder.Dependencies;
Const
  MaxMatrix = 150; // Mehr Units sind auch auf einer großen Seite nicht mehr übersichtlich
Var
  t: TReportTable;
  i: Integer;
Begin
  fWriter.Heading(1, 'Dependencies');
  fWriter.Heading(2, 'Cycles');
  If length(fRelations.Cycles) = 0 Then Begin
    fWriter.Paragraph('There are no cycles, no unit uses itself via other units.');
  End
  Else Begin
    fWriter.Paragraph('The units of a cycle use each other (directly or via others), they can only be understood, tested and reused together.');
    t := TReportTable.Create(['>Units', 'Members']);
    t.LinkColumn := -1;
    For i := 0 To high(fRelations.Cycles) Do t.AddRow([Number(length(fRelations.Cycles[i])), UnitNames(fRelations.Cycles[i])]);
    fWriter.Table(t);
  End;
  fWriter.Heading(2, 'Coupling of the units');
  AddChart(ckCoupling, 440);
  If assigned(fData.Graph) And (length(fData.Files) > 0) Then Begin
    fWriter.Heading(2, 'Dependency graph');
    fWriter.Drawing(fData.Graph, 'Dependency graph', false);
  End;
  If (length(fData.Files) > 1) And (length(fData.Files) <= MaxMatrix) Then Begin
    fWriter.Heading(2, 'Dependency matrix');
    fWriter.Drawing(fCharts.Chart(ckMatrix, max(ChartWidth, fCharts.MatrixSize), fCharts.MatrixSize), ChartTitle(ckMatrix) + ': ' + fCharts.Info(ckMatrix));
  End;
End;

Procedure TReportBuilder.Charts;
Begin
  fWriter.Heading(1, 'Charts');
  AddChart(ckScatter, 380, true);
  AddChart(ckComplexMethods, 400, true);
  AddChart(ckLargeMethods, 400, true);
  AddChart(ckComplexFiles, 400, true);
  AddChart(ckLargeFiles, 400, true);
End;

Procedure TReportBuilder.Units;
Var
  i, j, k: Integer;
  t: TReportTable;
  Order: TStringList;
Begin
  fWriter.Heading(1, 'Units');
  Order := TStringList.Create;
  Try
    For i := 0 To high(fData.Files) Do Order.AddObject(fData.Files[i].UnitName, TObject(PtrInt(i)));
    Order.Sort;
    For k := 0 To Order.Count - 1 Do Begin
      i := PtrInt(Order.Objects[k]);
      With fData.Files[i] Do Begin
        fWriter.Heading(2, UnitName, format('unit%d', [i]));
        t := TReportTable.Create(['Property', 'Value']);
        t.AddRow(['File', Filename]);
        t.AddRow(['Lines', format('%s (code %s, comment %s, empty %s)', [Number(FileInfo.NumberOfTotalLines), Number(FileInfo.NumberOfCodeLines), Number(FileInfo.NumberofCommentLines), Number(FileInfo.NumberOfEmptyLines)])]);
        If length(Methods) > 0 Then t.AddRow(['Complexity', format('average %0.1f, highest %d', [AverageCC(fData.Files[i]), MaxCC(fData.Files[i])])]);
        t.AddRow(['Uses', UnitNames(fRelations.UsesList[i])]);
        t.AddRow(['Used by', UnitNames(fRelations.UsedByList[i])]);
        If fRelations.CycleOf[i] <> -1 Then t.AddRow(['Cycle with', UnitNames(fRelations.Cycles[fRelations.CycleOf[i]])]);
        fWriter.Table(t);
        If length(Methods) > 0 Then Begin
          t := TReportTable.Create(['Method', '>Line', '>Lines', '>Complexity']);
          For j := 0 To high(Methods) Do Begin
            t.AddRow([MethodFullName(fData.Files[i], j), inttostr(Methods[j].BeginLineInFile), inttostr(MethodLines(fData.Files[i], j)), inttostr(Methods[j].CC)], CCToColor(fData.Project.CCColors, Methods[j].CC));
          End;
          fWriter.Table(t);
        End;
      End;
    End;
  Finally
    Order.Free;
  End;
End;

Procedure TReportBuilder.Classes_;
Var
  t: TReportTable;

  Procedure Add(aRoot: PRoot; aLevel: Integer);
  Var
    i: Integer;
  Begin
    t.AddRow([StringOfChar(' ', 4 * aLevel) + aRoot^.RootElement.Name, aRoot^.RootElement.FileName, aRoot^.RootElement.Line], clNone, UnitTarget(aRoot^.RootElement.FileName));
    For i := 0 To high(aRoot^.Childs) Do Add(aRoot^.Childs[i], aLevel + 1);
  End;

Var
  Tree: TClassSorter;
  i: Integer;
Begin
  If fClasses = 0 Then exit;
  fWriter.Heading(1, 'Class hierarchy');
  fWriter.Paragraph('Classes without a file are not part of the project.', true);
  Tree := CreateClassTree(fData.Files);
  Try
    t := TReportTable.Create(['Class', 'File', '>Line']);
    For i := 0 To high(Tree.Roots) Do Add(Tree.Roots[i], 0);
    fWriter.Table(t);
  Finally
    Tree.Free;
  End;
End;

Procedure TReportBuilder.Calls;
Const
  MaxCount = 40;
Var
  Methods: TMethodDeclarations;
  aCalls: TCalls;
  CalledBy, Last, Order: TIntegerDynArray;
  i, j, h, n: Integer;
  t: TReportTable;
  s: String;
Begin
  CalcCalls(fData.Files, Methods, aCalls);
  If length(aCalls) = 0 Then exit;
  CalledBy := Nil;
  Last := Nil;
  Order := Nil;
  setlength(CalledBy, length(Methods));
  setlength(Last, length(Methods));
  setlength(Order, length(Methods));
  For i := 0 To high(Methods) Do Begin
    CalledBy[i] := 0;
    Last[i] := -1;
    Order[i] := i;
  End;
  For i := 0 To high(aCalls) Do Begin // Sind nach Caller sortiert, damit wird jeder Aufrufer nur einmal gezählt
    If (Last[aCalls[i].Calle] = aCalls[i].Caller) Or (aCalls[i].Calle = aCalls[i].Caller) Then Continue;
    Last[aCalls[i].Calle] := aCalls[i].Caller;
    inc(CalledBy[aCalls[i].Calle]);
  End;
  n := min(MaxCount, length(Order));
  For i := 0 To n - 1 Do Begin // Nur die ersten n werden gebraucht
    For j := i + 1 To high(Order) Do Begin
      If CalledBy[Order[j]] > CalledBy[Order[i]] Then Begin
        h := Order[i];
        Order[i] := Order[j];
        Order[j] := h;
      End;
    End;
  End;
  If CalledBy[Order[0]] = 0 Then exit; // Alle rufen nur sich selbst auf
  fWriter.Heading(1, 'Most called methods');
  fWriter.Paragraph('A change of these methods affects many others. The calls are an estimation: function pointers are not evaluated, and methods with the same name can not always be distinguished.');
  t := TReportTable.Create(['Method', 'Unit', '>Called by']);
  For i := 0 To n - 1 Do Begin
    If CalledBy[Order[i]] = 0 Then break;
    s := Methods[Order[i]].Name;
    If Methods[Order[i]].ClassName <> '' Then s := Methods[Order[i]].ClassName + '.' + s;
    t.AddRow([s, Methods[Order[i]].UnitName, Number(CalledBy[Order[i]]) + ' methods'], clNone, UnitTarget(Methods[Order[i]].RelativeFileName));
  End;
  fWriter.Table(t);
End;

Procedure TReportBuilder.Comments;
Var
  t: TReportTable;
  List: TLineComments;
  i: Integer;
Begin
  List := fData.Project.GetLineComments();
  If length(List) = 0 Then exit;
  fWriter.Heading(1, 'Review comments');
  t := TReportTable.Create(['File', '>Line', 'Comment']);
  For i := 0 To high(List) Do t.AddRow([List[i].Filename, inttostr(List[i].Line), List[i].Comment], clNone, UnitTarget(List[i].Filename));
  fWriter.Table(t);
End;

Procedure TReportBuilder.Appendix;
Var
  t: TReportTable;
  i, Open: Integer;
Begin
  fWriter.Heading(1, 'Appendix');
  Open := 0;
  For i := 0 To high(fRisks) Do Begin
    If Not fRisks[i].Accepted Then inc(Open);
  End;
  If Open > 10 Then Begin
    fWriter.Heading(2, 'All open risks');
    AddRisks(MaxInt, false);
  End;
  fWriter.Heading(2, 'Limits');
  t := TReportTable.Create(['Complexity (CC)', '']);
  For i := 0 To 3 Do t.AddRow([CCLevelToString(fData.Project.CCColors, i), ''], CCLevelToColor(fData.Project.CCColors, i));
  fWriter.Table(t);
  t := TReportTable.Create(['Risk', '>Limit']);
  With fData.Project.RiskSettings Do Begin
    t.AddRow(['Lines of a method', Number(MethodLines)]);
    t.AddRow(['Lines of a unit', Number(UnitLines)]);
    t.AddRow(['Methods of a unit', Number(UnitMethods)]);
    t.AddRow(['A unit is central if it is used by', Number(UsedBy) + ' units']);
    t.AddRow(['Complex code needs at least this much comment', Number(CommentPercent) + ' %']);
  End;
  fWriter.Table(t);
  fWriter.Heading(2, 'Known inaccuracies');
  fWriter.Paragraph('The source code is analyzed without compiling it. Code of all branches of {$IFDEF} can be counted, and a line that contains code and comment counts for both.');
  fWriter.Paragraph('The complexity is the cyclomatic complexity by McCabe: 1 + the number of branches of a method.');
  fWriter.Paragraph('If several units have the same name, the unit that is meant by a "uses" is a guess (same folder, search paths, nearest folder).');
End;

Procedure TReportBuilder.Run;
Begin
  Cover;
  Summary;
  Risks;
  Dependencies;
  Charts;
  If fComplete Then Begin
    Units;
    Classes_;
    Calls;
  End;
  Comments;
  Appendix;
  fWriter.Finish;
End;

Procedure CreateReport(Const aFilename: String; Const aData: TReportData;
  aComplete: Boolean);
Var
  Writer: TReportWriter;
  Builder: TReportBuilder;
Begin
  If lowercase(ExtractFileExt(aFilename)) = '.md' Then Begin
    Writer := TMarkdownWriter.Create(aFilename);
  End
  Else Begin
    Writer := TPDFReportWriter.Create(aFilename, 'FPC Understand ' + aData.ProgramVersion);
  End;
  Builder := Nil;
  Try
    Builder := TReportBuilder.Create(aData, Writer, aComplete);
    Builder.Run;
  Finally
    Builder.Free;
    Writer.Free;
  End;
End;

(*
 * Die Größe eines Blattes und wie viel davon neue Fläche ist
 *)
Procedure PosterSheet(Const aSettings: TPosterSettings; aLandscape: Boolean;
  Out aWidth, aHeight, aStepX, aStepY: Single);
Var
  h: Single;
Begin
  aWidth := A4Width;
  aHeight := A4Height;
  If aSettings.A3 Then Begin
    aWidth := A4Height;
    aHeight := 2 * A4Width;
  End;
  If aLandscape Then Begin
    h := aWidth;
    aWidth := aHeight;
    aHeight := h;
  End;
  aStepX := aWidth - 2 * PosterMargin - PosterOverlap;
  aStepY := aHeight - 2 * PosterMargin - PosterOverlap;
End;

Function CalcPosterLayout(Const aDrawing: TDrawing;
  Const aSettings: TPosterSettings): TPosterLayout;

  Function Layout(aLandscape: Boolean): TPosterLayout;
  Var
    w, h, sx, sy, s: Single;
  Begin
    PosterSheet(aSettings, aLandscape, w, h, sx, sy);
    s := PointsPerPixel * aSettings.Zoom / 100;
    result.Landscape := aLandscape;
    result.Columns := max(1, ceil((aDrawing.Width * s - PosterOverlap) / sx)); // Das letzte Blatt hat keine Überlappung mehr
    result.Rows := max(1, ceil((aDrawing.Height * s - PosterOverlap) / sy));
  End;

Var
  l: TPosterLayout;
Begin
  result := Layout(false);
  l := Layout(true);
  If l.Columns * l.Rows < result.Columns * result.Rows Then result := l;
End;

Procedure CreatePoster(Const aFilename: String; Const aDrawing: TDrawing;
  Const aTitle, aProgramVersion: String; Const aSettings: TPosterSettings);
Const
  MarkLength = 5 * PDFPointsPerMM;

  Function SheetName(aColumn, aRow: Integer): String; // A1, A2 .. B1, der Buchstabe ist die Zeile
  Begin
    result := '';
    Repeat
      result := chr(ord('A') + aRow Mod 26) + result;
      aRow := aRow Div 26 - 1;
    Until aRow < 0;
    result := result + inttostr(aColumn + 1);
  End;

Var
  PDF: TPDFWriter;
  Layout: TPosterLayout;
  w, h, sx, sy, s, k, l, t, r, b: Single;
  i, j: Integer;
  aName: String;
Begin
  Layout := CalcPosterLayout(aDrawing, aSettings);
  PosterSheet(aSettings, Layout.Landscape, w, h, sx, sy);
  s := PointsPerPixel * aSettings.Zoom / 100;
  PDF := TPDFWriter.Create;
  Try
    PDF.Title := aTitle + ' - Poster';
    PDF.Creator := 'FPC Understand ' + aProgramVersion;
    // 1. Der Klebeplan
    If Layout.Columns * Layout.Rows > 1 Then Begin
      PDF.AddPage(A4Width, A4Height);
      PDF.Text(MarginX, MarginTop + 19, Shorten(PDF, aTitle, A4Width - 2 * MarginX, 19, true), 19, true, ColorHeading);
      PDF.Text(MarginX, MarginTop + 44, format('%d sheets, %d columns x %d rows. Print with 100%% ("actual size"), not with "fit to page".', [Layout.Columns * Layout.Rows, Layout.Columns, Layout.Rows]), 9.5, false, ColorText);
      PDF.Text(MarginX, MarginTop + 58, 'Cut each sheet at the marks on its left and top side, then glue it onto the 1 cm overlap of its neighbor.', 9.5, false, ColorText);
      l := MarginX;
      t := MarginTop + 80;
      r := Layout.Columns * sx + PosterOverlap;
      b := Layout.Rows * sy + PosterOverlap;
      k := min((A4Width - 2 * MarginX) / r, (A4Height - t - MarginBottom) / b);
      PDF.Draw(aDrawing, l, t, s * k);
      For j := 0 To Layout.Rows Do PDF.Line(l, t + j * sy * k, l + Layout.Columns * sx * k, t + j * sy * k, ColorCycle);
      For i := 0 To Layout.Columns Do PDF.Line(l + i * sx * k, t, l + i * sx * k, t + Layout.Rows * sy * k, ColorCycle);
      For j := 0 To Layout.Rows - 1 Do Begin
        For i := 0 To Layout.Columns - 1 Do Begin
          PDF.Text(l + i * sx * k + 4, t + j * sy * k + 14, SheetName(i, j), 12, true, ColorCycle);
        End;
      End;
    End;
    // 2. Die Blätter
    For j := 0 To Layout.Rows - 1 Do Begin
      For i := 0 To Layout.Columns - 1 Do Begin
        PDF.AddPage(w, h);
        l := PosterMargin;
        t := PosterMargin;
        r := w - PosterMargin;
        b := h - PosterMargin;
        PDF.PushClip(l, t, r, b);
        PDF.Draw(aDrawing, l - i * sx, t - j * sy, s);
        PDF.PopClip;
        // Schnittmarken im Rand, die Überlappung liegt rechts und unten
        PDF.Line(l, t - MarkLength, l, t, ColorTextLight);
        PDF.Line(l - MarkLength, t, l, t, ColorTextLight);
        PDF.Line(l, b, l, b + MarkLength, ColorTextLight);
        PDF.Line(r, t - MarkLength, r, t, ColorTextLight);
        // Gestrichelt = bis hier reicht das Nachbarblatt
        If i < Layout.Columns - 1 Then PDF.Line(l + sx, t - MarkLength, l + sx, t, ColorTextLight, 0.5, true);
        If j < Layout.Rows - 1 Then PDF.Line(l - MarkLength, t + sy, l, t + sy, ColorTextLight, 0.5, true);
        aName := SheetName(i, j);
        PDF.Text(l + 20, h - 14, Shorten(PDF, aName + ' - ' + aTitle, r - l - 40, 8, false), 8, false, ColorTextLight);
        PDF.AddTarget(aName, 0);
        PDF.AddBookmark(0, aName, aName);
      End;
    End;
    PDF.SaveToFile(aFilename);
  Finally
    PDF.Free;
  End;
End;

End.

