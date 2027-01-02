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
Unit updf;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, zstream, Graphics, Types, contnrs, udrawing; // zstream vor Graphics, beide kennen clNone und clDefault

Const
  PDFPointsPerMM = 72 / 25.4;
  PDFMaxPageSize = 14400; // Größer darf eine Seite nicht sein

Type

  EPDFError = Class(Exception);

  { TPDFFont }

  (*
   * Eine TrueType Schrift, in die PDF Datei kommen nur die Zeichen die auch benutzt werden
   *)
  TPDFFont = Class
  private
    fData: TBytes;
    fTables: TStringList; // Name -> Index des Eintrages im Tabellenverzeichnis
    fUnitsPerEm, fGlyphCount, fMetricCount, fLocaFormat: Integer;
    fGlyf, fLoca, fHmtx, fCmap: Integer; // Position der Tabellen in fData
    fCmapFormat: Integer;
    fUsed: Array Of Cardinal; // Glyph -> Unicode Zeichen, 0 = nicht benutzt
    Function U16(aPos: Integer): Integer;
    Function S16(aPos: Integer): Integer;
    Function U32(aPos: Integer): Cardinal;
    Function Table(Const aName: String; Out aSize: Integer): Integer; // -1, wenn es die Tabelle nicht gibt
    Function GlyphPos(aGlyph: Integer): Integer; // Relativ zu fGlyf
    Function GlyphOf(aChar: Cardinal): Integer; // 0 = Gibt es nicht
    Function GlyphWidth(aGlyph: Integer): Integer; // In 1/1000 der Schriftgröße
    Function Scale(aValue: Integer): Integer;
    Function PostScriptName: String;
    Function Subset: TBytes;
  public
    Constructor Create(Const aFilename: String);
    Destructor Destroy; override;
    Function TextWidth(Const aText: String; aSize: Single): Single;
    Function Encode(Const aText: String): String; // Der Text als Liste der Glyphen in Hex
  End;

  { TPDFPage }

  TPDFPage = Class
  private
    fContent: TMemoryStream;
    fLinks: Array Of Record
      Area: TDrawRect;
      Target: String;
    End;
  public
    Width, Height: Single; // In Punkten (1/72 Zoll)
    Constructor Create(aWidth, aHeight: Single);
    Destructor Destroy; override;
  End;

  { TPDFWriter }

  (*
   * Schreibt PDF/A-2b Dateien (ISO 19005-2), das ist das übliche Format für Archive.
   *
   * Alle Koordinaten sind in Punkten (1/72 Zoll), (0, 0) ist Links Oben.
   *)
  TPDFWriter = Class
  private
    fPages: TObjectList;
    fPage: TPDFPage;
    fFonts: Array[Boolean] Of TPDFFont; // [Fett]
    fTargets: TStringList; // Name -> TTarget
    fBookmarks: Array Of Record
      Level: Integer;
      Caption: String;
      Target: String;
    End;
    Function GetPage(Index: Integer): TPDFPage;
    Function GetPageCount: Integer;
    Procedure Emit(Const s: String);
  public
    Title, Creator: String;

    Property PageCount: Integer read GetPageCount;
    Property Pages[Index: Integer]: TPDFPage read GetPage;

    Constructor Create; // Exception, wenn es keine passende Schrift gibt
    Destructor Destroy; override;

    Function AddPage(aWidth, aHeight: Single; aIndex: Integer = -1): TPDFPage; // aIndex = -1 -> Am Ende
    Procedure SelectPage(aPage: TPDFPage); // Auf diese Seite wird ab jetzt gezeichnet
    Function PageOfTarget(Const aTarget: String): Integer; // Index der Seite, -1 = gibt es nicht

    Procedure FillRect(aLeft, aTop, aRight, aBottom: Single; aColor: TColor);
    Procedure Line(x1, y1, x2, y2: Single; aColor: TColor; aWidth: Single = 0.5; aDashed: Boolean = false);
    Procedure Text(x, aBaseLine: Single; Const aText: String; aSize: Single; aBold: Boolean = false; aColor: TColor = clBlack);
    Function TextWidth(Const aText: String; aSize: Single; aBold: Boolean = false): Single;
    Procedure Draw(Const aDrawing: TDrawing; aLeft, aTop, aScale: Single); // aScale = Punkte je Pixel

    Procedure PushClip(aLeft, aTop, aRight, aBottom: Single); // Muss mit PopClip beendet werden
    Procedure PopClip;

    Procedure AddTarget(Const aName: String; y: Single); // Sprungziel auf der aktuellen Seite
    Procedure AddLink(aLeft, aTop, aRight, aBottom: Single; Const aTarget: String); // Ziele die es am Ende nicht gibt werden ignoriert
    Procedure AddBookmark(aLevel: Integer; Const aCaption, aTarget: String); // aLevel 0 = oberste Ebene

    Procedure SaveToFile(Const aFilename: String);
  End;

Implementation

Uses Math, md5, LazUTF8, LazFileUtils, FileUtil;

Type

  TTarget = Class
    Page: TPDFPage;
    y: Single;
  End;

Const
  LF = #10;
  Kappa = 0.5523; // Abstand der Kontrollpunkte damit eine Bezierkurve einen Viertelkreis ergibt

Function FloatToPDF(aValue: Double; aDigits: Integer = 3): String;
Var
  i, Factor: Int64;
  Negative: Boolean;
Begin
  Factor := 1;
  For i := 1 To aDigits Do Factor := Factor * 10;
  i := round(aValue * Factor);
  Negative := i < 0;
  i := abs(i);
  result := inttostr(i Div Factor);
  i := i Mod Factor;
  If i <> 0 Then Begin
    result := result + '.' + format('%.*d', [aDigits, i]);
    While result[length(result)] = '0' Do setlength(result, length(result) - 1);
  End;
  If Negative Then result := '-' + result;
End;

Function PointToPDF(x, y: Single): String;
Begin
  result := FloatToPDF(x) + ' ' + FloatToPDF(y) + ' ';
End;

Function ColorToPDF(aColor: TColor): String;
Begin
  aColor := ColorToRGB(aColor);
  result := FloatToPDF(Red(aColor) / 255) + ' ' + FloatToPDF(Green(aColor) / 255) + ' ' + FloatToPDF(Blue(aColor) / 255) + ' ';
End;

(*
 * Texte außerhalb der Seiten (Titel, Lesezeichen)
 *)
Function StringToPDF(Const aText: String): String;
Var
  u: UnicodeString;
  i: Integer;
Begin
  u := UTF8ToUTF16(CleanText(aText));
  result := '<FEFF';
  For i := 1 To length(u) Do result := result + IntToHex(ord(u[i]), 4);
  result := result + '>';
End;

Function XMLText(Const aText: String): String;
Begin
  result := StringReplace(CleanText(aText), '&', '&amp;', [rfReplaceAll]);
  result := StringReplace(result, '<', '&lt;', [rfReplaceAll]);
  result := StringReplace(result, '>', '&gt;', [rfReplaceAll]);
End;

(*
 * Die in aSkip (weil nicht lesbar) werden übersprungen, '' = keine mehr da
 *)
Function FindFontFile(aBold: Boolean; aSkip: TStrings): String;
Const
  Names: Array[0..3, Boolean] Of String = (
    ('arial.ttf', 'arialbd.ttf'),
    ('LiberationSans-Regular.ttf', 'LiberationSans-Bold.ttf'),
    ('DejaVuSans.ttf', 'DejaVuSans-Bold.ttf'),
    ('Arial.ttf', 'Arial Bold.ttf')
    );
Var
  Folders: TStringList;
{$IFNDEF Windows}
  Found: TStringList;
{$ENDIF}
  i, j{$IFNDEF Windows}, k{$ENDIF}: Integer;
  s: String;
Begin
  result := '';
  Folders := TStringList.Create;
  Try
{$IFDEF Windows}
    Folders.Add(GetEnvironmentVariableUTF8('SystemRoot') + '\Fonts');
    Folders.Add(GetEnvironmentVariableUTF8('LOCALAPPDATA') + '\Microsoft\Windows\Fonts');
{$ELSE}
    Folders.Add('/usr/share/fonts');
    Folders.Add('/usr/local/share/fonts');
    Folders.Add(GetEnvironmentVariableUTF8('HOME') + '/.local/share/fonts');
    Folders.Add(GetEnvironmentVariableUTF8('HOME') + '/.fonts');
    Folders.Add('/System/Library/Fonts/Supplemental');
    Folders.Add('/Library/Fonts');
{$ENDIF}
    For i := 0 To high(Names) Do Begin
      For j := 0 To Folders.Count - 1 Do Begin
        If Not DirectoryExistsUTF8(Folders[j]) Then Continue;
        s := AppendPathDelim(Folders[j]) + Names[i, aBold];
        If FileExistsUTF8(s) And (aSkip.IndexOf(s) = -1) Then exit(s);
{$IFNDEF Windows}
        Found := FindAllFiles(Folders[j], Names[i, aBold], true);
        Try
          For k := 0 To Found.Count - 1 Do Begin
            If aSkip.IndexOf(Found[k]) = -1 Then exit(Found[k]);
          End;
        Finally
          Found.Free;
        End;
{$ENDIF}
      End;
    End;
  Finally
    Folders.Free;
  End;
End;

{ TPDFFont }

Constructor TPDFFont.Create(Const aFilename: String);
Var
  Stream: TFileStream;
  i, n, p, aSize, Head, Hhea, Maxp, Best, Rank: Integer;
  aName: String;
Begin
  Inherited Create;
  fTables := TStringList.Create;
  fTables.CaseSensitive := true;
  fData := Nil;
  Stream := TFileStream.Create(aFilename, fmOpenRead Or fmShareDenyWrite);
  Try
    setlength(fData, Stream.Size);
    If length(fData) < 12 Then Raise EPDFError.Create('Invalid font: ' + aFilename);
    Stream.ReadBuffer(fData[0], length(fData));
  Finally
    Stream.Free;
  End;
  If U32(0) <> $00010000 Then Raise EPDFError.Create('Not a TrueType font: ' + aFilename);
  For i := 0 To U16(4) - 1 Do Begin
    aName := '';
    For n := 0 To 3 Do aName := aName + chr(fData[12 + i * 16 + n]);
    fTables.AddObject(aName, TObject(PtrInt(12 + i * 16)));
  End;
  Head := Table('head', aSize);
  Hhea := Table('hhea', aSize);
  Maxp := Table('maxp', aSize);
  fHmtx := Table('hmtx', aSize);
  fLoca := Table('loca', aSize);
  fGlyf := Table('glyf', aSize);
  fCmap := Table('cmap', aSize);
  If (Head = -1) Or (Hhea = -1) Or (Maxp = -1) Or (fHmtx = -1) Or (fLoca = -1) Or (fGlyf = -1) Or (fCmap = -1) Then Begin
    Raise EPDFError.Create('Unsupported font: ' + aFilename);
  End;
  fUnitsPerEm := max(1, U16(Head + 18));
  fLocaFormat := U16(Head + 50);
  fMetricCount := max(1, U16(Hhea + 34));
  fGlyphCount := U16(Maxp + 4);
  setlength(fUsed, fGlyphCount);
  For i := 0 To high(fUsed) Do fUsed[i] := 0;
  // Die Tabelle mit den meisten Unicode Zeichen suchen
  Best := 0;
  p := -1;
  For i := 0 To U16(fCmap + 2) - 1 Do Begin
    n := fCmap + Integer(U32(fCmap + 4 + i * 8 + 4));
    Rank := 0;
    Case U16(fCmap + 4 + i * 8) Of
      3: If (U16(fCmap + 4 + i * 8 + 2) = 10) And (U16(n) = 12) Then Rank := 3
        Else If (U16(fCmap + 4 + i * 8 + 2) = 1) And (U16(n) = 4) Then Rank := 2;
      0: If U16(n) = 4 Then Rank := 1;
    End;
    If Rank > Best Then Begin
      Best := Rank;
      p := n;
    End;
  End;
  If p = -1 Then Raise EPDFError.Create('The font has no unicode table: ' + aFilename);
  fCmap := p;
  fCmapFormat := U16(p);
End;

Destructor TPDFFont.Destroy;
Begin
  fTables.Free;
  Inherited Destroy;
End;

Function TPDFFont.U16(aPos: Integer): Integer;
Begin
  If (aPos < 0) Or (aPos + 1 > high(fData)) Then Raise EPDFError.Create('The font is damaged.');
  result := fData[aPos] Shl 8 Or fData[aPos + 1];
End;

Function TPDFFont.S16(aPos: Integer): Integer;
Begin
  result := U16(aPos);
  If result >= $8000 Then result := result - $10000;
End;

Function TPDFFont.U32(aPos: Integer): Cardinal;
Begin
  result := Cardinal(U16(aPos)) Shl 16 Or Cardinal(U16(aPos + 2));
End;

Function TPDFFont.Table(Const aName: String; Out aSize: Integer): Integer;
Var
  i, p: Integer;
Begin
  result := -1;
  aSize := 0;
  i := fTables.IndexOf(aName);
  If i = -1 Then exit;
  p := PtrInt(fTables.Objects[i]);
  aSize := Integer(U32(p + 12));
  result := Integer(U32(p + 8));
  If (result < 0) Or (aSize < 0) Or (Int64(result) + aSize > length(fData)) Then Raise EPDFError.Create('The font is damaged.');
End;

Function TPDFFont.GlyphPos(aGlyph: Integer): Integer;
Begin
  If fLocaFormat = 0 Then Begin
    result := U16(fLoca + 2 * aGlyph) * 2;
  End
  Else Begin
    result := Integer(U32(fLoca + 4 * aGlyph));
  End;
End;

Function TPDFFont.GlyphOf(aChar: Cardinal): Integer;
Var
  l, r, m, n, aStart, Offset: Integer;
Begin
  result := 0;
  If fCmapFormat = 12 Then Begin
    l := 0;
    r := Integer(U32(fCmap + 12)) - 1;
    While l <= r Do Begin
      m := (l + r) Div 2;
      n := fCmap + 16 + m * 12;
      If aChar < U32(n) Then r := m - 1
      Else If aChar > U32(n + 4) Then l := m + 1
      Else Begin
        result := Integer(U32(n + 8) + aChar - U32(n));
        break;
      End;
    End;
  End
  Else Begin
    If aChar > $FFFF Then exit;
    n := U16(fCmap + 6) Div 2; // Anzahl der Segmente
    l := 0;
    r := n - 1;
    While l < r Do Begin // Das erste Segment dessen Ende >= aChar ist
      m := (l + r) Div 2;
      If U16(fCmap + 14 + 2 * m) < Integer(aChar) Then l := m + 1
      Else r := m;
    End;
    aStart := U16(fCmap + 16 + 2 * n + 2 * l);
    If (U16(fCmap + 14 + 2 * l) < Integer(aChar)) Or (aStart > Integer(aChar)) Then exit;
    Offset := U16(fCmap + 16 + 6 * n + 2 * l);
    If Offset = 0 Then Begin
      result := (Integer(aChar) + U16(fCmap + 16 + 4 * n + 2 * l)) And $FFFF;
    End
    Else Begin
      result := U16(fCmap + 16 + 6 * n + 2 * l + Offset + 2 * (Integer(aChar) - aStart));
      If result <> 0 Then result := (result + U16(fCmap + 16 + 4 * n + 2 * l)) And $FFFF;
    End;
  End;
  If result >= fGlyphCount Then result := 0;
End;

Function TPDFFont.Scale(aValue: Integer): Integer;
Begin
  result := round(aValue * 1000 / fUnitsPerEm);
End;

Function TPDFFont.GlyphWidth(aGlyph: Integer): Integer;
Begin
  result := Scale(U16(fHmtx + 4 * min(aGlyph, fMetricCount - 1)));
End;

(*
 * Zeichen ohne Breite (BOM, unsichtbare Trenner), die meisten Schriften kennen sie nicht
 *)
Function IsInvisible(aChar: Cardinal): Boolean;
Begin
  result := (aChar = $FEFF) Or ((aChar >= $200B) And (aChar <= $200D));
End;

Function TPDFFont.TextWidth(Const aText: String; aSize: Single): Single;
Var
  p: PChar;
  Len, g, w: Integer;
  c: Cardinal;
Begin
  w := 0;
  p := PChar(aText);
  While p^ <> #0 Do Begin
    c := UTF8CodepointToUnicode(p, Len);
    If Len <= 0 Then break;
    p := p + Len;
    If IsInvisible(c) Then Continue;
    g := GlyphOf(c);
    If g = 0 Then g := GlyphOf(ord('?')); // Wie in Encode
    w := w + GlyphWidth(g);
  End;
  result := w * aSize / 1000;
End;

Function TPDFFont.Encode(Const aText: String): String;
Var
  p: PChar;
  Len, g: Integer;
  c: Cardinal;
Begin
  result := '';
  p := PChar(aText);
  While p^ <> #0 Do Begin
    c := UTF8CodepointToUnicode(p, Len);
    If Len <= 0 Then break;
    p := p + Len;
    If IsInvisible(c) Then Continue;
    g := GlyphOf(c);
    If g = 0 Then Begin // PDF/A verbietet das "gibt es nicht" Zeichen
      c := ord('?');
      g := GlyphOf(c);
    End;
    If fUsed[g] = 0 Then fUsed[g] := c;
    result := result + IntToHex(g, 4);
  End;
End;

Function TPDFFont.PostScriptName: String;
Var
  p, n, i, j, aSize: Integer;
Begin
  result := '';
  p := Table('name', aSize);
  If p <> -1 Then Begin
    For i := 0 To U16(p + 2) - 1 Do Begin
      n := p + 6 + i * 12;
      If (U16(n) = 3) And (U16(n + 6) = 6) Then Begin // Windows, UTF-16
        For j := 0 To U16(n + 8) Div 2 - 1 Do Begin
          aSize := U16(p + U16(p + 4) + U16(n + 10) + 2 * j);
          If chr(aSize And $7F) In ['A'..'Z', 'a'..'z', '0'..'9', '-'] Then result := result + chr(aSize And $7F);
        End;
        break;
      End;
    End;
  End;
  If result = '' Then result := 'Font';
End;

(*
 * Die Nummern der Zeichen bleiben gleich, von den nicht benutzten fehlt nur die Form
 *)
Function TPDFFont.Subset: TBytes;
Const
  Names: Array[0..9] Of String = ('cvt ', 'fpgm', 'glyf', 'head', 'hhea', 'hmtx', 'loca', 'maxp', 'prep', ''); // Alphabetisch
Var
  Keep: Array Of Boolean;
  Loca, Glyf: TBytes;
  Parts: Array[0..8] Of TBytes;

  Procedure Put16(Var aData: TBytes; aPos, aValue: Integer);
  Begin
    aData[aPos] := (aValue Shr 8) And $FF;
    aData[aPos + 1] := aValue And $FF;
  End;

  Procedure Put32(Var aData: TBytes; aPos: Integer; aValue: Cardinal);
  Begin
    Put16(aData, aPos, aValue Shr 16);
    Put16(aData, aPos + 2, aValue And $FFFF);
  End;

  Procedure KeepGlyph(aGlyph: Integer);
  Var
    p, Flags: Integer;
  Begin
    If (aGlyph >= fGlyphCount) Or Keep[aGlyph] Then exit;
    Keep[aGlyph] := true;
    If GlyphPos(aGlyph + 1) <= GlyphPos(aGlyph) Then exit;
    p := fGlyf + GlyphPos(aGlyph);
    If S16(p) >= 0 Then exit;
    // Aus anderen zusammengesetzt, z.B. Ä
    p := p + 10;
    Repeat
      Flags := U16(p);
      KeepGlyph(U16(p + 2));
      p := p + 6;
      If Flags And 1 <> 0 Then p := p + 2;
      If Flags And 8 <> 0 Then p := p + 2
      Else If Flags And $40 <> 0 Then p := p + 4
      Else If Flags And $80 <> 0 Then p := p + 8;
    Until Flags And $20 = 0;
  End;

  Function CheckSum(Const aData: TBytes): Cardinal;
  Var
    k: Integer;
    Sum: QWord;
  Begin
    Sum := 0;
    For k := 0 To high(aData) Do Sum := (Sum + QWord(aData[k]) Shl (8 * (3 - k Mod 4))) And $FFFFFFFF;
    result := Sum;
  End;

Var
  i, n, p, aSize, aCount, aLog: Integer;
Begin
  result := Nil;
  Keep := Nil;
  Loca := Nil;
  Glyf := Nil;
  setlength(Keep, fGlyphCount);
  For i := 0 To high(Keep) Do Keep[i] := false;
  KeepGlyph(0);
  For i := 0 To high(fUsed) Do Begin
    If fUsed[i] <> 0 Then KeepGlyph(i);
  End;
  // Immer das lange Format
  setlength(Loca, 4 * (fGlyphCount + 1));
  n := 0;
  For i := 0 To fGlyphCount - 1 Do Begin
    Put32(Loca, 4 * i, n);
    aSize := GlyphPos(i + 1) - GlyphPos(i);
    If Keep[i] And (aSize > 0) Then Begin
      If Int64(fGlyf) + GlyphPos(i) + aSize > length(fData) Then Raise EPDFError.Create('The font is damaged.');
      setlength(Glyf, n + (aSize + 3) And Not 3);
      FillChar(Glyf[n], length(Glyf) - n, 0);
      Move(fData[fGlyf + GlyphPos(i)], Glyf[n], aSize);
      n := length(Glyf);
    End;
  End;
  Put32(Loca, 4 * fGlyphCount, n);
  aCount := 0;
  For i := 0 To high(Parts) Do Begin
    Parts[i] := Nil;
    If Names[i] = 'glyf' Then Parts[i] := Glyf
    Else If Names[i] = 'loca' Then Parts[i] := Loca
    Else Begin
      p := Table(Names[i], aSize);
      If (p <> -1) And (aSize > 0) Then Parts[i] := copy(fData, p, aSize);
    End;
    If Names[i] = 'head' Then Begin
      Put32(Parts[i], 8, 0);
      Put16(Parts[i], 50, 1);
    End;
    If length(Parts[i]) > 0 Then inc(aCount);
  End;
  // Kopf und Tabellenverzeichnis
  aLog := 0;
  While 2 Shl aLog <= aCount Do inc(aLog);
  setlength(result, 12 + 16 * aCount);
  Put32(result, 0, $00010000);
  Put16(result, 4, aCount);
  Put16(result, 6, 16 Shl aLog);
  Put16(result, 8, aLog);
  Put16(result, 10, 16 * aCount - 16 Shl aLog);
  n := 0;
  For i := 0 To high(Parts) Do Begin
    aSize := length(Parts[i]);
    If aSize = 0 Then Continue;
    For p := 1 To 4 Do result[12 + 16 * n + p - 1] := ord(Names[i][p]);
    Put32(result, 12 + 16 * n + 4, CheckSum(Parts[i]));
    Put32(result, 12 + 16 * n + 8, length(result));
    Put32(result, 12 + 16 * n + 12, aSize);
    p := length(result);
    setlength(result, p + (aSize + 3) And Not 3);
    FillChar(result[p], length(result) - p, 0);
    Move(Parts[i][0], result[p], aSize);
    inc(n);
  End;
End;

{ TPDFPage }

Constructor TPDFPage.Create(aWidth, aHeight: Single);
Begin
  Inherited Create;
  Width := aWidth;
  Height := aHeight;
  fContent := TMemoryStream.Create;
  fLinks := Nil;
End;

Destructor TPDFPage.Destroy;
Begin
  fContent.Free;
  Inherited Destroy;
End;

{ TPDFWriter }

Constructor TPDFWriter.Create;
Var
  b: Boolean;
  s: String;
  Skip: TStringList;
Begin
  Inherited Create;
  fPages := TObjectList.Create(true);
  fTargets := TStringList.Create;
  fTargets.OwnsObjects := true;
  fTargets.CaseSensitive := true;
  fTargets.UseLocale := false;
  fTargets.Sorted := true;
  fPage := Nil;
  fBookmarks := Nil;
  Skip := TStringList.Create;
  Try
    For b In Boolean Do Begin
      Repeat
        s := FindFontFile(b, Skip);
        If s = '' Then Raise EPDFError.Create('Could not find a font for the PDF file, please install "Liberation Sans" or "DejaVu Sans".');
        Try
          fFonts[b] := TPDFFont.Create(s);
        Except
          Skip.Add(s); // Beschädigt oder ein anderes Format, dann eben die nächste
        End;
      Until assigned(fFonts[b]);
    End;
  Finally
    Skip.Free;
  End;
End;

Destructor TPDFWriter.Destroy;
Begin
  fFonts[false].Free;
  fFonts[true].Free;
  fTargets.Free;
  fPages.Free;
  Inherited Destroy;
End;

Function TPDFWriter.GetPage(Index: Integer): TPDFPage;
Begin
  result := TPDFPage(fPages[Index]);
End;

Function TPDFWriter.GetPageCount: Integer;
Begin
  result := fPages.Count;
End;

Procedure TPDFWriter.Emit(Const s: String);
Begin
  If s <> '' Then fPage.fContent.WriteBuffer(s[1], length(s));
  fPage.fContent.WriteByte(10);
End;

Function TPDFWriter.AddPage(aWidth, aHeight: Single; aIndex: Integer
  ): TPDFPage;
Begin
  result := TPDFPage.Create(EnsureRange(aWidth, 3, PDFMaxPageSize), EnsureRange(aHeight, 3, PDFMaxPageSize));
  If aIndex < 0 Then Begin
    fPages.Add(result);
  End
  Else Begin
    fPages.Insert(aIndex, result);
  End;
  fPage := result;
End;

Procedure TPDFWriter.SelectPage(aPage: TPDFPage);
Begin
  fPage := aPage;
End;

Procedure TPDFWriter.FillRect(aLeft, aTop, aRight, aBottom: Single;
  aColor: TColor);
Begin
  Emit(ColorToPDF(aColor) + 'rg ' + PointToPDF(aLeft, fPage.Height - aBottom) + PointToPDF(aRight - aLeft, aBottom - aTop) + 're f');
End;

Procedure TPDFWriter.Line(x1, y1, x2, y2: Single; aColor: TColor;
  aWidth: Single; aDashed: Boolean);
Var
  s: String;
Begin
  s := ColorToPDF(aColor) + 'RG ' + FloatToPDF(aWidth) + ' w ';
  If aDashed Then s := s + '[4 3] 0 d ';
  s := s + PointToPDF(x1, fPage.Height - y1) + 'm ' + PointToPDF(x2, fPage.Height - y2) + 'l S';
  If aDashed Then s := s + ' [] 0 d';
  Emit(s);
End;

Procedure TPDFWriter.Text(x, aBaseLine: Single; Const aText: String;
  aSize: Single; aBold: Boolean; aColor: TColor);
Var
  s: String;
Begin
  s := CleanText(aText);
  If s = '' Then exit;
  Emit('BT ' + ColorToPDF(aColor) + 'rg /F' + inttostr(ord(aBold)) + ' ' + FloatToPDF(aSize) + ' Tf ' + PointToPDF(x, fPage.Height - aBaseLine) + 'Td <' + fFonts[aBold].Encode(s) + '> Tj ET');
End;

Function TPDFWriter.TextWidth(Const aText: String; aSize: Single; aBold: Boolean
  ): Single;
Begin
  result := fFonts[aBold].TextWidth(CleanText(aText), aSize);
End;

Procedure TPDFWriter.Draw(Const aDrawing: TDrawing; aLeft, aTop, aScale: Single
  );

  Function RectPath(Const aItem: TDrawItem): String;
  Var
    l, t, r, b, c, k: Single;
  Begin
    l := min(aItem.Points[0].x, aItem.Points[1].x);
    r := max(aItem.Points[0].x, aItem.Points[1].x);
    t := min(aItem.Points[0].y, aItem.Points[1].y);
    b := max(aItem.Points[0].y, aItem.Points[1].y);
    c := min(aItem.Radius, min(r - l, b - t) / 2);
    If c <= 0 Then exit(PointToPDF(l, t) + PointToPDF(r - l, b - t) + 're ');
    k := c * (1 - Kappa);
    result := PointToPDF(l + c, t) + 'm ' + PointToPDF(r - c, t) + 'l '
      + PointToPDF(r - k, t) + PointToPDF(r, t + k) + PointToPDF(r, t + c) + 'c ' + PointToPDF(r, b - c) + 'l '
      + PointToPDF(r, b - k) + PointToPDF(r - k, b) + PointToPDF(r - c, b) + 'c ' + PointToPDF(l + c, b) + 'l '
      + PointToPDF(l + k, b) + PointToPDF(l, b - k) + PointToPDF(l, b - c) + 'c ' + PointToPDF(l, t + c) + 'l '
      + PointToPDF(l, t + k) + PointToPDF(l + k, t) + PointToPDF(l + c, t) + 'c h ';
  End;

  Function EllipsePath(Const aItem: TDrawItem): String;
  Var
    x, y, rx, ry: Single;
  Begin
    x := (aItem.Points[0].x + aItem.Points[1].x) / 2;
    y := (aItem.Points[0].y + aItem.Points[1].y) / 2;
    rx := abs(aItem.Points[1].x - aItem.Points[0].x) / 2;
    ry := abs(aItem.Points[1].y - aItem.Points[0].y) / 2;
    result := PointToPDF(x + rx, y) + 'm '
      + PointToPDF(x + rx, y + ry * Kappa) + PointToPDF(x + rx * Kappa, y + ry) + PointToPDF(x, y + ry) + 'c '
      + PointToPDF(x - rx * Kappa, y + ry) + PointToPDF(x - rx, y + ry * Kappa) + PointToPDF(x - rx, y) + 'c '
      + PointToPDF(x - rx, y - ry * Kappa) + PointToPDF(x - rx * Kappa, y - ry) + PointToPDF(x, y - ry) + 'c '
      + PointToPDF(x + rx * Kappa, y - ry) + PointToPDF(x + rx, y - ry * Kappa) + PointToPDF(x + rx, y) + 'c h ';
  End;

Var
  i, j: Integer;
  s: String;
  w, a, x, y, Stretch: Single;
  p: PDrawItem;
  View: TDrawRect; // Der sichtbare Teil der Zeichnung
Begin
  View := DrawRect(-aLeft / aScale, -aTop / aScale, (fPage.Width - aLeft) / aScale, (fPage.Height - aTop) / aScale);
  // In der Zeichnung zeigt die y-Achse nach unten
  Emit('q ' + FloatToPDF(aScale, 8) + ' 0 0 ' + FloatToPDF(-aScale, 8) + ' ' + PointToPDF(aLeft, fPage.Height - aTop) + 'cm');
  For i := 0 To aDrawing.Count - 1 Do Begin
    p := aDrawing.Items[i];
    // Auf einem Blatt eines Posters ist nur ein kleiner Teil zu sehen
    If (p^.Bounds.Right < View.Left) Or (p^.Bounds.Left > View.Right) Or (p^.Bounds.Bottom < View.Top) Or (p^.Bounds.Top > View.Bottom) Then Continue;
    If p^.Kind = dkText Then Begin
      w := fFonts[p^.Bold].TextWidth(p^.Text, p^.Size);
      // Die Zeichnung wurde mit der Schrift des Bildschirms ausgemessen, ist die hier breiter wird sie gestaucht
      Stretch := 1;
      If (w > p^.TextWidth) And (p^.TextWidth > 0) Then Stretch := p^.TextWidth / w;
      w := w * Stretch;
      a := 0;
      If p^.Align = daCenter Then a := w / 2;
      If p^.Align = daRight Then a := w;
      s := 'BT ' + ColorToPDF(p^.Fill) + 'rg /F' + inttostr(ord(p^.Bold)) + ' ' + FloatToPDF(p^.Size) + ' Tf ';
      If Stretch < 1 Then s := s + FloatToPDF(Stretch * 100) + ' Tz ';
      x := p^.Points[0].x;
      y := p^.Points[0].y;
      If p^.Vertical Then Begin
        s := s + '0 -1 -1 0 ' + PointToPDF(x + p^.Size * 0.35, y + a);
      End
      Else Begin
        s := s + '1 0 0 -1 ' + PointToPDF(x - a, y + p^.Size * 0.35);
      End;
      s := s + 'Tm <' + fFonts[p^.Bold].Encode(p^.Text) + '> Tj ';
      If Stretch < 1 Then s := s + '100 Tz ';
      Emit(s + 'ET');
    End
    Else Begin
      s := '';
      If p^.Fill <> clNone Then s := s + ColorToPDF(p^.Fill) + 'rg ';
      If p^.Stroke <> clNone Then s := s + ColorToPDF(p^.Stroke) + 'RG ' + FloatToPDF(p^.Width) + ' w ';
      If p^.Dashed Then s := s + '[6 4] 0 d ';
      Case p^.Kind Of
        dkRect: s := s + RectPath(p^);
        dkEllipse: s := s + EllipsePath(p^);
        dkCurve: Begin
            s := s + PointToPDF(p^.Points[0].x, p^.Points[0].y) + 'm ';
            For j := 1 To 3 Do s := s + PointToPDF(p^.Points[j].x, p^.Points[j].y);
            s := s + 'c ';
          End;
      Else Begin
          s := s + PointToPDF(p^.Points[0].x, p^.Points[0].y) + 'm ';
          For j := 1 To high(p^.Points) Do s := s + PointToPDF(p^.Points[j].x, p^.Points[j].y) + 'l ';
          If p^.Kind = dkPolygon Then s := s + 'h ';
        End;
      End;
      If (p^.Fill <> clNone) And (p^.Stroke <> clNone) Then s := s + 'B'
      Else If p^.Fill <> clNone Then s := s + 'f'
      Else If p^.Stroke <> clNone Then s := s + 'S'
      Else s := s + 'n';
      If p^.Dashed Then s := s + ' [] 0 d';
      Emit(s);
    End;
  End;
  Emit('Q');
End;

Procedure TPDFWriter.PushClip(aLeft, aTop, aRight, aBottom: Single);
Begin
  Emit('q ' + PointToPDF(aLeft, fPage.Height - aBottom) + PointToPDF(aRight - aLeft, aBottom - aTop) + 're W n');
End;

Procedure TPDFWriter.PopClip;
Begin
  Emit('Q');
End;

Procedure TPDFWriter.AddTarget(Const aName: String; y: Single);
Var
  t: TTarget;
Begin
  If fTargets.IndexOf(aName) <> -1 Then exit;
  t := TTarget.Create;
  t.Page := fPage;
  t.y := y;
  fTargets.AddObject(aName, t);
End;

Function TPDFWriter.PageOfTarget(Const aTarget: String): Integer;
Var
  i: Integer;
Begin
  result := -1;
  i := fTargets.IndexOf(aTarget);
  If i <> -1 Then result := fPages.IndexOf((fTargets.Objects[i] As TTarget).Page);
End;

Procedure TPDFWriter.AddLink(aLeft, aTop, aRight, aBottom: Single;
  Const aTarget: String);
Begin
  setlength(fPage.fLinks, length(fPage.fLinks) + 1);
  fPage.fLinks[high(fPage.fLinks)].Area := DrawRect(aLeft, aTop, aRight, aBottom);
  fPage.fLinks[high(fPage.fLinks)].Target := aTarget;
End;

Procedure TPDFWriter.AddBookmark(aLevel: Integer; Const aCaption,
  aTarget: String);
Begin
  setlength(fBookmarks, length(fBookmarks) + 1);
  fBookmarks[high(fBookmarks)].Level := aLevel;
  fBookmarks[high(fBookmarks)].Caption := aCaption;
  fBookmarks[high(fBookmarks)].Target := aTarget;
End;

(*
 * Beschreibt den Farbraum sRGB (ICC Profil Version 2), ohne das sind die Farben in einer PDF/A Datei nicht eindeutig
 *)
Function CreateICCProfile: String;

  Function B16(aValue: Integer): String;
  Begin
    result := chr((aValue Shr 8) And $FF) + chr(aValue And $FF);
  End;

  Function B32(aValue: Int64): String;
  Begin
    result := B16((aValue Shr 16) And $FFFF) + B16(aValue And $FFFF);
  End;

  Function Fixed(aValue: Double): String;
  Begin
    result := B32(round(aValue * 65536));
  End;

  Function XYZ(x, y, z: Double): String;
  Begin
    result := 'XYZ '#0#0#0#0 + Fixed(x) + Fixed(y) + Fixed(z);
  End;

Const
  Names: Array[0..8] Of String = ('desc', 'cprt', 'wtpt', 'rXYZ', 'gXYZ', 'bXYZ', 'rTRC', 'gTRC', 'bTRC');
  Description = 'sRGB IEC61966-2.1';
  CurveSize = 1024;
Var
  Data: Array[0..8] Of String;
  i, p: Integer;
  v: Double;
  Tags, Body: String;
Begin
  Data[0] := 'desc'#0#0#0#0 + B32(length(Description) + 1) + Description + #0 + B32(0) + B32(0) + B16(0) + #0 + StringOfChar(#0, 67);
  Data[1] := 'text'#0#0#0#0'Public Domain'#0;
  Data[2] := XYZ(0.9642, 1, 0.8249);
  Data[3] := XYZ(0.4360747, 0.2225045, 0.0139322);
  Data[4] := XYZ(0.3850649, 0.7168786, 0.0971045);
  Data[5] := XYZ(0.1430804, 0.0606169, 0.7141733);
  Data[6] := 'curv'#0#0#0#0 + B32(CurveSize);
  For i := 0 To CurveSize - 1 Do Begin
    v := i / (CurveSize - 1);
    If v <= 0.04045 Then v := v / 12.92
    Else v := Power((v + 0.055) / 1.055, 2.4);
    Data[6] := Data[6] + B16(round(v * 65535));
  End;
  Data[7] := '';
  Data[8] := '';
  Tags := B32(length(Names));
  Body := '';
  p := 128 + 4 + 12 * length(Names);
  For i := 0 To high(Names) Do Begin
    If Data[i] = '' Then Begin // Alle 3 Farben benutzen die selbe Kurve
      Tags := Tags + Names[i] + copy(Tags, length(Tags) - 7, 8);
      Continue;
    End;
    Tags := Tags + Names[i] + B32(p + length(Body)) + B32(length(Data[i]));
    Body := Body + Data[i];
    While length(Body) Mod 4 <> 0 Do Body := Body + #0;
  End;
  result := B32(p + length(Body)) + #0#0#0#0 + B32($02100000) + 'mntrRGB XYZ '
    + B16(2020) + B16(1) + B16(1) + B16(0) + B16(0) + B16(0) + 'acsp' + StringOfChar(#0, 28)
    + Fixed(0.9642) + Fixed(1) + Fixed(0.8249) + StringOfChar(#0, 48) + Tags + Body;
End;

Procedure TPDFWriter.SaveToFile(Const aFilename: String);
Var
  Stream: TStream;
  Offsets: Array Of Int64;

  Procedure Put(Const s: String);
  Begin
    If s <> '' Then Stream.WriteBuffer(s[1], length(s));
  End;

  Function NewId: Integer; // Die Nummer 0 gibt es in PDF nicht
  Begin
    setlength(Offsets, length(Offsets) + 1);
    result := high(Offsets);
    Offsets[result] := 0;
  End;

  Procedure PutObject(aId: Integer; Const aContent: String);
  Begin
    Offsets[aId] := Stream.Position;
    Put(format('%d 0 obj', [aId]) + LF + aContent + LF + 'endobj' + LF);
  End;

  Procedure PutStream(aId: Integer; Const aDict: String; aData: Pointer; aSize: Integer; aCompress: Boolean = true);
  Var
    m: TMemoryStream;
    c: TCompressionStream;
  Begin
    m := TMemoryStream.Create;
    Try
      If aCompress Then Begin
        c := TCompressionStream.Create(zstream.clDefault, m);
        Try
          If aSize > 0 Then c.WriteBuffer(aData^, aSize);
        Finally
          c.Free;
        End;
      End
      Else Begin
        m.WriteBuffer(aData^, aSize);
      End;
      Offsets[aId] := Stream.Position;
      Put(format('%d 0 obj', [aId]) + LF + '<<' + aDict + '/Length ' + inttostr(m.Size));
      If aCompress Then Put('/Filter/FlateDecode');
      Put('>>' + LF + 'stream' + LF);
      Stream.CopyFrom(m, 0);
      Put(LF + 'endstream' + LF + 'endobj' + LF);
    Finally
      m.Free;
    End;
  End;

  Procedure PutText(aId: Integer; Const aDict, aText: String; aCompress: Boolean = true);
  Begin
    PutStream(aId, aDict, PChar(aText), length(aText), aCompress);
  End;

  Procedure PutFont(aFont: TPDFFont; aId: Integer);
  Var
    aName, w, Map, Part: String;
    k, n, p, aSize, Ascent, Descent, CapHeight, Descendant, Descriptor, FontFile, Unicode: Integer;
    u: UnicodeString;
    Data: TBytes;
    BBox: String;
  Begin
    Descendant := NewId;
    Descriptor := NewId;
    FontFile := NewId;
    Unicode := NewId;
    aName := 'FPCUND+' + aFont.PostScriptName;
    PutObject(aId, format('<</Type/Font/Subtype/Type0/BaseFont/%s/Encoding/Identity-H/DescendantFonts[%d 0 R]/ToUnicode %d 0 R>>', [aName, Descendant, Unicode]));
    w := '';
    Map := '';
    Part := '';
    n := 0;
    For k := 0 To high(aFont.fUsed) Do Begin
      If aFont.fUsed[k] = 0 Then Continue;
      w := w + format('%d[%d]', [k, aFont.GlyphWidth(k)]);
      u := UTF8ToUTF16(UnicodeToUTF8(aFont.fUsed[k]));
      Part := Part + '<' + IntToHex(k, 4) + '> <';
      For p := 1 To length(u) Do Part := Part + IntToHex(ord(u[p]), 4);
      Part := Part + '>' + LF;
      inc(n);
      If n = 100 Then Begin // Mehr dürfen nicht in einem Block stehen
        Map := Map + inttostr(n) + ' beginbfchar' + LF + Part + 'endbfchar' + LF;
        Part := '';
        n := 0;
      End;
    End;
    If n > 0 Then Map := Map + inttostr(n) + ' beginbfchar' + LF + Part + 'endbfchar' + LF;
    PutObject(Descendant, format('<</Type/Font/Subtype/CIDFontType2/BaseFont/%s/CIDSystemInfo<</Registry(Adobe)/Ordering(Identity)/Supplement 0>>/FontDescriptor %d 0 R/DW %d/W[%s]/CIDToGIDMap/Identity>>',
      [aName, Descriptor, aFont.GlyphWidth(0), w]));
    p := aFont.Table('head', aSize);
    BBox := '';
    For k := 0 To 3 Do BBox := BBox + inttostr(aFont.Scale(aFont.S16(p + 36 + 2 * k))) + ' ';
    p := aFont.Table('hhea', aSize);
    Ascent := aFont.Scale(aFont.S16(p + 4));
    Descent := aFont.Scale(aFont.S16(p + 6));
    CapHeight := Ascent;
    p := aFont.Table('OS/2', aSize);
    If (p <> -1) And (aSize >= 90) Then CapHeight := aFont.Scale(aFont.S16(p + 88));
    PutObject(Descriptor, format('<</Type/FontDescriptor/FontName/%s/Flags 32/FontBBox[%s]/ItalicAngle 0/Ascent %d/Descent %d/CapHeight %d/StemV 80/FontFile2 %d 0 R>>',
      [aName, trim(BBox), Ascent, Descent, CapHeight, FontFile]));
    Data := aFont.Subset;
    PutStream(FontFile, '/Length1 ' + inttostr(length(Data)), @Data[0], length(Data));
    PutText(Unicode, '', '/CIDInit /ProcSet findresource begin' + LF + '12 dict begin' + LF + 'begincmap' + LF +
      '/CIDSystemInfo <</Registry (Adobe) /Ordering (UCS) /Supplement 0>> def' + LF + '/CMapName /Adobe-Identity-UCS def' + LF + '/CMapType 2 def' + LF +
      '1 begincodespacerange' + LF + '<0000> <FFFF>' + LF + 'endcodespacerange' + LF + Map +
      'endcmap' + LF + 'CMapName currentdict /CMap defineresource pop' + LF + 'end' + LF + 'end');
  End;

Var
  PageIds, MarkIds: TIntegerDynArray;

  Function Destination(Const aTarget: String): String;
  Var
    k: Integer;
    t: TTarget;
  Begin
    result := '';
    k := fTargets.IndexOf(aTarget);
    If k = -1 Then exit;
    t := fTargets.Objects[k] As TTarget;
    result := format('/Dest[%d 0 R/XYZ 0 %s null]', [PageIds[fPages.IndexOf(t.Page)], FloatToPDF(t.Page.Height - t.y)]);
  End;

  Function Child(aIndex, aFrom, aStep: Integer): Integer; // Das nächste Lesezeichen der selben Ebene, -1 = keines
  Var
    k: Integer;
  Begin
    result := -1;
    k := aFrom;
    While (k >= 0) And (k <= high(fBookmarks)) Do Begin
      If fBookmarks[k].Level < fBookmarks[aIndex].Level Then exit;
      If fBookmarks[k].Level = fBookmarks[aIndex].Level Then exit(k);
      k := k + aStep;
    End;
  End;

Var
  Catalog, PagesId, InfoId, MetaId, IntentId, ICCId, OutlineId, i, j, k, n, aFirst, aLast, aCount, aId: Integer;
  FontIds: Array[Boolean] Of Integer;
  s, d, Annots, aDate, aXMPDate, aHash: String;
  t: TDateTime;
  Offset: Integer;
  b: Boolean;
Begin
  If fPages.Count = 0 Then Raise EPDFError.Create('The document has no pages.');
  t := Now;
  Offset := -GetLocalTimeOffset; // Minuten östlich von UTC
  If Offset < 0 Then s := '-' Else s := '+';
  aDate := FormatDateTime('"D:"yyyymmddhhnnss', t) + s + format('%.2d''%.2d''', [abs(Offset) Div 60, abs(Offset) Mod 60]);
  aXMPDate := FormatDateTime('yyyy"-"mm"-"dd"T"hh":"nn":"ss', t) + s + format('%.2d:%.2d', [abs(Offset) Div 60, abs(Offset) Mod 60]);
  Offsets := Nil;
  NewId; // 0
  Stream := TMemoryStream.Create; // Erst wenn alles geklappt hat wird eine vorhandene Datei ersetzt
  Try
    Put('%PDF-1.7' + LF + '%'#$E2#$E3#$CF#$D3 + LF);
    Catalog := NewId;
    PagesId := NewId;
    InfoId := NewId;
    MetaId := NewId;
    IntentId := NewId;
    ICCId := NewId;
    OutlineId := 0;
    For b In Boolean Do FontIds[b] := NewId;
    PageIds := Nil;
    setlength(PageIds, fPages.Count);
    For i := 0 To high(PageIds) Do PageIds[i] := NewId;
    // Seiten
    s := '';
    For i := 0 To fPages.Count - 1 Do Begin
      s := s + format('%d 0 R ', [PageIds[i]]);
      Annots := '';
      For j := 0 To high(Pages[i].fLinks) Do Begin
        With Pages[i].fLinks[j] Do Begin
          d := Destination(Target);
          If d = '' Then Continue;
          aId := NewId;
          PutObject(aId, format('<</Type/Annot/Subtype/Link/F 4/Border[0 0 0]/Rect[%s%s]%s>>', [PointToPDF(Area.Left, Pages[i].Height - Area.Bottom), PointToPDF(Area.Right, Pages[i].Height - Area.Top), d]));
          Annots := Annots + format('%d 0 R ', [aId]);
        End;
      End;
      If Annots <> '' Then Annots := '/Annots[' + Annots + ']';
      aId := NewId;
      PutStream(aId, '', Pages[i].fContent.Memory, Pages[i].fContent.Size);
      PutObject(PageIds[i], format('<</Type/Page/Parent %d 0 R/MediaBox[0 0 %s]/Resources<</Font<</F0 %d 0 R/F1 %d 0 R>>>>/Contents %d 0 R%s>>',
        [PagesId, trim(PointToPDF(Pages[i].Width, Pages[i].Height)), FontIds[false], FontIds[true], aId, Annots]));
    End;
    PutObject(PagesId, format('<</Type/Pages/Count %d/Kids[%s]>>', [fPages.Count, trim(s)]));
    // Lesezeichen
    If length(fBookmarks) > 0 Then Begin
      OutlineId := NewId;
      MarkIds := Nil;
      setlength(MarkIds, length(fBookmarks));
      For i := 0 To high(MarkIds) Do MarkIds[i] := NewId;
      aFirst := 0;
      aLast := 0;
      aCount := 0;
      For i := 0 To high(fBookmarks) Do Begin
        If fBookmarks[i].Level = 0 Then Begin
          aLast := i;
          inc(aCount);
        End;
        // Der Vorgänger mit der nächst höheren Ebene ist der Besitzer
        k := i - 1;
        While (k >= 0) And (fBookmarks[k].Level >= fBookmarks[i].Level) Do dec(k);
        s := '<</Title' + StringToPDF(fBookmarks[i].Caption);
        If k = -1 Then s := s + format('/Parent %d 0 R', [OutlineId])
        Else s := s + format('/Parent %d 0 R', [MarkIds[k]]);
        k := Child(i, i - 1, -1);
        If k <> -1 Then s := s + format('/Prev %d 0 R', [MarkIds[k]]);
        k := Child(i, i + 1, 1);
        If k <> -1 Then s := s + format('/Next %d 0 R', [MarkIds[k]]);
        // Kinder, am Anfang zugeklappt
        If (i < high(fBookmarks)) And (fBookmarks[i + 1].Level > fBookmarks[i].Level) Then Begin
          n := 0;
          k := i + 1;
          j := k;
          While k <> -1 Do Begin
            inc(n);
            j := k;
            k := Child(k, k + 1, 1);
          End;
          s := s + format('/First %d 0 R/Last %d 0 R/Count %d', [MarkIds[i + 1], MarkIds[j], -n]);
        End;
        PutObject(MarkIds[i], s + Destination(fBookmarks[i].Target) + '>>');
      End;
      PutObject(OutlineId, format('<</Type/Outlines/First %d 0 R/Last %d 0 R/Count %d>>', [MarkIds[aFirst], MarkIds[aLast], aCount]));
    End;
    For b In Boolean Do PutFont(fFonts[b], FontIds[b]);
    // Beschreibung
    PutObject(InfoId, format('<</Title%s/Creator%s/Producer%s/CreationDate(%s)/ModDate(%s)>>', [StringToPDF(Title), StringToPDF(Creator), StringToPDF(Creator), aDate, aDate]));
    s := '<?xpacket begin="'#$EF#$BB#$BF'" id="W5M0MpCehiHzreSzNTczkc9d"?>' + LF
      + '<x:xmpmeta xmlns:x="adobe:ns:meta/"><rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#">' + LF
      + '<rdf:Description rdf:about="" xmlns:pdfaid="http://www.aiim.org/pdfa/ns/id/"><pdfaid:part>2</pdfaid:part><pdfaid:conformance>B</pdfaid:conformance></rdf:Description>' + LF
      + '<rdf:Description rdf:about="" xmlns:dc="http://purl.org/dc/elements/1.1/"><dc:format>application/pdf</dc:format><dc:title><rdf:Alt><rdf:li xml:lang="x-default">' + XMLText(Title) + '</rdf:li></rdf:Alt></dc:title></rdf:Description>' + LF
      + '<rdf:Description rdf:about="" xmlns:xmp="http://ns.adobe.com/xap/1.0/"><xmp:CreatorTool>' + XMLText(Creator) + '</xmp:CreatorTool><xmp:CreateDate>' + aXMPDate + '</xmp:CreateDate><xmp:ModifyDate>' + aXMPDate + '</xmp:ModifyDate></rdf:Description>' + LF
      + '<rdf:Description rdf:about="" xmlns:pdf="http://ns.adobe.com/pdf/1.3/"><pdf:Producer>' + XMLText(Creator) + '</pdf:Producer></rdf:Description>' + LF
      + '</rdf:RDF></x:xmpmeta>' + LF + '<?xpacket end="w"?>';
    PutText(MetaId, '/Type/Metadata/Subtype/XML', s, false); // Muss ohne PDF Software lesbar sein
    PutText(ICCId, '/N 3', CreateICCProfile);
    PutObject(IntentId, format('<</Type/OutputIntent/S/GTS_PDFA1/OutputConditionIdentifier(sRGB IEC61966-2.1)/Info(sRGB IEC61966-2.1)/DestOutputProfile %d 0 R>>', [ICCId]));
    s := format('<</Type/Catalog/Pages %d 0 R/Metadata %d 0 R/OutputIntents[%d 0 R]/ViewerPreferences<</DisplayDocTitle true>>', [PagesId, MetaId, IntentId]);
    If OutlineId <> 0 Then s := s + format('/Outlines %d 0 R/PageMode/UseOutlines', [OutlineId]);
    PutObject(Catalog, s + '>>');
    // Inhaltsverzeichnis der Datei
    aHash := uppercase(MD5Print(MD5String(Title + aDate + inttostr(Stream.Size))));
    n := Stream.Position;
    s := 'xref' + LF + format('0 %d', [length(Offsets)]) + LF + '0000000000 65535 f ' + LF;
    For i := 1 To high(Offsets) Do s := s + format('%.10d 00000 n ', [Offsets[i]]) + LF;
    Put(s + format('trailer' + LF + '<</Size %d/Root %d 0 R/Info %d 0 R/ID[<%s><%s>]>>' + LF + 'startxref' + LF + '%d' + LF + '%%%%EOF' + LF,
      [length(Offsets), Catalog, InfoId, aHash, aHash, n]));
    (Stream As TMemoryStream).SaveToFile(aFilename);
  Finally
    Stream.Free;
  End;
End;

End.

