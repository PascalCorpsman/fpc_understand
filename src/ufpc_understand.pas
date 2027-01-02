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
Unit ufpc_understand;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Graphics, IniFiles, uDOMXML, ufpcparser;

Const
  Default_ProjectName = 'New Project';
  Default_CCLevelGood = 10;
  Default_CCLevelGoodColor = TColor($0050A04C); // Grün
  Default_CCLevelModerate = 20;
  Default_CCLevelModerateColor = TColor($0037C0F2); // Gelb
  Default_CCLevelComplex = 50;
  Default_CCLevelComplexColor = TColor($002C76E8); // Orange
  Default_CCLevelUnstableColor = TColor($001A1CA8); // Dunkelrot
  Default_BoarderForLargestFunction = 100;
  Default_BoarderForLargestFiles = 500;
  Default_BoarderForAverageMostComplexFiles = 1;
  Default_RiskMethodLines = 100;
  Default_RiskUnitLines = 2000;
  Default_RiskUnitMethods = 100;
  Default_RiskUsedBy = 10;
  Default_RiskCommentPercent = 5;

Type

  TRemoveResult = (rrRemoved, rrdeactivated, rrError);

  TProjectFileInfo = Record
    Filename: String; // Relativer Dateiname
    FileInfo: TFileInfo;
    Methods: TProcInfos;
    // Siehe AssignUnitNames
    UnitName: String; // Im Projekt eindeutig, normalerweise der Name der Unit, gibt es diesen mehrfach der relative Dateiname
    UsesNames: TStringArray; // Wie FileInfo.aUses, aber Units des Projektes stehen mit ihrem UnitName drin
    ImplementationUsesNames: TStringArray; // Wie FileInfo.aImplementationUses, ..
  End;

  TProjectFilesInfo = Array Of TProjectFileInfo;

  TGeneral = Record
    ProjectName: String; // Zum Anzeigen in der Caption
  End;

  TProjectFile = Record
    FromLPI: Boolean;
    FromFolder: Boolean; // Wurde beim Durchsuchen des Projektordners gefunden
    Enabled: Boolean;
    FileName: String; // Relativer Dateiname
  End;

  TFileList = Array Of TProjectFile;

  TProjectSearchPath = Record
    FromLPI: Boolean;
    FromFolder: Boolean; // Wurde beim Durchsuchen des Projektordners gefunden
    Path: String;
  End;

  TPathList = Array Of TProjectSearchPath;

  TFiles = Record
    LPISource: String;
    RootFolder: String; // Endet immer auf Pathdelim
    ScanFolder: Boolean; // True = Alle Pascal Dateien in RootFolder (und dessen Unterordnern) gehören zum Projekt
    Files: TFileList;
  End;

  // https://en.wikipedia.org/wiki/Cyclomatic_complexity
  TCCColors = Record
    LevelGood: integer; // 1 - 10 Simple procedure, little risk
    ColorGood: TColor;
    LevelModerate: Integer; // 11 - 20 More complex, moderate risk
    ColorModerate: TColor;
    LevelComplex: Integer; // 21 - 50 Complex, high risk
    ColorComplex: TColor;
    ColorUnstable: TColor; // > 50 Untestable code, very high risk
  End;

  TChartStatisticSettings = Record
    BoarderForMostComplexFunction: integer; // Eine Funktion muss eine größere CC als X haben um in die Statistik mit aufgenommen zu werden
    BoarderForLargestFunction: Integer; // Eine Funktion muss mehr als X Zeilen haben um in die Statistik mit aufgenommen zu werden
    BoarderForLargestFiles: integer; // Eine Datei muss mehr als X Zeilen haben um in die Statistik mit aufgenommen zu werden
    BoarderForAverageMostComplexFiles: integer; // Der Durchschnitt aller Methoden in einer Datei muss größer diesem Wert liegen um Berücksichtigt zu werden
  End;

  TLineComment = Record
    Line: integer;
    Filename: String;
    Comment: String;
  End;

  TLineComments = Array Of TLineComment;

  (*
   * Ab wann etwas als Risiko gilt, die Grenzen für die CC stehen in TCCColors
   *)
  TRiskSettings = Record
    MethodLines: Integer; // Zeilen einer Methode
    UnitLines: Integer; // Zeilen einer Unit
    UnitMethods: Integer; // Anzahl der Methoden einer Unit
    UsedBy: Integer; // Ab so vielen Benutzern ist eine Unit "zentral"
    CommentPercent: Integer; // Weniger Kommentar ist bei komplexem Code zu wenig
  End;

  (*
   * Ein Risiko das der User bewusst hin nimmt
   *)
  TAcceptedRisk = Record
    Id: String; // Siehe TRisk.Id
    Level: Integer; // Die Stufe die akzeptiert wurde, wird es schlimmer taucht das Risiko wieder auf
    Reason: String;
  End;

  TAcceptedRisks = Array Of TAcceptedRisk;

  { TProject }

  TProject = Class
  private
    fLineComments: TLineComments;
    fAcceptedRisks: TAcceptedRisks;

    fGeneral: TGeneral;
    fFiles: TFiles;
    FSearchPaths: TPathList;
    (*
     * Wird nicht gespeichert.
     *)
    fFilename: String; // Der Dateiname in dem die Projekteinstellungen gespeichert wurden
    fChanged: Boolean;
    fCCColors: TCCColors;
    Function GetSearchPaths: TPathList;
    Procedure SetCCColors(AValue: TCCColors);
    Procedure SetFiles(AValue: TFileList);
    Procedure SetLPISource(AValue: String);
    Procedure SetName(AValue: String);
    Procedure SetRootFolder(AValue: String);
    Procedure SetScanFolder(AValue: Boolean);
  public
    ChartStatisticSettings: TChartStatisticSettings;
    RiskSettings: TRiskSettings;
    Property CCColors: TCCColors read fCCColors write SetCCColors;
    (*
     * General
     *)
    Property Name: String read fGeneral.ProjectName write SetName;

    (*
     * Files
     *)
    Property RootFolder: String read fFiles.RootFolder write SetRootFolder;
    Property LPISource: String read fFiles.LPISource write SetLPISource;
    Property ScanFolder: Boolean read fFiles.ScanFolder write SetScanFolder;
    Property Files: TFileList read fFiles.Files write SetFiles;
    Property SearchPaths: TPathList read GetSearchPaths write FSearchPaths; // relativ zu Rootfolder

    (*
     * For Internal Use
     *)
    Property FileName: String read fFilename;
    Property Changed: Boolean read fChanged;

    Constructor Create(); virtual;
    Destructor Destroy(); override;

    Procedure Clear;
    Procedure Assign(Const Source: TProject); // Erzeugt eine unabhängige Kopie

    Procedure RemoveLineComment(aFilename: String; line: Integer);
    Procedure SetLineComment(aFilename: String; line: Integer; Comment: String);
    Function GetLineComments(): TLineComments;

    Procedure AcceptRisk(Const aId: String; aLevel: Integer; Const aReason: String);
    Procedure RevokeRisk(Const aId: String);
    Property AcceptedRisks: TAcceptedRisks read fAcceptedRisks;

    Function LoadFromFile(aFilename: String; aSilent: Boolean = false): boolean; // aSilent = Exception anstatt einer Rückfrage
    Procedure SaveToFile(aFilename: String);
    Procedure Change(); // Setzen des Changed Flags
    Procedure NotChanged(); // Löschen des Changed Flags
  End;

  (*
   * In:
   *    RootFolder:
   *    LPIFile   :
   *    FileList  : Absolute Dateiliste
   *    FolderFiles: Die beim Durchsuchen des Projektordners gefundenen Dateien (absolut), Nil = Projekt ohne ScanFolder
   * Out:
   *    Absolute" Dateliste
   *)
Function GetFileList(RootFolder, LPIFile: String; FileList: TFileList; FolderFiles: TStrings): TFileList;

(*
 * In:
 *    RootFolder:
 *    LPIFile   :
 *    PathList  : Absolute Pfadliste
 *    FolderPaths: Die beim Durchsuchen des Projektordners gefundenen Ordner (absolut), Nil = Projekt ohne ScanFolder
 * Out:
 *    Absolute" Pfadliste
 *)
Function GetSearchPathList(RootFolder, LPIFile: String; PathList: TPathList; FolderPaths: TStrings): TPathList;

Function ConcatRelativePath(Const BaseName: String; Const RelativeName: String): String; // Gegenteil zu ExtractRelativePath

Function RelativeFileListToAbsoluteFileList(RootFolder: String; FileList: TFileList): TFileList;
Function RelativePathListToAbsolutePathList(RootFolder: String; PathList: TPathList): TPathList;

(*
 * Vergibt die eindeutigen Namen der Units und löst deren Uses auf.
 * Gibt es mehrere Units mit dem selben Namen, dann wird erst im eigenen Ordner und dann in den Suchpfaden gesucht,
 * hilft das auch nicht gewinnt die Unit die im Verzeichnisbaum am nächsten liegt.
 *    SearchPaths: Absolute Pfadliste
 * Result = Anzahl der Dateien, deren Name nicht eindeutig ist
 *)
Function AssignUnitNames(Var List: TProjectFilesInfo; Const RootFolder: String; Const SearchPaths: TPathList): Integer;

Function FilenameIsPascalUnit(Filename: String): Boolean; // True, bei .pas, .pp und .lpr

Function CCToLevel(Const Colors: TCCColors; CC: Integer): Integer; // Die Stufe in die CC fällt, 0 = gut .. 3 = sehr schlecht
Function CCToColor(Const Colors: TCCColors; CC: Integer): TColor; // Die Farbe der Stufe in die CC fällt
Function CCLevelToColor(Const Colors: TCCColors; Level: Integer): TColor;
Function CCLevelToString(Const Colors: TCCColors; Level: Integer): String; // z.B. "11 - 20 moderate risk"

Procedure Nop();

(*
 * Geht alle SearchPaths (die bereits OS-Absolut sein müssen) durch
 * und schaut ob Filename dort enthalten ist.
 * Bei Erfolg wird der erste Gültige Dateiname zurück gegeben, sonst ''
 *
 * Hat Filename keine Dateiendung werden die typischen FPC Dateieendungen "probiert"
 *)
Function SearchFileInSearchPaths(Const SearchPaths: TPathList; Filename: String): String;

// ----- Routinen zum Auslesen / verarbeiten einer Lazarus .lpi Datei ----------

(*
 * Repariert in einem Alten .lpi File die Durchnummerierung der "Units"
 *)
Procedure FixLPIUnitCounts(Const LPIFile: TDOMXML);

(*
 * 1.
 * Filename = Absoluter OS-Passender Dateiname -> wird passend in das .lpi File convertiert.
 * -1 = Fehler
 * sonst Index der Datei die eingefügt wurde
 * 2. ggf erweitern des Suchpfades
 *)
Function AddFileToLPIFile(Const LPIRoot: String; Const LPIFile: TDOMXML; Filename: String): integer;
(*
* 1.
* Filename = Absoluter OS-Passender Dateiname -> wird passend in das .lpi File convertiert.
* -1 = Fehler
* sonst Index der Datei die eingefügt wurde
* 2. ggf entfernen des Suchpfades
 *)
Function RemoveFileFromLPIFile(Const LPIRoot: String; Const LPIFile: TDOMXML; Filename: String): TRemoveResult;

(*
 * Gibt den Pathdelim zurück, oder OS.Pathdelim wenn keiner vorhanden ist.
 *)
Function GetPathDelimFromLPIFile(Const LPIFile: TDOMXML): String;

(*
 * Lesen / Schreiben von "IsPartOfProject" passend zur Version der .lpi Datei
 *)
Function GetIsPartOfProject(Const LPIFile: TDOMXML; Const UnitFile: TDomNode): Boolean;
Procedure SetIsPartOfProject(Const LPIFile: TDOMXML; Const UnitFile: TDomNode; Value: Boolean);

Function ExportCommentsAsCSV(Comments: TLineComments; Filename: String): Boolean;

// ----- Routinen zum Speichern ------------------------------------------------

(*
 * Schlägt das Speichern fehl (z.B. volle Platte) wird der alte Inhalt der Datei wieder hergestellt und die Exception weiter gereicht
 *)
Procedure SaveStreamToFile(Const Stream: TMemoryStream; Const Filename: String);
Procedure SaveLPIFile(Const LPIFile: TDOMXML; Const Filename: String);
Procedure SaveIniFile(ini: TIniFile); // ini wird dabei auf jeden Fall freigegeben

Implementation

Uses Dialogs, LazFileUtils, LazUTF8, LCLType, forms, math;

Procedure Nop;
Begin

End;

Function CCToLevel(Const Colors: TCCColors; CC: Integer): Integer;
Begin
  If CC <= Colors.LevelGood Then exit(0);
  If CC <= Colors.LevelModerate Then exit(1);
  If CC <= Colors.LevelComplex Then exit(2);
  result := 3;
End;

Function CCToColor(Const Colors: TCCColors; CC: Integer): TColor;
Begin
  result := CCLevelToColor(Colors, CCToLevel(Colors, CC));
End;

Function CCLevelToColor(Const Colors: TCCColors; Level: Integer): TColor;
Begin
  Case Level Of
    0: result := Colors.ColorGood;
    1: result := Colors.ColorModerate;
    2: result := Colors.ColorComplex;
  Else Begin
      result := Colors.ColorUnstable;
    End;
  End;
End;

Function CCLevelToString(Const Colors: TCCColors; Level: Integer): String;
Begin
  Case Level Of
    0: result := format('1 - %d little risk', [Colors.LevelGood]);
    1: result := format('%d - %d moderate risk', [Colors.LevelGood + 1, Colors.LevelModerate]);
    2: result := format('%d - %d high risk', [Colors.LevelModerate + 1, Colors.LevelComplex]);
  Else Begin
      result := format('> %d very high risk', [Colors.LevelComplex]);
    End;
  End;
End;

Function LoadOldContent(Const Filename: String): TMemoryStream;
Begin
  result := TMemoryStream.Create;
  If FileExists(Filename) Then result.LoadFromFile(Filename);
End;

Procedure SaveStreamToFile(Const Stream: TMemoryStream; Const Filename: String);
Var
  Old: TMemoryStream;
Begin
  Old := LoadOldContent(Filename);
  Try
    Try
      Stream.SaveToFile(Filename);
    Except
      If Old.Size > 0 Then Old.SaveToFile(Filename);
      Raise;
    End;
  Finally
    Old.Free;
  End;
End;

Procedure SaveLPIFile(Const LPIFile: TDOMXML; Const Filename: String);
Var
  m: TMemoryStream;
Begin
  m := TMemoryStream.Create;
  Try
    LPIFile.Indent := '  ';
    LPIFile.SaveToStream(m);
    SaveStreamToFile(m, Filename);
  Finally
    m.Free;
  End;
End;

Procedure SaveIniFile(ini: TIniFile);
Var
  Old: TMemoryStream;
  fn: String;
Begin
  fn := ini.FileName;
  Old := LoadOldContent(fn);
  Try
    Try
      Try
        ini.UpdateFile;
      Finally
        ini.Free; // Versucht nach einem Fehler noch mal zu speichern -> der alte Inhalt darf erst danach zurück
      End;
    Except
      If Old.Size > 0 Then Old.SaveToFile(fn);
      Raise;
    End;
  Finally
    Old.Free;
  End;
End;

Function DeSerialize(Value: String): String;
Var
  i, j: integer;
Begin
  // Optionales Entfernen der Anführenden "
  If length(Value) > 0 Then Begin
    If Value[1] = '"' Then Begin
      delete(Value, 1, 1);
      delete(Value, length(Value), 1);
    End;
  End;
  setlength(result, length(Value) * 2);
  j := 1;
  i := 1;
  While i <= length(value) Do Begin
    If value[i] = '#' Then Begin
      inc(i);
      If i > length(value) Then Begin
        Raise exception.create('Error invalid deserialize String "' + value + '"');
      End;
      Case Value[i] Of
        '#': Begin
            result[j] := '#';
            inc(j);
          End;
        '-': Begin
            result[j] := '"';
            inc(j);
          End;
        '+': Begin
{$IFDEF Windows}
            result[j] := LineEnding[1];
            result[j + 1] := LineEnding[2];
            inc(j, 2);
{$ELSE}
            result[j] := LineEnding;
            inc(j);
{$ENDIF}
          End
      Else Begin
          Raise exception.Create('Error "' + value[i] + '" Not known as deserialize param.');
        End;
      End;
      inc(i);
    End
    Else Begin
      result[j] := value[i];
      inc(i);
      inc(j);
    End;
  End;
  setlength(result, j - 1);
End;

Function Serialize(Const Value: String): String;
Var
  i: Integer;
Begin
  result := '"';
  For i := 1 To length(value) Do Begin
    Case value[i] Of
{$IFDEF Windows}
      #10: Begin // Das Muss Geschluckt werden
        End;
      #13: Begin
{$ELSE}
      LineEnding: Begin
{$ENDIF}
          result := result + '#+';
        End;
      '#': Begin
          result := result + '##';
        End;
      '"': Begin
          result := result + '#-';
        End
    Else Begin
        result := result + value[i];
      End;
    End;
  End;
  result := result + '"';
End;

Function GetOSIdentiferString(): String;
Begin
  Result := '';
{$IFDEF Linux}
  Result := 'Linux';
{$ENDIF}
{$IFDEF darwin}
  Result := 'Darwin';
{$ENDIF}
{$IFDEF Windows}
  Result := 'Windows';
{$ENDIF}
End;

Function SearchFileInSearchPaths(Const SearchPaths: TPathList;
  Filename: String): String;
Var
  i, j: Integer;
  fn: String;
  exts: TStringArray;
{$IFDEF LINUX}
  searchRec: TSearchRec;
  candidate: String;
{$ENDIF}
Begin
  result := '';
  fn := ExtractFileExt(Filename);
  exts := Nil;
  If fn = '' Then Begin
    setlength(exts, 3);
    exts[0] := '.pas';
    exts[1] := '.pp';
    exts[2] := '.lpr';
  End
  Else Begin
    setlength(exts, 1);
    exts[0] := fn;
    filename := ExtractFileNameWithoutExt(Filename);
  End;
  For i := 0 To high(SearchPaths) Do Begin
    For j := 0 To high(exts) Do Begin
      fn := IncludeTrailingPathDelimiter(SearchPaths[i].Path) + Filename + exts[j];
      If FileExists(fn) Then Begin
        result := fn;
        exit;
      End;
{$IFDEF LINUX}
      If FindFirst(IncludeTrailingPathDelimiter(SearchPaths[i].Path) + '*', faAnyFile, searchRec) = 0 Then Begin
        Repeat
          candidate := IncludeTrailingPathDelimiter(SearchPaths[i].Path) + searchRec.Name;
          If ((searchRec.Attr And faDirectory) = 0) And
            (CompareText(ExtractFileName(candidate), ExtractFileName(fn)) = 0) Then Begin
            result := candidate;
            FindClose(searchRec);
            exit;
          End;
        Until FindNext(searchRec) <> 0;
        FindClose(searchRec);
      End;
{$ENDIF}
    End;
  End;
End;

Function GetSearchPathsFromLPIFile(Const LPIFile: TDOMXML): TStringArray;
Var
  OtherUnitFiles: TDomNode;
  pDelim: String;
  i: Integer;
Begin
  OtherUnitFiles := lpiFile.DocumentElement.FindPath('CONFIG.CompilerOptions.SearchPaths.OtherUnitFiles');
  If assigned(OtherUnitFiles) Then Begin
    result := OtherUnitFiles.AttributeValue['Value'].Split(';');
  End;
  pDelim := GetPathDelimFromLPIFile(LPIFile);
  If PathDelim <> pDelim Then Begin
    For i := 0 To high(Result) Do Begin
      result[i] := StringReplace(result[i], pDelim, PathDelim, [rfReplaceAll]);
    End;
  End;
End;

Function GetSearchPathsFromLPIFile(Const LPIFileName: String): TStringArray;
Var
  lpiFile: TDOMXML;
Begin
  result := Nil;
  lpiFile := TDOMXML.Create;
  If Not lpiFile.LoadFromFile(LPIFileName) Then Begin
    lpiFile.free;
    exit;
  End;
  result := GetSearchPathsFromLPIFile(lpiFile);
  lpiFile.free;
End;

Function IsOldLPIFile(Const LPIFile: TDOMXML): Boolean;
Var
  units: TDomNode;
  i: Integer;
Begin
  result := false;
  units := lpiFile.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
  If Not assigned(units) Then Begin
    Raise exception.create('Not a .lpi file.');
  End;
  For i := 0 To units.AttributeCount - 1 Do Begin
    If Lowercase(units.Attribute[i].AttributeName) = 'count' Then Begin
      result := true;
      break;
    End;
  End;
End;

(*
 * Ab Version 13 gillt eine Datei ohne "IsPartOfProject" als Teil des Projektes, davor nicht.
 *)

Function LPIDefaultIsPartOfProject(Const LPIFile: TDOMXML): Boolean;
Var
  VersionNode: TDomNode;
Begin
  result := false;
  VersionNode := lpiFile.DocumentElement.FindPath('CONFIG.ProjectOptions.Version');
  If assigned(VersionNode) Then Begin
    result := strtointdef(VersionNode.AttributeValue['Value'], -1) >= 13;
  End;
End;

Function GetIsPartOfProject(Const LPIFile: TDOMXML; Const UnitFile: TDomNode): Boolean;
Var
  ip: TDomNode;
Begin
  ip := UnitFile.FindNode('IsPartOfProject');
  If assigned(ip) Then Begin
    result := lowercase(ip.AttributeValue['Value']) = 'true';
  End
  Else Begin
    result := LPIDefaultIsPartOfProject(LPIFile);
  End;
End;

Procedure SetIsPartOfProject(Const LPIFile: TDOMXML; Const UnitFile: TDomNode; Value: Boolean);
Var
  ip: TDomNode;
Begin
  ip := UnitFile.FindNode('IsPartOfProject');
  If (Not Value) And (Not LPIDefaultIsPartOfProject(LPIFile)) Then Begin
    ip.free; // So macht das Lazarus bis Version 12 auch
  End
  Else Begin
    If Not assigned(ip) Then ip := UnitFile.AddChild('IsPartOfProject', '');
    ip.AttributeValue['Value'] := BoolToStr(Value, 'True', 'False');
  End;
End;

Procedure FixLPIUnitCounts(Const LPIFile: TDOMXML);
Var
  index: Integer;
  units, unitfile: TDomNode;
Begin
  If Not IsOldLPIFile(LPIFile) Then exit;
  // Neu Durchnummerieren der Units und am Ende den Count Aktualisieren
  units := lpiFile.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
  unitfile := units.FirstChild;
  index := 0;
  While assigned(unitfile) Do Begin
    unitfile.NodeName := 'Unit' + inttostr(index);
    unitfile := units.NextSibling;
    inc(index);
  End;
  units.AttributeValue['Count'] := inttostr(index);
End;

Function AddFileToLPIFile(Const LPIRoot: String; Const LPIFile: TDOMXML;
  Filename: String): integer;
Var
  PDelim, FilePath, Value: String;
  units, unitfile, FilenameNode, CompilerOptions, Config,
    SearchPaths, OtherUnitFiles: TDomNode;
  spa: TStringArray;
  found: Boolean;
  i: Integer;
Begin
  // 1. Eintragen in die Liste der Dateien
  result := -1;
  If Not FileExists(Filename) Then Begin
    exit; // Da Stimmt was nicht
  End;
  Filename := ExtractRelativePath(IncludeTrailingPathDelimiter(LPIRoot), Filename);
  PDelim := GetPathDelimFromLPIFile(LPIFile);
  If PathDelim <> PDelim Then Begin
    Filename := StringReplace(Filename, PathDelim, PDelim, [rfReplaceAll]);
  End;
  units := lpiFile.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
  If Not assigned(units) Then Begin
    Raise exception.create('Not a .lpi file.');
  End;
  // Prüfen ob die Datei schon teil des Projectes ist, dann nicht einfügen, sondern nur "Freischalten"
  unitfile := units.FirstChild;
  result := 0;
  While assigned(unitfile) Do Begin
    If unitfile.FindNode('Filename').AttributeValue['Value'] = Filename Then Begin
      SetIsPartOfProject(LPIFile, unitfile, true);
      exit;
    End;
    unitfile := units.NextSibling;
    inc(result);
  End;
  // Noch nicht Teil -> Einfügen
  unitfile := units.AddChild('Unit', '');
  FilenameNode := unitfile.AddChild('Filename', '');
  FilenameNode.AddAttribute('Value', Filename);
  SetIsPartOfProject(LPIFile, unitfile, true);
  FixLPIUnitCounts(LPIFile);
  // 2. ggf. in die Suchpfade aufnehmen.
  FilePath := ExcludeTrailingPathDelimiter(ExtractFilePath(Filename));
  If FilePath <> '' Then Begin
    CompilerOptions := lpiFile.DocumentElement.FindPath('CONFIG.CompilerOptions');
    If Not assigned(CompilerOptions) Then Begin
      Config := lpiFile.DocumentElement.FindPath('CONFIG');
      If Not assigned(Config) Then Begin
        Raise exception.create('Is this a valid .lpi file ?');
      End;
      CompilerOptions := config.AddChild('CompilerOptions', '');
    End;
    SearchPaths := CompilerOptions.FindPath('SearchPaths');
    If Not assigned(SearchPaths) Then Begin
      SearchPaths := CompilerOptions.AddChild('SearchPaths', '');
    End;
    OtherUnitFiles := SearchPaths.FindPath('OtherUnitFiles');
    If Not assigned(OtherUnitFiles) Then Begin
      OtherUnitFiles := SearchPaths.AddChild('OtherUnitFiles', '');
    End;
    Value := OtherUnitFiles.AttributeValue['Value'];
    spa := value.Split(';');
    found := false;
    For i := 0 To high(spa) Do Begin
      If spa[i] = FilePath Then Begin
        found := true;
        break;
      End;
    End;
    If (Not found) And (id_yes = Application.MessageBox(
      pchar('Searchpath of "' + ExtractFileNameOnly(Filename) + '" is not in project, do you want to add it?'),
      'Question', MB_ICONQUESTION Or MB_YESNO)) Then Begin
      If value <> '' Then Begin
        value := value + ';';
      End;
      value := value + FilePath;
      OtherUnitFiles.AttributeValue['Value'] := Value;
    End;
  End;
End;

Function RemoveFileFromLPIFile(Const LPIRoot: String; Const LPIFile: TDOMXML;
  Filename: String): TRemoveResult;
Var
  units, unitfile, fn, OtherUnitFiles: TDomNode;
  PDelim, FilePath, fp, s: String;
  Found: Boolean;
  spa: TStringArray;
  index, i: Integer;
Begin
  result := rrError;
  // 0. Umrechnen des Dateinamens so wie er im .lpi File steht
  Filename := ExtractRelativePath(IncludeTrailingPathDelimiter(LPIRoot), Filename);
  PDelim := GetPathDelimFromLPIFile(LPIFile);
  If PathDelim <> PDelim Then Begin
    Filename := StringReplace(Filename, PathDelim, PDelim, [rfReplaceAll]);
  End;
  // 1. Suchen ob die Datei überhaupt im File ist
  units := lpiFile.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
  If Not assigned(units) Then Begin
    Raise exception.create('Not a .lpi file.');
  End;
  // Prüfen ob die Datei schon Teil des Projectes ist, dann nicht einfügen, sondern nur "Freischalten"
  unitfile := units.FirstChild;
  While assigned(unitfile) Do Begin
    If unitfile.FindNode('Filename').AttributeValue['Value'] = Filename Then Begin
      If GetIsPartOfProject(LPIFile, unitfile) Then Begin
        SetIsPartOfProject(LPIFile, unitfile, false); // Es bleibt drin, wird aber deaktiviert
        result := rrdeactivated;
      End
      Else Begin
        // Wir löschen das File aus dem Projekt weil es eh schon nicht mehr drin war
        unitfile.Free;
        result := rrRemoved;
      End;
      unitfile := Nil;
    End
    Else Begin
      unitfile := units.NextSibling;
    End;
  End;
  If result = rrError Then exit; // Die Datei war nicht drin -> Raus
  FixLPIUnitCounts(LPIFile);
  FilePath := ExcludeTrailingPathDelimiter(ExtractFilePath(Filename));
  If FilePath <> '' Then Begin
    // 1. Schauen ob dieser Pfad noch mal in irgend einer Datei vorkommt, wenn nein, dann die Frage auf entfernen.
    unitfile := units.FirstChild;
    Found := false;
    While assigned(unitfile) Do Begin
      fn := unitfile.FindNode('Filename');
      fp := ExcludeTrailingPathDelimiter(ExtractFilePath(fn.AttributeValue['Value']));
      unitfile := units.NextSibling;
      If FilePath = fp Then Begin
        found := true;
        unitfile := Nil;
      End;
    End;
    OtherUnitFiles := lpiFile.DocumentElement.FindPath('CONFIG.CompilerOptions.SearchPaths.OtherUnitFiles');
    If (Not found) And assigned(OtherUnitFiles) Then Begin
      //  Schauen ob FilePath in den Suchpfaden ist, wenn ja fragen ob er entfernt werden soll
      spa := OtherUnitFiles.AttributeValue['Value'].Split(';');
      index := -1;
      For i := 0 To high(spa) Do Begin
        If spa[i] = FilePath Then Begin
          index := i;
          break;
        End;
      End;
      If (index <> -1) And (id_yes = Application.MessageBox(pchar('Searchpath of "' +
        ExtractFileNameOnly(FileName) +
        '" not used anymore, remove it?'), 'Question', MB_ICONQUESTION Or MB_YESNO)) Then Begin
        s := '';
        For i := 0 To high(spa) Do Begin
          If i <> index Then Begin
            If s <> '' Then s := s + ';';
            s := s + spa[i];
          End;
        End;
        OtherUnitFiles.AttributeValue['Value'] := s;
      End;
    End;
  End;
End;

Function GetPathDelimFromLPIFile(Const LPIFile: TDOMXML): String;
Var
  PDelim: TDomNode;
Begin
  result := '/'; // Lazarus intern Default ist "/" = Linux Style
  PDelim := lpiFile.DocumentElement.FindPath('CONFIG.CompilerOptions.PathDelim');
  If assigned(PDelim) Then result := PDelim.AttributeValue['Value'];
End;

Function ExportCommentsAsCSV(Comments: TLineComments; Filename: String
  ): Boolean;
  Procedure QuickFilename(li, re: integer);
  Var
    l, r: Integer;
    p: String;
    h: TLineComment;
  Begin
    If Li < Re Then Begin
      // Achtung, das Pivotelement darf nur einam vor den While schleifen ausgelesen werden, danach nicht mehr !!
      p := Comments[Trunc((li + re) / 2)].Filename; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareStr(Comments[l].Filename, p) < 0 Do
          inc(l);
        While CompareStr(Comments[r].Filename, p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := Comments[l];
          Comments[l] := Comments[r];
          Comments[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      QuickFilename(li, r);
      QuickFilename(l, re);
    End;
  End;

  Procedure QuickLines(li, re: integer);
  Var
    l, r, p: Integer;
    h: TLineComment;
  Begin
    If Li < Re Then Begin
      // Achtung, das Pivotelement darf nur einam vor den While schleifen ausgelesen werden, danach nicht mehr !!
      p := Comments[Trunc((li + re) / 2)].Line; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While Comments[l].Line < p Do
          inc(l);
        While Comments[r].Line > p Do
          dec(r);
        If L <= R Then Begin
          h := Comments[l];
          Comments[l] := Comments[r];
          Comments[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      QuickLines(li, r);
      QuickLines(l, re);
    End;
  End;

Var
  sl: TStringList;

  Procedure Export(aFrom, aTo: integer);
  Var
    i: Integer;
    s: String;
  Begin
    QuickLines(aFrom, aTo);
    (*
    A1;B1;"C1
    2. Zeile";"D1;Bl""ub"
    A2;B2;C2;D1

    *)
    For i := aFrom To aTo Do Begin
      s := Comments[i].Filename + ';' + inttostr(Comments[i].Line) + ';"' + StringReplace(Comments[i].Comment, '"', '""', [rfReplaceAll]) + '"';
      sl.add(s);
    End;
  End;

Var
  startindex, Endindex: Integer;
Begin
  result := false;
  sl := TStringList.Create;
  sl.add('Filename;Line;Comment');
  // 1. Sortieren nach Dateinamen
  QuickFilename(0, high(Comments));
  startindex := 0;
  For Endindex := 1 To high(Comments) Do Begin
    If Comments[startindex].Filename <> Comments[Endindex].Filename Then Begin
      Export(startindex, Endindex - 1);
      startindex := Endindex;
    End;
  End;
  Export(startindex, high(Comments));
  // 2. Exportieren Nach Dateinamen
  sl.SaveToFile(Filename);
  sl.free;
  result := true;
End;

Function FilenameIsPascalUnit(Filename: String): Boolean;
(*
 * gibt den Index von Value in Values wieder, -1 wenn nicht enthalten
 *)
  Function StringInStrings(Value: String; Values: TStringArray): integer;
  Var
    i: Integer;
  Begin
    result := -1;
    For i := 0 To high(Values) Do Begin
      If value = values[i] Then Begin
        result := i;
        break;
      End;
    End;
  End;
Begin
  result := StringInStrings(lowercase(ExtractFileExt(Filename)), ['.lpr', '.pp', '.pas']) <> -1;
End;

Function CreateIndexList(): TStringList;
Begin
  result := TStringList.Create;
  result.CaseSensitive := true;
  result.UseLocale := false;
  result.Duplicates := dupAccept;
  result.Sorted := true;
End;

Function AssignUnitNames(Var List: TProjectFilesInfo;
  Const RootFolder: String; Const SearchPaths: TPathList): Integer;
Var
  Index: TStringList; // Alle Namen in Kleinbuchstaben, Objects = Index in List
  Folders: TStringArray; // Der absolute Ordner zu jeder Datei
  Paths: TStringArray; // Die vom User (oder der .lpi Datei) festgelegten Suchpfade

  Function FolderSteps(Const a, b: String): Integer; // Anzahl der Ordnerwechsel um von a nach b zu kommen
  Var
    k, Common: Integer;
  Begin
    Common := 0;
    While (Common < min(length(a), length(b))) And (a[Common + 1] = b[Common + 1]) Do inc(Common);
    While (Common > 0) And (a[Common] <> PathDelim) Do dec(Common);
    result := 0;
    For k := Common + 1 To length(a) Do If a[k] = PathDelim Then inc(result);
    For k := Common + 1 To length(b) Do If b[k] = PathDelim Then inc(result);
  End;

  Function Distance(aFrom, aTo: Integer): Integer; // Je kleiner desto eher ist aTo gemeint
  Var
    k: Integer;
  Begin
    result := 0;
    If aFrom = aTo Then inc(result, 1 Shl 29); // Keine Unit benutzt sich selbst
    If lowercase(ExtractFileExt(List[aTo].Filename)) = '.lpr' Then inc(result, 1 Shl 28); // Ein Programm kann man nicht benutzen
    If CompareFilenames(Folders[aFrom], Folders[aTo]) = 0 Then exit;
    For k := 0 To high(Paths) Do Begin
      If CompareFilenames(Paths[k], Folders[aTo]) = 0 Then Begin
        inc(result, 1 + k);
        exit;
      End;
    End;
    inc(result, 1 Shl 27 + FolderSteps(Folders[aFrom], Folders[aTo]));
  End;

  Function Resolve(aFrom: Integer; Const aName: String): String;
  Var
    k, d, Best, BestDistance: Integer;
    l: String;
  Begin
    result := aName;
    l := lowercase(aName);
    If Not Index.Find(l, k) Then exit;
    If (k = Index.Count - 1) Or (Index[k + 1] <> l) Then Begin // Der Normalfall, der Name ist eindeutig
      result := List[PtrInt(Index.Objects[k])].UnitName;
      exit;
    End;
    Best := -1;
    BestDistance := 0;
    While (k < Index.Count) And (Index[k] = l) Do Begin
      d := Distance(aFrom, PtrInt(Index.Objects[k]));
      If (Best = -1) Or (d < BestDistance) Or ((d = BestDistance) And (PtrInt(Index.Objects[k]) < Best)) Then Begin
        Best := PtrInt(Index.Objects[k]);
        BestDistance := d;
      End;
      inc(k);
    End;
    result := List[Best].UnitName;
  End;

Var
  i, j: Integer;
  s: String;
Begin
  result := 0;
  Index := CreateIndexList();
  Folders := Nil;
  setlength(Folders, length(List));
  Paths := Nil;
  For i := 0 To high(SearchPaths) Do Begin
    If SearchPaths[i].FromFolder Then Continue; // Die Reihenfolge dieser Ordner hat keine Bedeutung
    setlength(Paths, length(Paths) + 1);
    Paths[high(Paths)] := IncludeTrailingPathDelimiter(SearchPaths[i].Path);
  End;
  For i := 0 To high(List) Do Begin
    Index.AddObject(lowercase(ExtractFileNameOnly(List[i].Filename)), TObject(PtrInt(i)));
    Folders[i] := ExtractFilePath(ConcatRelativePath(RootFolder, List[i].Filename));
  End;
  i := 0;
  While i < Index.Count Do Begin
    j := i;
    While (j < Index.Count) And (Index[j] = Index[i]) Do inc(j);
    If j - i = 1 Then Begin
      s := List[PtrInt(Index.Objects[i])].Filename;
      List[PtrInt(Index.Objects[i])].UnitName := ExtractFileNameOnly(s);
      i := j;
    End
    Else Begin
      result := result + j - i;
      While i < j Do Begin
        // Immer "/", der Name steht auch in der .fpu Datei und diese kann auf einem anderen OS geöffnet werden
        s := List[PtrInt(Index.Objects[i])].Filename;
        List[PtrInt(Index.Objects[i])].UnitName := StringReplace(s, PathDelim, '/', [rfReplaceAll]);
        inc(i);
      End;
    End;
  End;
  For i := 0 To high(List) Do Begin
    setlength(List[i].UsesNames, length(List[i].FileInfo.aUses));
    For j := 0 To high(List[i].UsesNames) Do Begin
      List[i].UsesNames[j] := Resolve(i, List[i].FileInfo.aUses[j]);
    End;
    setlength(List[i].ImplementationUsesNames, length(List[i].FileInfo.aImplementationUses));
    For j := 0 To high(List[i].ImplementationUsesNames) Do Begin
      List[i].ImplementationUsesNames[j] := Resolve(i, List[i].FileInfo.aImplementationUses[j]);
    End;
  End;
  Index.Free;
End;

Function FixPathDelims(FilePath: String): String;
Var
  i: Integer;
Begin
  result := FilePath;
  For i := 1 To length(result) Do Begin
    If result[i] In AllowDirectorySeparators Then result[i] := PathDelim;
  End;
End;

Function ConcatRelativePath(Const BaseName: String; Const RelativeName: String
  ): String;
Var
  pre, suf: String;
  i: integer;
Begin
  (*
   * BaseName = d:\asdasd\asdas
   * RelativeName = ..\..\temp
   * Erg: d:\Temp
   *)
  If FilenameIsAbsolute(RelativeName) Then Begin
    result := RelativeName; // z.B. unter Windows eine Datei auf einem anderen Laufwerk
    exit;
  End;
  result := IncludeTrailingPathDelimiter(BaseName) + RelativeName;
  i := pos('..', result);
  (*
   * Die Idee wir suchen immer nach "..\" blöcken und ersetzen diese Inplace
   * Dies ermöglicht verschieden "Krüppelige" Verzeichnisse Korrekt auf zu lösen
   *)
  While i <> 0 Do Begin
    Pre := copy(result, 1, i - 1); // d:\asdasd\asdas\
    Suf := copy(result, i + 2, length(result)); //\..\temp
    If (Length(suf) = 0) Or (length(pre) = 0) Then exit; // Irgendwas ist hier Falsch !
    If (Not (pre[length(pre)] In AllowDirectorySeparators)) Then exit; // Irgendwas ist hier Falsch !
    If (Not (Suf[1] In AllowDirectorySeparators)) Then exit; // Irgendwas ist hier Falsch !
    Pre := ExcludeTrailingPathDelimiter(pre);
    pre := ExtractFilePath(pre);
    result := pre + copy(suf, 2, length(suf));
    i := pos('..', result);
  End;
End;

Function RelativeFileListToAbsoluteFileList(RootFolder: String;
  FileList: TFileList): TFileList;
Var
  i: Integer;
Begin
  result := Nil;
  setlength(result, length(FileList));
  For i := 0 To high(FileList) Do Begin
    result[i] := FileList[i];
    result[i].FileName := ConcatRelativePath(RootFolder, result[i].FileName);
  End;
End;

Function RelativePathListToAbsolutePathList(RootFolder: String;
  PathList: TPathList): TPathList;
Var
  i: Integer;
Begin
  result := Nil;
  setlength(result, length(PathList));
  For i := 0 To high(PathList) Do Begin
    result[i] := PathList[i];
    If result[i].Path = '' Then Begin
      result[i].Path := RootFolder;
    End
    Else Begin
      result[i].Path := ConcatRelativePath(RootFolder, IncludeTrailingPathDelimiter(result[i].Path));
    End;
  End;
End;

Function GetFileList(RootFolder, LPIFile: String; FileList: TFileList;
  FolderFiles: TStrings): TFileList;
Var
  Index: TStringList; // Alle Dateinamen von Result, Objects = Index in Result

  Function IndexKey(Const Filename: String): String;
  Begin
    result := ResolveDots(Filename); // In .lpi Dateien kann auch ".\" vorkommen
{$IFDEF Windows}
    result := UTF8LowerCase(result);
{$ENDIF}
  End;

  // Nimmt eine Datei auf, die nicht von Hand hinzugefügt wurde
  Procedure AddDerivedFile(Const Filename: String; FromLPI: Boolean);
  Var
    j: Integer;
  Begin
    // Eine Datei die es schon gibt (z.B. von Hand hinzugefügt) darf nicht doppelt ausgewertet werden
    If Index.Find(IndexKey(Filename), j) Then exit;
    Index.AddObject(IndexKey(Filename), TObject(PtrInt(length(result))));
    setlength(result, high(Result) + 2);
    result[high(Result)].FromLPI := FromLPI;
    result[high(Result)].FromFolder := Not FromLPI;
    result[high(Result)].FileName := Filename;
    result[high(Result)].Enabled := (Not FromLPI) Or FileExists(Filename); // Im Projektordner wurde die Datei gerade erst gefunden
  End;

  Procedure AddLPIFiles();
  Var
    lpiVersion: Integer;
    lpi: TDOMXML;
    lpiRootFolder, f, nf: String;
    fn, units, unitfile, VersionNode: TDomNode;
  Begin
    If LPIFile = '' Then exit;
    nf := ConcatRelativePath(RootFolder, LPIFile);
    If Not FileExists(nf) Then exit;
    lpi := TDOMXML.Create;
    lpi.LoadFromFile(nf);
    // Auslesen der .lpi Version
    VersionNode := lpi.DocumentElement.FindNode('Version', false);
    If (Not assigned(VersionNode)) Or (VersionNode.AttributeCount = 0) Then Begin
      lpi.free;
      exit;
    End;
    lpiVersion := strtointdef(VersionNode.AttributeValue['Value'], -1);
    If lpiVersion = -1 Then Begin
      lpi.free;
      exit;
    End;
    lpiRootFolder := IncludeTrailingPathDelimiter(ExtractFilePath(nf));
    // 2. Die Units extrahieren
    units := lpi.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
    unitfile := Nil;
    If assigned(units) Then unitfile := units.FirstChild;
    While assigned(unitfile) Do Begin
      fn := unitfile.FindNode('Filename');
      f := '';
      If assigned(fn) Then f := fn.AttributeValue['Value'];
      // Wenn die Datei nicht Teil des Projektes ist, Platt machen.
      If Not GetIsPartOfProject(lpi, unitfile) Then f := '';
      (*
       * Nur offensichtliche Code Files zu lassen
       *)
      If Not FilenameIsPascalUnit(f) Then f := '';
      If f <> '' Then AddDerivedFile(FixPathDelims(ConcatRelativePath(lpiRootFolder, f)), true);
      unitfile := units.NextSibling;
    End;
    lpi.free;
  End;

  Procedure Quick(li, re: integer);
  Var
    l, r: Integer;
    p: String;
    h: TProjectFile;
  Begin
    If Li < Re Then Begin
      p := result[Trunc((li + re) / 2)].FileName; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareStr(result[l].FileName, p) < 0 Do
          inc(l);
        While CompareStr(result[r].FileName, p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := result[l];
          result[l] := result[r];
          result[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

Var
  i, j: Integer;
Begin
  result := Nil;
  Index := CreateIndexList();
  // 1. Alle Dateien die von Hand hinzugefügt wurden direkt übernehmen
  For i := 0 To high(FileList) Do Begin
    If Not (FileList[i].FromLPI Or FileList[i].FromFolder) Then Begin
      SetLength(Result, high(Result) + 2);
      Result[high(Result)] := FileList[i];
      Result[high(Result)].Enabled := FileExists(FileList[i].FileName) And FileList[i].Enabled;
      Index.AddObject(IndexKey(FileList[i].FileName), TObject(PtrInt(high(Result))));
    End;
  End;
  // 2. Alle Dateien aus dem LPIfile und dem Projektordner übernehmen
  AddLPIFiles();
  If assigned(FolderFiles) Then Begin
    For i := 0 To FolderFiles.Count - 1 Do AddDerivedFile(FolderFiles[i], false);
  End;
  // 3. GGF Sperren der unerwünschten Dateien aus 2., das gilt auch wenn die Datei inzwischen von wo anders kommt
  For i := 0 To high(FileList) Do Begin
    If (FileList[i].FromLPI Or FileList[i].FromFolder) And (Not FileList[i].Enabled) Then Begin
      If Index.Find(IndexKey(FileList[i].FileName), j) Then Begin
        j := PtrInt(Index.Objects[j]);
        If Result[j].FromLPI Or Result[j].FromFolder Then Result[j].Enabled := false;
      End;
    End;
  End;
  Index.Free;
  // Sortieren der Liste Alphabetisch für Deterministische Ergebnisse ;)
  Quick(0, high(result));
End;

Function GetSearchPathList(RootFolder, LPIFile: String; PathList: TPathList;
  FolderPaths: TStrings): TPathList;
Var
  sa: TStringArray;
  i, j, cnt, Given: Integer;
  nf, fp: String;
  found: Boolean;
Begin
  // 1. die Händischen Übernehmen
  result := Nil;
  For i := 0 To high(PathList) Do Begin
    If Not (PathList[i].FromLPI Or PathList[i].FromFolder) Then Begin
      setlength(result, length(result) + 1);
      result[high(result)].FromLPI := false;
      result[high(result)].Path := PathList[i].Path;
    End;
  End;
  // 2. die aus dem Projekt übernehmen, diese sind relativ zum .lpi File, nicht zum RootFolder
  nf := ConcatRelativePath(RootFolder, LPIFile);
  If FileExists(nf) Then Begin
    sa := GetSearchPathsFromLPIFile(nf);
    cnt := length(result);
    setlength(result, cnt + length(sa));
    For i := 0 To high(sa) Do Begin
      result[cnt + i].FromLPI := true;
      result[cnt + i].Path := ConcatRelativePath(ExtractFilePath(nf), IncludeTrailingPathDelimiter(sa[i]));
    End;
  End;
  // 3. Die Ordner in denen es Pascal Dateien gibt
  If Not assigned(FolderPaths) Then exit;
  Given := high(result);
  For i := 0 To FolderPaths.Count - 1 Do Begin
    fp := ResolveDots(IncludeTrailingPathDelimiter(FolderPaths[i]));
    // Der Projektordner selbst wird sowieso immer durchsucht
    found := CompareFilenames(ResolveDots(IncludeTrailingPathDelimiter(RootFolder)), fp) = 0;
    For j := 0 To Given Do Begin
      If CompareFilenames(ResolveDots(IncludeTrailingPathDelimiter(result[j].Path)), fp) = 0 Then Begin
        found := true;
        break;
      End;
    End;
    If found Then Continue;
    setlength(result, length(result) + 1);
    result[high(result)].FromFolder := true;
    result[high(result)].Path := IncludeTrailingPathDelimiter(FolderPaths[i]);
  End;
End;

{ TProject }

Constructor TProject.Create;
Begin
  Inherited Create;
  fLineComments := Nil;
  Clear;
End;

Destructor TProject.Destroy;
Begin
  Clear;
End;

Procedure TProject.Clear;
Begin
  fFilename := '';
  fChanged := false;
  // General
  fGeneral.ProjectName := Default_ProjectName;
  // FFIles
  fFiles.LPISource := '';
  fFiles.RootFolder := '';
  fFiles.ScanFolder := false;
  fFiles.Files := Nil;
  fCCColors.LevelGood := Default_CCLevelGood;
  fCCColors.ColorGood := Default_CCLevelGoodColor;
  fCCColors.LevelModerate := Default_CCLevelModerate;
  fCCColors.ColorModerate := Default_CCLevelModerateColor;
  fCCColors.LevelComplex := Default_CCLevelComplex;
  fCCColors.ColorComplex := Default_CCLevelComplexColor;
  fCCColors.ColorUnstable := Default_CCLevelUnstableColor;
  ChartStatisticSettings.BoarderForLargestFunction := Default_BoarderForLargestFunction;
  ChartStatisticSettings.BoarderForLargestFiles := Default_BoarderForLargestFiles;
  ChartStatisticSettings.BoarderForMostComplexFunction := fCCColors.LevelGood;
  ChartStatisticSettings.BoarderForAverageMostComplexFiles := Default_BoarderForAverageMostComplexFiles;
  RiskSettings.MethodLines := Default_RiskMethodLines;
  RiskSettings.UnitLines := Default_RiskUnitLines;
  RiskSettings.UnitMethods := Default_RiskUnitMethods;
  RiskSettings.UsedBy := Default_RiskUsedBy;
  RiskSettings.CommentPercent := Default_RiskCommentPercent;
  FSearchPaths := Nil;
  setlength(fLineComments, 0);
  fAcceptedRisks := Nil;
End;

Procedure TProject.Assign(Const Source: TProject);
Begin
  fGeneral := Source.fGeneral;
  fFiles := Source.fFiles;
  fFiles.Files := copy(Source.fFiles.Files); // SetFiles ändert die Elemente direkt
  FSearchPaths := copy(Source.FSearchPaths);
  fLineComments := copy(Source.fLineComments);
  fCCColors := Source.fCCColors;
  fAcceptedRisks := copy(Source.fAcceptedRisks);
  ChartStatisticSettings := Source.ChartStatisticSettings;
  RiskSettings := Source.RiskSettings;
  fFilename := Source.fFilename;
  fChanged := Source.fChanged;
End;

Procedure TProject.RemoveLineComment(aFilename: String; line: Integer);
Var
  i, j: Integer;
Begin
  For i := 0 To high(fLineComments) Do Begin
    If (fLineComments[i].Line = line) And (fLineComments[i].Filename = aFilename) Then Begin
      For j := i To high(fLineComments) - 1 Do Begin
        fLineComments[j] := fLineComments[j + 1];
      End;
      setlength(fLineComments, high(fLineComments));
      fChanged := true;
      exit;
    End;
  End;
End;

Procedure TProject.SetLineComment(aFilename: String; line: Integer;
  Comment: String);
Var
  i: Integer;
Begin
  For i := 0 To high(fLineComments) Do Begin
    If (fLineComments[i].Line = line) And (fLineComments[i].Filename = aFilename) And (fLineComments[i].Comment = Comment) Then exit; // Keine Änderung
  End;
  RemoveLineComment(aFilename, line);
  setlength(fLineComments, high(fLineComments) + 2);
  fLineComments[high(fLineComments)].Line := line;
  fLineComments[high(fLineComments)].Filename := aFilename;
  fLineComments[high(fLineComments)].Comment := Comment;
  fChanged := true;
End;

Function TProject.GetLineComments(): TLineComments;
Var
  i: Integer;
Begin
  setlength(result, length(fLineComments));
  For i := 0 To high(Result) Do Begin
    result[i] := fLineComments[i];
  End;
End;

Procedure TProject.RevokeRisk(Const aId: String);
Var
  i, j: Integer;
Begin
  For i := 0 To high(fAcceptedRisks) Do Begin
    If fAcceptedRisks[i].Id = aId Then Begin
      For j := i To high(fAcceptedRisks) - 1 Do Begin
        fAcceptedRisks[j] := fAcceptedRisks[j + 1];
      End;
      setlength(fAcceptedRisks, high(fAcceptedRisks));
      fChanged := true;
      exit;
    End;
  End;
End;

Procedure TProject.AcceptRisk(Const aId: String; aLevel: Integer;
  Const aReason: String);
Begin
  RevokeRisk(aId);
  setlength(fAcceptedRisks, length(fAcceptedRisks) + 1);
  fAcceptedRisks[high(fAcceptedRisks)].Id := aId;
  fAcceptedRisks[high(fAcceptedRisks)].Level := aLevel;
  fAcceptedRisks[high(fAcceptedRisks)].Reason := aReason;
  fChanged := true;
End;

Procedure TProject.SetName(AValue: String);
Begin
  If AValue <> fGeneral.ProjectName Then Begin
    fChanged := true;
    fGeneral.ProjectName := AValue;
  End;
End;

Procedure TProject.SetLPISource(AValue: String);
Begin
  If AValue <> fFiles.LPISource Then Begin
    fChanged := true;
    fFiles.LPISource := AValue;
  End;
End;

Procedure TProject.SetFiles(AValue: TFileList);
Var
  i: integer;
Begin
  If length(AValue) <> length(fFiles.Files) Then Begin
    fFiles.Files := AValue;
    fChanged := true;
    exit;
  End;
  // Die Längen sind Gleich, da müssen wir genauer hin sehen
  For i := 0 To high(AValue) Do Begin
    If fFiles.Files[i].FileName <> AValue[i].FileName Then Begin
      fFiles.Files[i].FileName := AValue[i].FileName;
      fChanged := true;
    End;
    If fFiles.Files[i].Enabled <> AValue[i].Enabled Then Begin
      fFiles.Files[i].Enabled := AValue[i].Enabled;
      fChanged := true;
    End;
    If fFiles.Files[i].FromLPI <> AValue[i].FromLPI Then Begin
      fFiles.Files[i].FromLPI := AValue[i].FromLPI;
      fChanged := true;
    End;
    If fFiles.Files[i].FromFolder <> AValue[i].FromFolder Then Begin
      fFiles.Files[i].FromFolder := AValue[i].FromFolder;
      fChanged := true;
    End;
  End;
End;

Procedure TProject.SetCCColors(AValue: TCCColors);
Begin
  fCCColors := AValue;
  fChanged := true;
End;

Function TProject.GetSearchPaths: TPathList;
Var
  i: Integer;
  found: Boolean;
Begin
  result := FSearchPaths;
  // At least make the .lpi file path the searchpath
  If fFiles.LPISource <> '' Then Begin
    // As all paths are relative to the .lpi file path, this is a empty string path
    found := false;
    For i := 0 To high(Result) Do Begin
      If result[i].Path = '' Then Begin
        found := true;
        break;
      End;
    End;
    If Not found Then Begin
      SetLength(result, high(Result) + 2);
      result[High(Result)].Path := '';
      result[High(Result)].FromLPI := true;
    End;
  End;
End;

Procedure TProject.SetRootFolder(AValue: String);
Begin
  AValue := IncludeTrailingPathDelimiter(AValue);
  If AValue <> fFiles.RootFolder Then Begin
    fChanged := true;
    fFiles.RootFolder := AValue;
  End;
End;

Procedure TProject.SetScanFolder(AValue: Boolean);
Begin
  If AValue <> fFiles.ScanFolder Then Begin
    fChanged := true;
    fFiles.ScanFolder := AValue;
  End;
End;

Function TProject.LoadFromFile(aFilename: String; aSilent: Boolean): boolean;
Var
  ini: TIniFile;
  cnt, i: Integer;
  OSstring, RootFor: String;
Begin
  result := false;
  Clear;
  If Not FileExists(aFilename) Then Begin
    showmessage('Error, could not find: ' + aFilename);
    exit;
  End;
  ini := TIniFile.Create(aFilename);
  // General
  fGeneral.ProjectName := ini.ReadString('General', 'Name', '');

  fCCColors.LevelGood := ini.ReadInteger('General', 'CCLevelGood', fCCColors.LevelGood);
  fCCColors.LevelModerate := ini.ReadInteger('General', 'CCLevelModerate', fCCColors.LevelModerate);
  fCCColors.LevelComplex := ini.ReadInteger('General', 'CCLevelComplex', fCCColors.LevelComplex);
  fCCColors.ColorGood := StringToColor(ini.ReadString('General', 'CCColorGood', ColorToString(fCCColors.ColorGood)));
  fCCColors.ColorModerate := StringToColor(ini.ReadString('General', 'CCColorModerate', ColorToString(fCCColors.ColorModerate)));
  fCCColors.ColorComplex := StringToColor(ini.ReadString('General', 'CCColorComplex', ColorToString(fCCColors.ColorComplex)));
  fCCColors.ColorUnstable := StringToColor(ini.ReadString('General', 'CCColorUnstable', ColorToString(fCCColors.ColorUnstable)));
  ChartStatisticSettings.BoarderForLargestFunction := ini.ReadInteger('ChartStatistiks', 'BoarderForLargestFunction', ChartStatisticSettings.BoarderForLargestFunction);
  ChartStatisticSettings.BoarderForLargestFiles := ini.ReadInteger('ChartStatistiks', 'BoarderForLargestFiles', ChartStatisticSettings.BoarderForLargestFiles);
  ChartStatisticSettings.BoarderForMostComplexFunction := ini.ReadInteger('ChartStatistiks', 'BoarderForMostComplexFunction', ChartStatisticSettings.BoarderForMostComplexFunction);
  ChartStatisticSettings.BoarderForAverageMostComplexFiles := ini.ReadInteger('ChartStatistiks', 'BoarderForAverageMostComplexFiles', ChartStatisticSettings.BoarderForAverageMostComplexFiles);

  // Bis Version 0.36 (ohne Risks) waren die Farben nicht nach Risiko geordnet, wer sie nie geändert hat bekommt die neuen
  If Not ini.SectionExists('Risks') And (fCCColors.ColorGood = clGreen) And (fCCColors.ColorModerate = clYellow) And
    (fCCColors.ColorComplex = clMaroon) And (fCCColors.ColorUnstable = clRed) Then Begin
    fCCColors.ColorGood := Default_CCLevelGoodColor;
    fCCColors.ColorModerate := Default_CCLevelModerateColor;
    fCCColors.ColorComplex := Default_CCLevelComplexColor;
    fCCColors.ColorUnstable := Default_CCLevelUnstableColor;
  End;

  // Risks
  RiskSettings.MethodLines := ini.ReadInteger('Risks', 'MethodLines', RiskSettings.MethodLines);
  RiskSettings.UnitLines := ini.ReadInteger('Risks', 'UnitLines', RiskSettings.UnitLines);
  RiskSettings.UnitMethods := ini.ReadInteger('Risks', 'UnitMethods', RiskSettings.UnitMethods);
  RiskSettings.UsedBy := ini.ReadInteger('Risks', 'UsedBy', RiskSettings.UsedBy);
  RiskSettings.CommentPercent := ini.ReadInteger('Risks', 'CommentPercent', RiskSettings.CommentPercent);
  setlength(fAcceptedRisks, max(0, ini.ReadInteger('Risks', 'AcceptedCount', 0)));
  For i := 0 To high(fAcceptedRisks) Do Begin
    fAcceptedRisks[i].Id := DeSerialize(ini.ReadString('Risks', 'Accepted' + inttostr(i) + 'Id', ''));
    fAcceptedRisks[i].Level := ini.ReadInteger('Risks', 'Accepted' + inttostr(i) + 'Level', 0);
    fAcceptedRisks[i].Reason := DeSerialize(ini.ReadString('Risks', 'Accepted' + inttostr(i) + 'Reason', ''));
  End;

  // Files
  OSstring := GetOSIdentiferString();
  fFiles.RootFolder := ini.ReadString('Files', 'RootFolder' + OSstring, '');
  If fFiles.RootFolder = '' Then Begin
    // Retry with "old" Style..
    fFiles.RootFolder := ini.ReadString('Files', 'RootFolder', '');
  End;
  If fFiles.RootFolder <> '' Then Begin
    fFiles.RootFolder := IncludeTrailingPathDelimiter(fFiles.RootFolder);
  End;
  fFiles.LPISource := FixPathDelims(ini.ReadString('Files', 'LPISource', ''));
  fFiles.ScanFolder := ini.ReadBool('Files', 'ScanFolder', false);
  cnt := ini.readInteger('Files', 'Count', 0);

  (*
   * Check if Files exist, but Rootfolder is invalid
   *)
  fChanged := false;
  If (cnt <> 0) Or (fFiles.LPISource <> '') Or fFiles.ScanFolder Then Begin
    If (fFiles.RootFolder = '') Or ((fFiles.RootFolder <> '') And Not DirectoryExistsUTF8(fFiles.RootFolder)) Then Begin
      RootFor := fFiles.LPISource;
      If RootFor = '' Then RootFor := fGeneral.ProjectName;
      If aSilent Then Begin
        ini.Free;
        Raise Exception.Create('The root folder of the project does not exist: ' + fFiles.RootFolder);
      End;
      ShowMessage('The root folder of the loaded project "' + fGeneral.ProjectName + '" seems to be invalid, please select a correct root folder for: ' + RootFor);
      fFiles.RootFolder := '';
      If SelectDirectory('Root folder for: ' + RootFor, '', fFiles.RootFolder) Then Begin
        fFiles.RootFolder := IncludeTrailingPathDelimiter(fFiles.RootFolder);
        fChanged := true;
      End;
    End;
  End;

  setlength(fFiles.Files, cnt);
  For i := 0 To high(fFiles.Files) Do Begin
    ffiles.Files[i].FileName := FixPathDelims(ini.ReadString('Files', 'File' + inttostr(i), ''));
    ffiles.Files[i].Enabled := ini.ReadBool('Files', 'Enabled' + inttostr(i), false);
    ffiles.Files[i].FromLPI := ini.ReadBool('Files', 'FromLPI' + inttostr(i), false);
    ffiles.Files[i].FromFolder := ini.ReadBool('Files', 'FromFolder' + inttostr(i), false);
  End;

  cnt := ini.readInteger('Files', 'SearchpathCount', 0);
  setlength(FSearchPaths, cnt);
  For i := 0 To high(FSearchPaths) Do Begin
    FSearchPaths[i].Path := FixPathDelims(ini.ReadString('Files', 'SearchPath' + inttostr(i), ''));
    FSearchPaths[i].FromLPI := false;
    FSearchPaths[i].FromFolder := false;
  End;

  // LineComments
  cnt := ini.readInteger('LineComments', 'Count', 0);
  setlength(fLineComments, cnt);
  For i := 0 To high(fLineComments) Do Begin
    fLineComments[i].Line := ini.ReadInteger('LineComments', 'Comment' + inttostr(i) + 'Line', -1);
    fLineComments[i].Filename := FixPathDelims(ini.ReadString('LineComments', 'Comment' + inttostr(i) + 'File', ''));
    fLineComments[i].Comment := DeSerialize(ini.ReadString('LineComments', 'Comment' + inttostr(i) + 'Comment', ''));
  End;

  // Weiter

  fFilename := aFilename;
  ini.Free;

  result := true;
End;

Procedure TProject.SaveToFile(aFilename: String);
Var
  ini: TIniFile;
  cnt, i: integer;
  RootLinux, RootWindows, RootDarwin: String;
Begin
  ini := TIniFile.Create(aFilename);
  ini.CacheUpdates := true;
  // General
  ini.WriteString('General', 'Name', fGeneral.ProjectName);
  ini.WriteInteger('General', 'CCLevelGood', fCCColors.LevelGood);
  ini.WriteInteger('General', 'CCLevelModerate', fCCColors.LevelModerate);
  ini.WriteInteger('General', 'CCLevelComplex', fCCColors.LevelComplex);
  ini.WriteString('General', 'CCColorGood', ColorToString(fCCColors.ColorGood));
  ini.WriteString('General', 'CCColorModerate', ColorToString(fCCColors.ColorModerate));
  ini.WriteString('General', 'CCColorComplex', ColorToString(fCCColors.ColorComplex));
  ini.WriteString('General', 'CCColorUnstable', ColorToString(fCCColors.ColorUnstable));
  ini.WriteInteger('ChartStatistiks', 'BoarderForLargestFunction', ChartStatisticSettings.BoarderForLargestFunction);
  ini.WriteInteger('ChartStatistiks', 'BoarderForLargestFiles', ChartStatisticSettings.BoarderForLargestFiles);
  ini.WriteInteger('ChartStatistiks', 'BoarderForMostComplexFunction', ChartStatisticSettings.BoarderForMostComplexFunction);
  ini.WriteInteger('ChartStatistiks', 'BoarderForAverageMostComplexFiles', ChartStatisticSettings.BoarderForAverageMostComplexFiles);
  // Risks
  ini.EraseSection('Risks');
  ini.WriteInteger('Risks', 'MethodLines', RiskSettings.MethodLines);
  ini.WriteInteger('Risks', 'UnitLines', RiskSettings.UnitLines);
  ini.WriteInteger('Risks', 'UnitMethods', RiskSettings.UnitMethods);
  ini.WriteInteger('Risks', 'UsedBy', RiskSettings.UsedBy);
  ini.WriteInteger('Risks', 'CommentPercent', RiskSettings.CommentPercent);
  ini.WriteInteger('Risks', 'AcceptedCount', length(fAcceptedRisks));
  For i := 0 To high(fAcceptedRisks) Do Begin
    ini.WriteString('Risks', 'Accepted' + inttostr(i) + 'Id', Serialize(fAcceptedRisks[i].Id));
    ini.WriteInteger('Risks', 'Accepted' + inttostr(i) + 'Level', fAcceptedRisks[i].Level);
    ini.WriteString('Risks', 'Accepted' + inttostr(i) + 'Reason', Serialize(fAcceptedRisks[i].Reason));
  End;
  // Files
  // Retten der OS-Root folders
  RootLinux := ini.ReadString('Files', 'RootFolderLinux', '');
  RootWindows := ini.ReadString('Files', 'RootFolderWindows', '');
  RootDarwin := ini.ReadString('Files', 'RootFolderDarwin', '');
  ini.EraseSection('Files'); // Sonst überleben die "Obsoleten" Teile
  // Wieder herstellen der OS-Root folders
  If RootLinux <> '' Then ini.WriteString('Files', 'RootFolderLinux', RootLinux);
  If RootWindows <> '' Then ini.WriteString('Files', 'RootFolderWindows', RootWindows);
  If RootDarwin <> '' Then ini.WriteString('Files', 'RootFolderDarwin', RootDarwin);
  ini.WriteString('Files', 'RootFolder' + GetOSIdentiferString(), fFiles.RootFolder);
  ini.WriteString('Files', 'LPISource', fFiles.LPISource);
  ini.WriteBool('Files', 'ScanFolder', fFiles.ScanFolder);
  cnt := 0;
  For i := 0 To high(fFiles.Files) Do Begin
    // Was beim Laden sowieso wieder gefunden wird muss nur gespeichert werden, wenn es abgeschaltet ist
    If (Not (fFiles.Files[i].FromLPI Or fFiles.Files[i].FromFolder)) Or (Not fFiles.Files[i].Enabled) Then Begin
      ini.WriteString('Files', 'File' + inttostr(cnt), fFiles.Files[i].FileName);
      ini.WriteBool('Files', 'Enabled' + inttostr(cnt), fFiles.Files[i].Enabled);
      ini.WriteBool('Files', 'FromLPI' + inttostr(cnt), fFiles.Files[i].FromLPI);
      If fFiles.Files[i].FromFolder Then ini.WriteBool('Files', 'FromFolder' + inttostr(cnt), true);
      inc(cnt);
    End;
  End;
  ini.WriteInteger('Files', 'Count', cnt);
  cnt := 0;
  For i := 0 To high(FSearchPaths) Do Begin
    If Not (FSearchPaths[i].FromLPI Or FSearchPaths[i].FromFolder) Then Begin
      ini.WriteString('Files', 'SearchPath' + inttostr(cnt), FSearchPaths[i].Path);
      inc(cnt);
    End;
  End;
  ini.WriteInteger('Files', 'SearchpathCount', cnt);

  // LineComments
  ini.WriteInteger('LineComments', 'Count', length(fLineComments));
  For i := 0 To high(fLineComments) Do Begin
    ini.WriteInteger('LineComments', 'Comment' + inttostr(i) + 'Line', fLineComments[i].Line);
    ini.WriteString('LineComments', 'Comment' + inttostr(i) + 'File', fLineComments[i].Filename);
    ini.WriteString('LineComments', 'Comment' + inttostr(i) + 'Comment', Serialize(fLineComments[i].Comment));
  End;

  // weiter

  SaveIniFile(ini);
  fFilename := aFilename;
  fChanged := false;
End;

Procedure TProject.Change;
Begin
  fChanged := true;
End;

Procedure TProject.NotChanged;
Begin
  fChanged := false;
End;

End.

