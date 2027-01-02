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
Unit uprojectscan;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, ufpcparser;

Type

  { TBackgroundTask }

  (*
   * Alles was beim Einlesen eines Projektes länger dauern kann, läuft im Hintergrund damit die Oberfläche bedienbar bleibt.
   * Die Ergebnisse dürfen erst gelesen werden, wenn Finished = True ist.
   *)
  TBackgroundTask = Class
  private
    fThreads: Array Of TThread;
    fCanceled: Boolean;
  protected
    Procedure StartThreads(Count: Integer);
    Procedure Work(); virtual; abstract; // Wird von jedem Thread genau einmal aufgerufen
  public
    Property Canceled: Boolean read fCanceled;

    Destructor Destroy(); override; // Bricht ab und wartet auf das Ende aller Threads

    Procedure Start(); virtual; abstract;
    Procedure Cancel();
    Procedure WaitFor();
    Function Finished(): Boolean;
    Function StatusText(): String; virtual; abstract;
    Function Position(): Integer; virtual; abstract;
    Function Maximum(): Integer; virtual; abstract; // 0 = Unbekannt
  End;

  { TFolderScan }

  (*
   * Sucht alle Pascal Dateien in einem Ordner und dessen Unterordnern
   *)
  TFolderScan = Class(TBackgroundTask)
  private
    fRootFolder: String;
    fFound: Integer;
    Procedure ScanFolder(Const Folder: String);
  protected
    Procedure Work(); override;
  public
    Files: TStringList; // Alle Units und Programme, Absolut
    Paths: TStringList; // Alle Ordner in denen es Pascal Dateien (auch .inc) gibt, Absolut

    Property RootFolder: String read fRootFolder;

    Constructor Create(Const aRootFolder: String); virtual;
    Destructor Destroy(); override;

    Procedure Start(); override;
    Function StatusText(): String; override;
    Function Position(): Integer; override;
    Function Maximum(): Integer; override;
  End;

  TParserResult = Record
    Parsed: Boolean; // False = siehe Error
    Error: String;
    FileInfo: TFileInfo;
    Methods: TProcInfos;
  End;

  { TParserScan }

  (*
   * Liest alle übergebenen Dateien mit mehreren Threads ein
   *)
  TParserScan = Class(TBackgroundTask)
  private
    fFiles: TStringArray;
    fSearchPaths: TStringList;
    fNext: LongInt; // Die nächste Datei, die noch keiner der Threads bearbeitet
    fDone: LongInt;
    Function IsCanceled(): Boolean;
  protected
    Procedure Work(); override;
  public
    Results: Array Of TParserResult; // Gleiche Reihenfolge wie aFiles

    Constructor Create(Const aFiles: TStringArray; Const aSearchPaths: TStrings); virtual; // Alles Absolut
    Destructor Destroy(); override;

    Procedure Start(); override;
    Function StatusText(): String; override;
    Function Position(): Integer; override;
    Function Maximum(): Integer; override;
  End;

Implementation

Uses math, strutils, ufpc_understand;

Const
  (*
   * Ordner mit Sicherungskopien von Lazarus und Delphi.
   * Ordner die mit "." beginnen (.git, .svn, ..) werden immer ausgelassen.
   *)
  IgnoredFolders: Array[0..2] Of String = ('backup', '__history', '__recovery');

Type

  { TTaskThread }

  TTaskThread = Class(TThread)
  private
    fTask: TBackgroundTask;
  protected
    Procedure Execute; override;
  public
    Constructor Create(aTask: TBackgroundTask);
  End;

  { TTaskThread }

Constructor TTaskThread.Create(aTask: TBackgroundTask);
Begin
  fTask := aTask;
  FreeOnTerminate := false;
  Inherited Create(false);
End;

Procedure TTaskThread.Execute;
Begin
  fTask.Work();
End;

{ TBackgroundTask }

Procedure TBackgroundTask.StartThreads(Count: Integer);
Var
  i: Integer;
Begin
  For i := 0 To Count - 1 Do Begin
    setlength(fThreads, i + 1);
    fThreads[i] := Nil;
    fThreads[i] := TTaskThread.Create(self);
  End;
End;

Destructor TBackgroundTask.Destroy();
Var
  i: Integer;
Begin
  Cancel();
  WaitFor();
  For i := 0 To high(fThreads) Do fThreads[i].Free;
  Inherited Destroy();
End;

Procedure TBackgroundTask.Cancel();
Begin
  fCanceled := true;
End;

Procedure TBackgroundTask.WaitFor();
Var
  i: Integer;
Begin
  For i := 0 To high(fThreads) Do Begin
    If assigned(fThreads[i]) Then fThreads[i].WaitFor;
  End;
End;

Function TBackgroundTask.Finished(): Boolean;
Var
  i: Integer;
Begin
  result := true;
  For i := 0 To high(fThreads) Do Begin
    If assigned(fThreads[i]) And (Not fThreads[i].Finished) Then exit(false);
  End;
End;

{ TFolderScan }

Constructor TFolderScan.Create(Const aRootFolder: String);
Begin
  Inherited Create();
  fRootFolder := IncludeTrailingPathDelimiter(aRootFolder);
  Files := TStringList.Create;
  Paths := TStringList.Create;
End;

Destructor TFolderScan.Destroy();
Begin
  Inherited Destroy(); // Erst danach greift kein Thread mehr auf die Listen zu
  Files.Free;
  Paths.Free;
End;

Procedure TFolderScan.Start();
Begin
  StartThreads(1);
End;

(*
 * True, wenn es sich um eine Verknüpfung auf einen anderen Ordner handelt, diese könnten im Kreis herum führen
 *)
Function IsFolderLink(Const sr: TSearchRec): Boolean;
Begin
  result := (sr.Attr And faSymLink) <> 0;
{$IFDEF Windows}
  // Ordner von OneDrive und Co haben das Attribut auch, sind aber echte Ordner
  result := result And ((sr.FindData.dwReserved0 = $A000000C {IO_REPARSE_TAG_SYMLINK}) Or (sr.FindData.dwReserved0 = $A0000003 {IO_REPARSE_TAG_MOUNT_POINT}));
{$ENDIF}
End;

Procedure TFolderScan.ScanFolder(Const Folder: String);
Var
  sr: TSearchRec;
  SubFolders: TStringList;
  HasPascalFiles: Boolean;
  i: Integer;
Begin
  HasPascalFiles := false;
  SubFolders := TStringList.Create;
  Try
    // faSymLink, sonst sind unter Linux Verknüpfungen nicht von echten Ordnern zu unterscheiden
    If FindFirst(Folder + AllFilesMask, faAnyFile Or faSymLink, sr) = 0 Then Begin
      Try
        Repeat
          If (sr.Attr And faDirectory) <> 0 Then Begin
            If (Not IsFolderLink(sr)) And (sr.Name <> '') And (sr.Name[1] <> '.') Then SubFolders.Add(sr.Name);
          End
          Else If FilenameIsPascalUnit(sr.Name) Then Begin
            HasPascalFiles := true;
            Files.Add(Folder + sr.Name);
            fFound := Files.Count;
          End
          Else If lowercase(ExtractFileExt(sr.Name)) = '.inc' Then Begin
            HasPascalFiles := true; // Wird über {$I ..} von den Units eingebunden
          End;
        Until Canceled Or (FindNext(sr) <> 0);
      Finally
        FindClose(sr);
      End;
    End;
    If HasPascalFiles Then Paths.Add(Folder);
    SubFolders.Sort;
    For i := 0 To SubFolders.Count - 1 Do Begin
      If Canceled Then break;
      If IndexText(SubFolders[i], IgnoredFolders) = -1 Then ScanFolder(Folder + SubFolders[i] + PathDelim);
    End;
  Finally
    SubFolders.Free;
  End;
End;

Procedure TFolderScan.Work();
Begin
  ScanFolder(fRootFolder);
End;

Function TFolderScan.StatusText(): String;
Begin
  result := format('Searching Pascal files, %d found', [fFound]);
End;

Function TFolderScan.Position(): Integer;
Begin
  result := 0;
End;

Function TFolderScan.Maximum(): Integer;
Begin
  result := 0;
End;

{ TParserScan }

Constructor TParserScan.Create(Const aFiles: TStringArray;
  Const aSearchPaths: TStrings);
Begin
  Inherited Create();
  fFiles := aFiles;
  fSearchPaths := TStringList.Create;
  fSearchPaths.Assign(aSearchPaths);
  setlength(Results, length(aFiles));
End;

Destructor TParserScan.Destroy();
Begin
  Inherited Destroy(); // Erst danach greift kein Thread mehr auf die Listen zu
  fSearchPaths.Free;
End;

Procedure TParserScan.Start();
Begin
  // ProcessorCount ist nicht auf allen Systemen verfügbar und dann 1
  StartThreads(min(length(fFiles), EnsureRange(TThread.ProcessorCount, 4, 16)));
End;

Function TParserScan.IsCanceled(): Boolean;
Begin
  result := Canceled;
End;

Procedure TParserScan.Work();
Var
  Parser: TFPCParser;
  Paths: TStringList;
  i: Integer;
Begin
  // Jeder Thread hat seine eigenen Objekte, geteilt wird nur was sich nicht mehr ändert
  Parser := TFPCParser.Create;
  Parser.OnCheckCanceled := @IsCanceled;
  Paths := TStringList.Create;
  Try
    Paths.Assign(fSearchPaths);
    While Not Canceled Do Begin
      i := InterlockedIncrement(fNext) - 1;
      If i > high(fFiles) Then break;
      Results[i].Parsed := Parser.ParseFile(fFiles[i], Paths);
      If Results[i].Parsed Then Begin
        Results[i].FileInfo := Parser.FileInfo;
        Results[i].Methods := Parser.ProcInfos;
      End
      Else Begin
        Results[i].Error := Parser.LastError;
      End;
      InterlockedIncrement(fDone);
    End;
  Finally
    Paths.Free;
    Parser.Free;
  End;
End;

Function TParserScan.StatusText(): String;
Begin
  result := format('Reading file %d of %d', [min(fDone + 1, length(fFiles)), length(fFiles)]);
End;

Function TParserScan.Position(): Integer;
Begin
  result := fDone;
End;

Function TParserScan.Maximum(): Integer;
Begin
  result := length(fFiles);
End;

End.
