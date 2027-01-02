(******************************************************************************)
(* FPC Understand                                                  30.03.2023 *)
(*                                                                            *)
(* Version     : 0.37                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Simple statical code analysis tool                           *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* History     : 0.01 - Initialversion (dependency graph, Klass Analysis,     *)
(*                      Statistik)                                            *)
(*               0.02 - Counter ersetzt durch FPCParser                       *)
(*                      Details bei den Statistiken                           *)
(*                      Editieren von .lpi Files                              *)
(*                      Beim Doppelclick eine Auswahl was angezeigt werden    *)
(*                        soll                                                *)
(*                      Submenüs deutlich überarbeitet und verbessert         *)
(*                        => Code Refactoring arbeiten mit .lpi Dateien       *)
(*                      Automatisches Center der Knoten nach erst Erstellung  *)
(*               0.03 - Keywort suche mittels binärer Suche -> Speedup        *)
(*               0.04 - Start with Callgraph Evaluation                       *)
(*               0.05 - Add Visible menues in Callgraph Evaluation Screen     *)
(*               0.06 - Add chart statistics                                  *)
(*               0.07 - Merge pull reques by h-elsner                         *)
(*                      support different root folders for different OS       *)
(*               0.08 - Add Circle graphs to chart statistics                 *)
(*                      Add Barcharts to chart statistics                     *)
(*               0.09 - remove treeview in settings                           *)
(*                      Add chart statistic options                           *)
(*               0.10 - show method length in "show cyclomatic complexity"    *)
(*               0.11 - improve color selection funktion in chart statistics  *)
(*                      Better support for porting project files.             *)
(*               0.12 - Support project as start param                        *)
(*               0.13 - Merge pull request by User4martin                     *)
(*               0.14 - give access to searchpaths                            *)
(*               0.15 - Align nodes on grid if option is selected during      *)
(*                        "Arrange all visible nodes by dependency"           *)
(*               0.16 - ufpcParser could not handle class of declarations     *)
(*               0.17 - ufpcParser was case sensitiv in parsing uses clauses  *)
(*               0.18 - Add Scrollbars                                        *)
(*               0.19 - fix AV on adding nonproject files to .fpu             *)
(*                      take {$I into account                                 *)
(*               0.20 - fix, {$I search was case sensitive but should not     *)
(*               0.21 - inc UX after user request                             *)
(*               0.22 - Adjust handling when skipping .lpi file loading during*)
(*                      startup                                               *)
(*                      Enable Filedrop                                       *)
(*               0.23 - Reorder MainMenu                                      *)
(*               0.24 - FIX: graphical glitches in chart statistics           *)
(*                      ADD: more infos to chart statistics                   *)
(*               0.25 - ADD: Code preview / review feature                    *)
(*                      ADD: Mark nodes with comments                         *)
(*               0.26 - FIX: Line index after {$I ...}                        *)
(*               0.27 - ADD: Support recursive {$I ...}                       *)
(*                      FIX: Set carety when showing code editor              *)
(*               0.28 - FIX: invalid Rootfolder                               *)
(*               0.29 - FIX: automatically add .lpi path to searchpaths       *)
(*               0.30 - FIX: select root folder dialog was not clear enough   *)
(*               0.31 - ADD: Total CC to statistics                           *)
(*               0.32 - FIX: number representation in chart statistics        *)
(*               0.33 - ADD: start with support for Interfaces                *)
(*               0.34 - FIX: Linecounting of includes ignored to much lines   *)
(*               0.35 - FIX: Linecounting for windows formated files was      *)
(*                           broken                                           *)
(*                      FIX: allow interfaces / classes parents to be defined *)
(*                           in different files                               *)
(*                      FIX: hide startup info, after setting editings        *)
(*                      ADD: Adjust to new .lpi file format (IsPartOfProject) *)
(*               0.36 - FIX: Parser missed methods and classes (external,     *)
(*                           try, asm, {$ELSE}, .lpr files, Operator, ...)    *)
(*                      FIX: "Remove selected from .lpi" without a selection  *)
(*                           removed all files                                *)
(*                      FIX: Support .lpi fileformat 13 when editing          *)
(*                      FIX: Opening a .lpi as project destroyed it on save   *)
(*                      FIX: Callgraph and class view missed connections      *)
(*                      FIX: Code window lost edits                           *)
(*                      ADD: Graph with zoom, pan, highlighting of the        *)
(*                           selected dependencies and a readable layout      *)
(*                      ADD: Toolbar, unit list, statusbar, shortcuts, start  *)
(*                           page with recent projects                        *)
(*                      ADD: Analysis windows do no longer block the graph,   *)
(*                           sortable and searchable tables                   *)
(*                      ADD: Callgraph with zoom, search and automatic layout *)
(*                      ADD: Cancel, checks and explanations in the project   *)
(*                           settings                                         *)
(*                      ADD: Ask before loading the last project on startup   *)
(*                      ADD: Import a folder with all its Pascal files        *)
(*                      ADD: Read files parallel in background, show progress *)
(*                           and allow to cancel                              *)
(*                      FIX: Units with the same name got merged to one node  *)
(*                      FIX: "ScrollBar property out of range" on Linux       *)
(*               0.37 - ADD: List of risks                                    *)
(*                      ADD: Smooth graphs, export as vector graphic (.svg)   *)
(*                      ADD: New charts (project map, dependency matrix,      *)
(*                           coupling, size and complexity)                   *)
(*                      ADD: Report as PDF or Markdown, also via command line *)
(*                                                                            *)
(* Known Bugs  : none                                                         *)
(*                                                                            *)
(* Missing     : - Callgraphen (über Klassen, über Echte Methoden,            *)
(*                   über Units ..)                                           *)
(*                                                                            *)
(******************************************************************************)
(*  Silk icon set 1.3 used                                                    *)
(*  ----------------------                                                    *)
(*  Mark James                                                                *)
(*   https://peacocksoftware.com/silk                                         *)
(******************************************************************************)
(*  This work is licensed under a                                             *)
(*  Creative Commons Attribution 2.5 License.                                 *)
(*  [ http://creativecommons.org/licenses/by/2.5/ ]                           *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, IniPropStorage,
  StdCtrls, ExtCtrls, ComCtrls, ugraphs, ugraphview, ufpc_understand,
  ufpcparser, Types, ureport;

Const
  Version = '0.37';
  MaxRecentProjects = 8;

Type

  TLoadLastProject = (llAsk, llAlways, llNever); // Was beim Programmstart mit dem letzten Projekt passiert

  TAnalysis = (aStatistics, aClasses, aComplexity, aCallgraph, aCharts, aRisks);

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Edit1: TEdit;
    GraphBox1: TGraphView;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    ListBox1: TListBox;
    ListView1: TListView;
    MainMenu1: TMainMenu;
    MenuItem1: TMenuItem;
    MenuItem10: TMenuItem;
    MenuItem11: TMenuItem;
    MenuItem12: TMenuItem;
    MenuItem13: TMenuItem;
    MenuItem14: TMenuItem;
    MenuItem15: TMenuItem;
    MenuItem16: TMenuItem;
    MenuItem17: TMenuItem;
    MenuItem18: TMenuItem;
    MenuItem19: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem20: TMenuItem;
    MenuItem21: TMenuItem;
    MenuItem22: TMenuItem;
    MenuItem23: TMenuItem;
    MenuItem24: TMenuItem;
    MenuItem25: TMenuItem;
    MenuItem26: TMenuItem;
    MenuItem27: TMenuItem;
    MenuItem28: TMenuItem;
    MenuItem29: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem30: TMenuItem;
    MenuItem31: TMenuItem;
    MenuItem32: TMenuItem;
    MenuItem33: TMenuItem;
    MenuItem34: TMenuItem;
    MenuItem35: TMenuItem;
    MenuItem36: TMenuItem;
    MenuItem37: TMenuItem;
    MenuItem38: TMenuItem;
    MenuItem39: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem40: TMenuItem;
    MenuItem41: TMenuItem;
    MenuItem42: TMenuItem;
    MenuItem43: TMenuItem;
    MenuItem44: TMenuItem;
    MenuItem45: TMenuItem;
    MenuItem46: TMenuItem;
    MenuItem47: TMenuItem;
    MenuItem48: TMenuItem;
    MenuItem49: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem50: TMenuItem;
    MenuItem51: TMenuItem;
    MenuItem52: TMenuItem;
    MenuItem53: TMenuItem;
    MenuItem54: TMenuItem;
    MenuItem55: TMenuItem;
    MenuItem56: TMenuItem;
    MenuItem57: TMenuItem;
    MenuItem58: TMenuItem;
    MenuItem59: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem60: TMenuItem;
    MenuItem61: TMenuItem;
    MenuItem62: TMenuItem;
    MenuItem63: TMenuItem;
    MenuItem64: TMenuItem;
    MenuItem65: TMenuItem;
    MenuItem66: TMenuItem;
    MenuItem67: TMenuItem;
    MenuItem68: TMenuItem;
    MenuItem69: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem70: TMenuItem;
    MenuItem71: TMenuItem;
    MenuItem72: TMenuItem;
    MenuItem73: TMenuItem;
    MenuItem74: TMenuItem;
    MenuItem75: TMenuItem;
    MenuItem76: TMenuItem;
    MenuItem77: TMenuItem;
    MenuItem78: TMenuItem;
    MenuItem79: TMenuItem;
    MenuItem80: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    OpenDialog1: TOpenDialog;
    OpenDialog2: TOpenDialog;
    OpenDialog3: TOpenDialog;
    Panel1: TPanel;
    Panel2: TPanel;
    Panel3: TPanel;
    Panel4: TPanel;
    Panel5: TPanel;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    SaveDialog1: TSaveDialog;
    SaveDialog2: TSaveDialog;
    SaveDialog3: TSaveDialog;
    ScrollBar1: TScrollBar;
    ScrollBar2: TScrollBar;
    SelectDirectoryDialog1: TSelectDirectoryDialog;
    Separator1: TMenuItem;
    Separator10: TMenuItem;
    Separator11: TMenuItem;
    Separator12: TMenuItem;
    Separator13: TMenuItem;
    Separator14: TMenuItem;
    Separator15: TMenuItem;
    Separator16: TMenuItem;
    Separator17: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    Separator6: TMenuItem;
    Separator7: TMenuItem;
    Separator8: TMenuItem;
    Separator9: TMenuItem;
    Splitter1: TSplitter;
    Splitter2: TSplitter;
    StatusBar1: TStatusBar;
    ToolBar1: TToolBar;
    ToolButton1: TToolButton;
    ToolButton10: TToolButton;
    ToolButton11: TToolButton;
    ToolButton12: TToolButton;
    ToolButton13: TToolButton;
    ToolButton14: TToolButton;
    ToolButton15: TToolButton;
    ToolButton16: TToolButton;
    ToolButton17: TToolButton;
    ToolButton18: TToolButton;
    ToolButton2: TToolButton;
    ToolButton3: TToolButton;
    ToolButton4: TToolButton;
    ToolButton5: TToolButton;
    ToolButton6: TToolButton;
    ToolButton7: TToolButton;
    ToolButton8: TToolButton;
    ToolButton9: TToolButton;
    TreeView1: TTreeView;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormMouseWheelDown(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure FormMouseWheelUp(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure FormShow(Sender: TObject);
    Procedure ListBox1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
      );
    Procedure ListBox1MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure ListView1ColumnClick(Sender: TObject; Column: TListColumn);
    Procedure ListView1DblClick(Sender: TObject);
    Procedure ListView1SelectItem(Sender: TObject; Item: TListItem;
      Selected: Boolean);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem13Click(Sender: TObject);
    Procedure MenuItem14Click(Sender: TObject);
    Procedure MenuItem15Click(Sender: TObject);
    Procedure MenuItem16Click(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem18Click(Sender: TObject);
    Procedure MenuItem19Click(Sender: TObject);
    Procedure MenuItem20Click(Sender: TObject);
    Procedure MenuItem21Click(Sender: TObject);
    Procedure MenuItem22Click(Sender: TObject);
    Procedure MenuItem23Click(Sender: TObject);
    Procedure MenuItem24Click(Sender: TObject);
    Procedure MenuItem25Click(Sender: TObject);
    Procedure MenuItem27Click(Sender: TObject);
    Procedure MenuItem28Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem31Click(Sender: TObject);
    Procedure MenuItem32Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem42Click(Sender: TObject);
    Procedure MenuItem43Click(Sender: TObject);
    Procedure MenuItem80Click(Sender: TObject);
    Procedure MenuItem44Click(Sender: TObject);
    Procedure MenuItem46Click(Sender: TObject);
    Procedure MenuItem48Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem51Click(Sender: TObject);
    Procedure MenuItem52Click(Sender: TObject);
    Procedure MenuItem53Click(Sender: TObject);
    Procedure MenuItem54Click(Sender: TObject);
    Procedure MenuItem57Click(Sender: TObject);
    Procedure MenuItem58Click(Sender: TObject);
    Procedure MenuItem59Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem60Click(Sender: TObject);
    Procedure MenuItem61Click(Sender: TObject);
    Procedure MenuItem63Click(Sender: TObject);
    Procedure MenuItem64Click(Sender: TObject);
    Procedure MenuItem65Click(Sender: TObject);
    Procedure MenuItem66Click(Sender: TObject);
    Procedure MenuItem68Click(Sender: TObject);
    Procedure MenuItem69Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem72Click(Sender: TObject);
    Procedure MenuItem73Click(Sender: TObject);
    Procedure MenuItem75Click(Sender: TObject);
    Procedure MenuItem78Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
    Procedure PopupMenu1Popup(Sender: TObject);
    Procedure ToolButton16Click(Sender: TObject);
    Procedure ToolButton17Click(Sender: TObject);
    Procedure TreeView1DblClick(Sender: TObject);
    Procedure TreeView1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
  private
    fProject: TProject;
    fFiles: TProjectFilesInfo;
    fMissingFiles, fFailedFiles: Integer; // Siehe TReportData
    fUnitIndex: TStringList; // Die UnitNames aus fFiles in Kleinbuchstaben, Objects = Index in fFiles
    fLoadLastProject: TLoadLastProject;
    fdefcaption: String;
    fProjectLoaded: Boolean; // False, so lange die Startseite zu sehen ist
    fProjectInfo: String; // Kurzübersicht über das Projekt für die Statuszeile
    fRecent: TStringList; // Die zuletzt geöffneten Projekte
    fListSort: Integer; // Spalte nach der die Unit Liste sortiert ist
    fListSortDescending: Boolean;
    fUpdatingSelection: Boolean;
    fChangedInCaption: Boolean;
    fAnalysisFiles: Array[TAnalysis] Of TStringArray; // Die Dateien welche im Fenster der Analyse gerade zu sehen sind, Nil = Alle

    Procedure ShowStartupInfo;
    Procedure HideStartupInfo;
    Function StoreChanges(): Boolean; // Fragt ob nicht gespeicherte Änderungen gespeichert werden sollen, False wenn der User abgebrochen hat
    Procedure CloseProject; // Zurück zur Startseite
    Function AskForLastProject(Const aFilename: String): Boolean; // True, wenn das Projekt beim Programmstart geladen werden soll
    Procedure SetLoadLastProject(aValue: TLoadLastProject);
    Procedure ImportLPI(aFilename: String);
    Procedure ImportFolder(aFolder: String);
    Procedure SetFileInfos(Const aFiles: TProjectFilesInfo); // Der einzige Weg fFiles zu ändern
    Procedure ShowError(Const aText: String); // Als Dialog, oder in der Konsole
    Procedure RunReport;
    Procedure RememberProject(Const aFilename: String); // Als letztes Projekt
    Function ReportData: TReportData; // Graph muss der Aufrufer wieder freigeben
    Function UnitIndex(Const aUnitName: String): Integer; // Index in fFiles, -1 wenn die Unit nicht teil des Projektes ist
    Procedure UpdateFileDependencies();

    Procedure Startup(Data: PtrInt); // Lädt das Projekt, nach dem alle Fenster erzeugt wurden
    Procedure OnIdle(Sender: TObject; Var Done: Boolean);
    Procedure UpdateCaption;
    Procedure UpdateControls; // Sperrt alles was gerade keinen Sinn macht
    Procedure UpdateStatus;
    Procedure UpdateUnitList;
    Procedure UpdateDetails; // "Uses / Used by" der angewählten Units
    Procedure SelectUnit(NodeIndex: Integer); // Wählt eine Unit an und macht sie sichtbar

    Procedure LoadRecent;
    Procedure AddRecent(aFilename: String);
    Procedure RemoveRecent(aFilename: String);
    Procedure UpdateRecent;
    Procedure RecentClick(Sender: TObject);
    Procedure OpenRecent(Index: PtrInt);

    Procedure GraphboxDblClick(Sender: TObject);
    Procedure GraphboxSelectionChanged(Sender: TObject);
    Procedure GraphboxViewChanged(Sender: TObject);
    Procedure GraphboxNodesMoved(Sender: TObject);
    Function GraphboxGetNodeHint(Sender: TObject; NodeIndex: Integer): String;
    Function GraphboxGetNodeStripe(Sender: TObject; NodeIndex: Integer): TColor;
    Function EdgeExists(StartNode, EndNode: Integer): Boolean;
    Function MostComplexMethod(FileIndex: Integer): Integer; // Index in fFiles[].Methods, -1 wenn es keine gibt
    Function GetSelectedFileList(): TProjectFilesInfo;
    Function GetUnitSearchPaths(): TPathList; // Alle Ordner in denen die Units liegen können, "Absolut"

    Function AnalysisForm(aAnalysis: TAnalysis): TForm;
    Function LoadAnalysis(aAnalysis: TAnalysis): Boolean; // False, wenn es nichts zum Anzeigen gibt
    Procedure ShowAnalysis(aAnalysis: TAnalysis); // Zeigt die angewählten Units an
    Procedure UpdateAnalyses; // Aktualisiert alle offenen Fenster
    Procedure CloseAnalyses;
    Procedure OnCodeSaved(Sender: TObject);

    Function CalculateProject(): Boolean; // False, wenn der User abgebrochen hat oder der Ordner fehlt, fFiles und der Graph sind dann unverändert
  public
    Procedure LoadProject(aFilename: String);
    Procedure SaveProject(aFilename: String);
  End;

Var
  Form1: TForm1;

  (*
   * True, wenn das Programm nur per Kommandozeile einen Bericht erstellen soll (es gibt dann keine Fenster), siehe RunReport
   *)
Function IsReportMode: Boolean;

Implementation

{$R *.lfm}

Uses LCLIntf, LCLType, IniFiles, Math, StrUtils, LazFileUtils
  , uDOMXML
  , Unit2 // Projekt Einstellungen
  , unit3 // Klassen Ansicht
  , unit4 // Code Counter
  , unit5 // CC
  , unit6 // CC / Line Übersicht diverser Dateien
  // , unit7 // Project editor
  , unit8 // Callgraph
  // , unit9 // Node detail Info
  // , unit10 // Select Node form
  , Unit11 // Chart Statistics
  // , Unit12 // AddSearchpath
  , unit13 // Code Window
  , Unit14 // Progress
  , Unit15 // Risks
  , Unit16 // Report
  , uformtools
  , uprojectscan
  ;

Const
  EmptyGraphText = 'No units found.' + LineEnding + 'Please check the file list in the project settings (F4).';

(*
 * Ein Projekt ist eine .fpu oder .lpi Datei, oder ein Ordner
 *)
Function ProjectExists(Const aFilename: String): Boolean;
Begin
  result := FileExists(aFilename) Or DirectoryExists(aFilename);
End;

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  IniPropStorage1.IniFileName := GetAppConfigFile(false);
  fdefcaption := 'FPC Understand ver. ' + Version + ' by Corpsman';
  caption := fdefcaption;
  Panel1.DoubleBuffered := true;
  GraphBox1 := TGraphView.Create(self);
  GraphBox1.Name := 'GraphBox1';
  GraphBox1.Parent := Panel1;
  GraphBox1.Align := alClient;
  GraphBox1.HorzScrollBar := ScrollBar1;
  GraphBox1.VertScrollBar := ScrollBar2;
  GraphBox1.OnDblClick := @GraphboxDblClick;
  GraphBox1.OnNodesMoved := @GraphboxNodesMoved;
  GraphBox1.OnSelectionChanged := @GraphboxSelectionChanged;
  GraphBox1.OnViewChanged := @GraphboxViewChanged;
  GraphBox1.OnGetNodeHint := @GraphboxGetNodeHint;
  GraphBox1.OnGetNodeStripe := @GraphboxGetNodeStripe;
  GraphBox1.PopupMenu := PopupMenu1;
  GraphBox1.AddLegend(clBlack, 'uses in interface');
  GraphBox1.AddLegend(ColorImplementationUse, 'uses in implementation', true);
  GraphBox1.DashedEdgeColor := ColorImplementationUse;
  GraphBox1.LegendUses := 'used by the selected unit';
  GraphBox1.LegendUsedBy := 'uses the selected unit';
  GraphBox1.EmptyText := EmptyGraphText;
  fProject := TProject.Create();
  fUnitIndex := TStringList.Create;
  fUnitIndex.CaseSensitive := true;
  fUnitIndex.UseLocale := false;
  fUnitIndex.Sorted := true;
  fRecent := TStringList.Create;
  fListSort := 0;
  fListSortDescending := false;
  fUpdatingSelection := false;
  MenuItem15.Checked := IniPropStorage1.ReadBoolean('Grid', true);
  GraphBox1.Grid := MenuItem15.Checked;
  MenuItem64.Checked := IniPropStorage1.ReadBoolean('HideIndirect', false);
  ToolButton17.Down := MenuItem64.Checked;
  GraphBox1.HideIndirectEdges := MenuItem64.Checked;
  MenuItem66.Checked := IniPropStorage1.ReadBoolean('UnitList', true);
  Case lowercase(IniPropStorage1.ReadString('LoadLastProject', '')) Of
    'always': SetLoadLastProject(llAlways);
    'never': SetLoadLastProject(llNever);
  Else
    SetLoadLastProject(llAsk);
  End;
  LoadRecent;
  ShowStartupInfo;
  Application.AddOnIdleHandler(@OnIdle);
  Application.QueueAsyncCall(@Startup, 0);
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  // Nicht im FormCreate, sonst skaliert die LCL die gespeicherten Größen bei jedem Start noch mal
  RestoreWindowSize(self);
  If WindowState = wsNormal Then Begin // Das Zentrieren der LCL kennt nur die Größe vor dem Laden
    Left := Screen.WorkAreaLeft + (Screen.WorkAreaWidth - Width) Div 2;
    Top := Screen.WorkAreaTop + max(0, (Screen.WorkAreaHeight - Height - FrameHeight(self)) Div 2);
  End;
  Panel2.Width := EnsureRange(IniPropStorage1.ReadInteger('UnitListWidth', Panel2.Width), 150, 800);
End;

{$IFDEF Windows}
Function AttachConsole(dwProcessId: DWORD): LongBool; stdcall; external 'kernel32.dll';
Function GetStdHandle(nStdHandle: DWORD): THandle; stdcall; external 'kernel32.dll';
{$ENDIF}

Function IsReportMode: Boolean;
Var
  i: Integer;
Begin
  result := false;
  For i := 1 To ParamCount Do Begin
    If (ParamStr(i) = '--report') Or (ParamStr(i) = '--poster') Then result := true;
  End;
End;

Procedure TForm1.ShowError(Const aText: String);
Begin
  If Not IsReportMode() Then Begin
    showmessage(aText);
    exit;
  End;
{$IFDEF Windows}
  // Ein Programm mit Fenstern hat unter Windows erst mal keine Konsole
  If Not IsConsole Then Begin
    AttachConsole(DWORD(-1)); // Klappt nicht, wenn die Ausgabe umgeleitet ist oder es keine Konsole gibt
    If (GetStdHandle(DWORD(-12)) = 0) Or (GetStdHandle(DWORD(-12)) = THandle(-1)) Then exit;
    IsConsole := true;
    SysInitStdIO;
  End;
{$ENDIF}
  writeln(StdErr, aText);
  Flush(StdErr);
End;

Function TForm1.ReportData: TReportData;
Begin
  result.Files := fFiles;
  result.Project := fProject;
  result.Graph := GraphBox1.RenderToDrawing(false);
  result.ProgramVersion := Version;
  result.MissingFiles := fMissingFiles;
  result.FailedFiles := fFailedFiles;
End;

(*
 * FPC_Understand <Projekt> --report <Datei.pdf oder .md> [--short] [--poster <Datei.pdf>] [--a3]
 *)
Procedure TForm1.RunReport;
Var
  aProject, aReport, aPoster, s: String;
  i: Integer;
  Short: Boolean;
  Settings: TPosterSettings;
  Data: TReportData;
Begin
  ExitCode := 1;
  aProject := '';
  aReport := '';
  aPoster := '';
  Short := false;
  Settings.A3 := false;
  Settings.Zoom := 100;
  Data := Default(TReportData);
  Try
    Try
      i := 1;
      While i <= ParamCount Do Begin
        s := ParamStr(i);
        Case s Of
          '--report', '--poster': Begin
              If (i = ParamCount) Or (copy(ParamStr(i + 1), 1, 2) = '--') Then Raise Exception.Create('Missing filename after ' + s);
              inc(i);
              If s = '--report' Then aReport := ExpandFileName(ParamStr(i))
              Else aPoster := ExpandFileName(ParamStr(i));
            End;
          '--short': Short := true;
          '--a3': Settings.A3 := true;
        Else Begin
            If copy(s, 1, 2) = '--' Then Raise Exception.Create('Unknown parameter: ' + s);
            If aProject <> '' Then Raise Exception.Create('More than one project: ' + s);
            aProject := s;
          End;
        End;
        inc(i);
      End;
      If aProject = '' Then Raise Exception.Create('Usage: FPC_Understand <project> --report <file.pdf or file.md> [--short] [--poster <file.pdf>] [--a3]');
      LoadProject(aProject);
      If Not fProjectLoaded Or (length(fFiles) = 0) Then Raise Exception.Create('There are no units to analyze.');
      Data := ReportData;
      If aReport <> '' Then CreateReport(aReport, Data, Not Short);
      If aPoster <> '' Then CreatePoster(aPoster, Data.Graph, fProject.Name, Version, Settings);
      ExitCode := 0;
    Except
      On av: Exception Do ShowError('Error: ' + av.Message);
    End;
  Finally
    Data.Graph.Free;
    Application.Terminate;
  End;
End;

Procedure TForm1.MenuItem80Click(Sender: TObject);
Var
  Data: TReportData;
Begin
  // Create report
  If length(fFiles) = 0 Then Begin
    showmessage('There are no units to analyze, please check the file list in the project settings (F4).');
    exit;
  End;
  Form13.StoreComments; // Die Kommentare der gerade geöffneten Datei
  Data := ReportData;
  Try
    Form16.Execute(Data);
  Finally
    Data.Graph.Free;
  End;
End;

Procedure TForm1.Startup(Data: PtrInt);
Var
  lp: String;
  i: Integer;
Begin
  For i := 0 To Screen.CustomFormCount - 1 Do Begin
    If (Screen.CustomForms[i] <> self) And (Screen.CustomForms[i].BorderStyle = bsSizeable) Then RestoreWindowSize(Screen.CustomForms[i]);
  End;
  Form13.OnSaved := @OnCodeSaved;
  If IsReportMode() Then Begin
    RunReport;
    exit;
  End;
  // A project that is passed as param overrules the last project and is always loaded
  If ParamCount >= 1 Then Begin
    If ProjectExists(ParamStr(1)) Then Begin
      LoadProject(ParamStr(1));
      exit;
    End;
    showmessage('Error, could not find: ' + ParamStr(1));
  End;
  lp := IniPropStorage1.ReadString('LastProject', '');
  If (lp <> '') And ProjectExists(lp) And AskForLastProject(lp) Then Begin
    LoadProject(lp);
  End;
End;

Function TForm1.AskForLastProject(Const aFilename: String): Boolean;
Var
  Dialog: TTaskDialog;
Begin
  result := fLoadLastProject = llAlways;
  If fLoadLastProject <> llAsk Then exit;
  Dialog := TTaskDialog.Create(Nil);
  Try
    Dialog.Caption := 'FPC Understand';
    Dialog.Title := 'Load the last project?';
    Dialog.Text := aFilename + LineEnding + LineEnding + 'Large projects can take a while. All recent projects are also listed on the start page.';
    Dialog.CommonButtons := [tcbYes, tcbNo];
    Dialog.DefaultButton := tcbYes;
    Dialog.MainIcon := tdiQuestion;
    Dialog.Flags := [tfAllowDialogCancellation, tfPositionRelativeToWindow];
    Dialog.VerificationText := 'Do not ask again (can be changed in the menu "File")';
    If Not Dialog.Execute Then exit;
    result := Dialog.ModalResult = mrYes;
    // Wer den Dialog nur schließt hat sich nicht entschieden
    If (tfVerificationFlagChecked In Dialog.Flags) And (Dialog.ModalResult In [mrYes, mrNo]) Then Begin
      If result Then SetLoadLastProject(llAlways)
      Else SetLoadLastProject(llNever);
    End;
  Finally
    Dialog.Free;
  End;
End;

Procedure TForm1.SetLoadLastProject(aValue: TLoadLastProject);
Const
  Names: Array[TLoadLastProject] Of String = ('ask', 'always', 'never');
Begin
  fLoadLastProject := aValue;
  IniPropStorage1.WriteString('LoadLastProject', Names[aValue]);
  MenuItem75.Checked := aValue = llAsk;
  MenuItem76.Checked := aValue = llAlways;
  MenuItem77.Checked := aValue = llNever;
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  Application.RemoveOnIdleHandler(@OnIdle);
  fRecent.Free;
  fUnitIndex.Free;
  fProject.Free;
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Begin
  If (length(FileNames) = 0) Or (Application.ModalLevel > 0) Then exit; // z.B. während gerade ein Projekt geladen wird
  If StoreChanges() Then LoadProject(FileNames[0]);
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Var
  InEdit: Boolean;
Begin
  If Not fProjectLoaded Then exit;
  InEdit := ActiveControl Is TCustomEdit;
  // Alles was nicht als ShortCut eines Menüs geht, weil es entweder mehrere Tasten gibt, oder diese im Editfeld gebraucht werden
  If (ssCtrl In Shift) And (Key = VK_OEM_PLUS) Then Begin
    MenuItem58Click(Nil);
    Key := 0;
  End;
  If (ssCtrl In Shift) And (Key = VK_OEM_MINUS) Then Begin
    MenuItem59Click(Nil);
    Key := 0;
  End;
  If (ssCtrl In Shift) And (Key = VK_A) And (Not InEdit) Then Begin
    GraphBox1.SelectAll;
    Key := 0;
  End;
  If (Key = VK_ESCAPE) And (Shift = []) Then Begin
    If InEdit And (Edit1.Text <> '') Then Begin
      Edit1.Text := '';
    End
    Else Begin
      GraphBox1.SelectNode(-1);
    End;
    Key := 0;
  End;
End;

Procedure TForm1.FormMouseWheelDown(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; Var Handled: Boolean);
Begin
  Handled := GraphBox1.HandleMouseWheel(Shift, -1, Mouse.CursorPos);
End;

Procedure TForm1.FormMouseWheelUp(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; Var Handled: Boolean);
Begin
  Handled := GraphBox1.HandleMouseWheel(Shift, 1, Mouse.CursorPos);
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Var
  i: Integer;
Begin
  IniPropStorage1.WriteBoolean('Grid', MenuItem15.Checked);
  IniPropStorage1.WriteBoolean('HideIndirect', MenuItem64.Checked);
  IniPropStorage1.WriteBoolean('UnitList', MenuItem66.Checked);
  IniPropStorage1.WriteInteger('UnitListWidth', Panel2.Width);
  For i := 0 To Screen.CustomFormCount - 1 Do Begin
    If Screen.CustomForms[i].BorderStyle = bsSizeable Then StoreWindowSize(Screen.CustomForms[i]);
  End;
  If StoreChanges() Then Begin
    CloseAnalyses;
  End
  Else Begin
    CanClose := false;
  End;
End;

Function TForm1.StoreChanges(): Boolean;
Begin
  If Not Form13.CloseFile() Then exit(false); // Übernimmt auch die Kommentare
  result := true;
  If Not fProject.Changed Then exit;
  Case Application.MessageBox(pchar('Do you want to save the changes of "' + fProject.Name + '"?'), 'Question', MB_ICONQUESTION Or MB_YESNOCANCEL) Of
    ID_YES: Begin
        MenuItem4Click(Nil);
        result := Not fProject.Changed; // Im "Save as" Dialog kann auch noch abgebrochen werden
      End;
    ID_NO: result := true;
  Else Begin
      result := false;
    End;
  End;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  // Click to Load *.lpi
  MenuItem51Click(Nil);
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Load a FPU-Project
  MenuItem3Click(Nil);
End;

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  // Import a folder
  MenuItem73Click(Nil);
End;

Procedure TForm1.MenuItem10Click(Sender: TObject);
Begin
  // Order all visible Nodes as Circle
  GraphBox1.ArrangeAsCircle;
  fProject.Change();
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Hide Externals = Alle die die nicht in fFiles sind !
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If UnitIndex(GraphBox1.Graph.GetNodeName(i)) = -1 Then Begin // Wir schalten nur ab, nicht an !
      GraphBox1.Graph.HideNode(i);
      GraphBox1.Graph.DeSelect(i);
    End;
  End;
  MenuItem63.Checked := false;
  ToolButton16.Down := false;
  GraphBox1.Invalidate;
  UpdateUnitList;
  GraphboxSelectionChanged(Nil);
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Var
  i: Integer;
  Hidden: TIntegerDynArray;
Begin
  // Show all
  Hidden := Nil;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If Not GraphBox1.Graph.IsNodeVisible(i) Then Begin
      setlength(Hidden, length(Hidden) + 1);
      Hidden[high(Hidden)] := i;
    End;
  End;
  GraphBox1.Graph.ShowAllNodes();
  GraphBox1.SeparateNodes(Hidden); // Alles was bisher Unsichtbar war soll nicht auf den anderen liegen
  MenuItem63.Checked := true;
  ToolButton16.Down := true;
  GraphBox1.FitToWindow;
  UpdateUnitList;
End;

Procedure TForm1.MenuItem13Click(Sender: TObject);
Begin
  // Show Statistiks
  ShowAnalysis(aStatistics);
End;

Procedure TForm1.MenuItem14Click(Sender: TObject);
Begin
  // Show Classes
  ShowAnalysis(aClasses);
End;

Procedure TForm1.MenuItem15Click(Sender: TObject);
Begin
  // Enable Disable "Grid"
  GraphBox1.Grid := MenuItem15.Checked;
  If MenuItem15.Checked Then Begin
    GraphBox1.AlignToGrid;
    fProject.Change();
  End;
End;

Procedure TForm1.MenuItem16Click(Sender: TObject);
Begin
  // Reload Dependencies
  CalculateProject();
End;

Procedure TForm1.MenuItem17Click(Sender: TObject);
Begin
  // Mark Cycles
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Graph.MarkCycles();
  GraphBox1.Invalidate;
  If GraphBox1.MarkedCount = 0 Then Showmessage('No cycles found, no unit uses itself via other units.');
End;

Procedure TForm1.MenuItem18Click(Sender: TObject);
Begin
  // Clear Marks
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem19Click(Sender: TObject);
Var
  i: Integer;
  b: Boolean;
Begin
  // Mark all Childs
  b := false;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      b := true;
      GraphBox1.Graph.MarkFistGenChilds(i);
    End;
  End;
  If b Then Begin
    GraphBox1.Invalidate;
  End
  Else Begin
    Showmessage('Please select at least one unit first.');
  End;
End;

Procedure TForm1.MenuItem20Click(Sender: TObject);
Var
  i: Integer;
  b: Boolean;
Begin
  // Mark all Childs recursive
  b := false;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      b := true;
      GraphBox1.Graph.MarkAllChilds(i);
    End;
  End;
  If b Then Begin
    GraphBox1.Invalidate;
  End
  Else Begin
    Showmessage('Please select at least one unit first.');
  End;
End;

Procedure TForm1.MenuItem21Click(Sender: TObject);
Var
  i: Integer;
  b: Boolean;
Begin
  // Mark all parents
  b := false;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      b := true;
      GraphBox1.Graph.MarkFistGenParents(i);
    End;
  End;
  If b Then Begin
    GraphBox1.Invalidate;
  End
  Else Begin
    Showmessage('Please select at least one unit first.');
  End;
End;

Procedure TForm1.MenuItem22Click(Sender: TObject);
Var
  i: Integer;
  b: Boolean;
Begin
  // Mark all parents recursive
  b := false;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      b := true;
      GraphBox1.Graph.MarkAllParents(i);
    End;
  End;
  If b Then Begin
    GraphBox1.Invalidate;
  End
  Else Begin
    Showmessage('Please select at least one unit first.');
  End;
End;

Procedure TForm1.MenuItem23Click(Sender: TObject);
Begin
  // MarkNodesWithNoParents
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Graph.MarkNodesWithNoParents();
  GraphBox1.Invalidate;
  If GraphBox1.MarkedCount = 0 Then Showmessage('Each unit is used by at least one other unit.');
End;

Procedure TForm1.MenuItem24Click(Sender: TObject);
Var
  i, j: Integer;
  n: TNode;
  HasChild: Boolean;
Begin
  // MarkNodesWithNoChildrens, ausgeblendete Units (z.B. die Externen) zählen nicht als Kinder
  GraphBox1.Graph.UndoMarkings;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    HasChild := false;
    For j := 0 To high(n.Edges) Do Begin
      If GraphBox1.Graph.IsNodeVisible(n.Edges[j].EndIndex) Then HasChild := true;
    End;
    If Not HasChild Then GraphBox1.Graph.MarkNode(i);
  End;
  GraphBox1.Invalidate;
  If GraphBox1.MarkedCount = 0 Then Showmessage('Each unit uses at least one other unit.');
End;

Procedure TForm1.MenuItem25Click(Sender: TObject);
Begin
  // Show CC
  ShowAnalysis(aComplexity);
End;

Procedure TForm1.MenuItem44Click(Sender: TObject);
Begin
  // Show Callgraph
  ShowAnalysis(aCallgraph);
End;

Procedure TForm1.MenuItem46Click(Sender: TObject);
Begin
  // Show Chart Statistics
  ShowAnalysis(aCharts);
End;

Procedure TForm1.MenuItem48Click(Sender: TObject);
Begin
  // Order All visible Nodes with LvlGraph
  Screen.Cursor := crHourGlass;
  Try
    GraphBox1.ArrangeByDependency;
  Finally
    Screen.Cursor := crDefault;
  End;
  GraphBox1.FitToWindow;
  fProject.Change();
End;

Procedure TForm1.MenuItem27Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // Hide Selected
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Visible := false;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem28Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // Show Selected
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Visible := true;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Begin
  // New Project
  If Not StoreChanges() Then exit;
  IniPropStorage1.WriteString('LastProject', '');
  CloseProject;
End;

Procedure TForm1.CloseProject;
Begin
  CloseAnalyses;
  fProject.Clear;
  SetFileInfos(Nil);
  GraphBox1.Graph.Clear;
  ShowStartupInfo;
End;

Procedure TForm1.SetFileInfos(Const aFiles: TProjectFilesInfo);
Var
  i: Integer;
Begin
  fFiles := aFiles;
  fUnitIndex.Clear;
  For i := 0 To high(fFiles) Do Begin
    fUnitIndex.AddObject(lowercase(fFiles[i].UnitName), TObject(PtrInt(i)));
  End;
End;

Function TForm1.UnitIndex(Const aUnitName: String): Integer;
Begin
  If fUnitIndex.Find(lowercase(aUnitName), result) Then Begin
    result := PtrInt(fUnitIndex.Objects[result]);
  End
  Else Begin
    result := -1;
  End;
End;

Procedure TForm1.MenuItem31Click(Sender: TObject);
Var
  i: integer;
  aList: TProjectFilesInfo;
  fn: String;
  sp: TPathList;
  AtLeastOneSelected: Boolean;
Begin
  // Open Selected Node Folder
  aList := GetSelectedFileList();
  If aList = fFiles Then Begin
    // Entweder es wurde nichts gewählt, oder es wurde eine Datei gewählt die nicht teil des Projektes ist.
    sp := GetUnitSearchPaths();
    AtLeastOneSelected := false;
    For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
      If GraphBox1.Graph.Node[i].Selected Then Begin
        AtLeastOneSelected := true;
        fn := SearchFileInSearchPaths(sp, GraphBox1.Graph.Node[i].Caption);
        If fn <> '' Then Begin
          OpenURL(ExtractFilePath(fn));
        End
        Else Begin
          showmessage('Error, unable to locate: ' + GraphBox1.Graph.Node[i].Caption);
        End;
      End;
    End;
    If Not AtLeastOneSelected Then Begin
      showmessage('Error, nothing selected.');
    End;
  End
  Else Begin
    For i := 0 To high(aList) Do Begin
      fn := aList[i].Filename;
      fn := ConcatRelativePath(fProject.RootFolder, fn);
      OpenURL(ExtractFilePath(fn));
    End;
  End;
End;

Procedure TForm1.MenuItem32Click(Sender: TObject);
Var
  aList: TProjectFilesInfo;
  sp: TPathList;
  AtLeastOneSelected: Boolean;
  i: Integer;
  fn: String;
  LPIFile: TDOMXML;
  NeedStore: Boolean;
  lpiFilename: String;
Begin
  // Add Selected node to lpi file
  lpiFilename := ConcatRelativePath(fProject.RootFolder, fProject.LPISource);
  LPIFile := TDOMXML.Create;
  If Not LPIFile.LoadFromFile(lpiFilename) Then Begin
    LPIFile.free;
    showmessage('Error, no valid .lpi file.');
    exit;
  End;
  aList := GetSelectedFileList();
  If aList = fFiles Then Begin
    // Entweder es wurde nichts gewählt, oder es wurde eine Datei gewählt die nicht teil des Projektes ist.
    sp := GetUnitSearchPaths();
    AtLeastOneSelected := false;
    NeedStore := true;
    For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
      If GraphBox1.Graph.Node[i].Selected Then Begin
        AtLeastOneSelected := true;
        fn := SearchFileInSearchPaths(sp, GraphBox1.Graph.Node[i].Caption);
        If fn = '' Then Begin
          showmessage('Error, unable to find: ' + GraphBox1.Graph.Node[i].Caption + LineEnding +
            'Please select by hand.');
          If OpenDialog2.Execute Then Begin
            fn := OpenDialog2.FileName;
          End;
        End;
        If fn <> '' Then Begin
          If AddFileToLPIFile(ExtractFilePath(lpiFilename), LPIFile, fn) = -1 Then Begin
            NeedStore := false; // Ein Fehler wir speichern nix !
          End;
        End
        Else Begin
          showmessage(GraphBox1.Graph.Node[i].Caption + ' will not be added.');
        End;
      End;
    End;
    If Not AtLeastOneSelected Then Begin
      NeedStore := false;
      showmessage('Error, nothing selected.');
    End;
  End
  Else Begin
    NeedStore := true;
    For i := 0 To high(aList) Do Begin
      fn := aList[i].Filename;
      fn := ConcatRelativePath(fProject.RootFolder, fn);
      If AddFileToLPIFile(ExtractFilePath(lpiFilename), LPIFile, fn) = -1 Then Begin
        NeedStore := false; // Ein Fehler wir speichern nix !
      End;
    End;
  End;
  If NeedStore Then Begin
    Try
      SaveLPIFile(LPIFile, lpiFilename);
    Except
      ShowMessage('Error, unable to store: ' + fProject.LPISource);
    End;
    CalculateProject; // Wir haben im Projekt was geänder, dann muss die Graphbox auch aktualisiert werden.
  End;
  LPIFile.free;
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Begin
  // Load Project
  If fRecent.Count > 0 Then OpenDialog1.InitialDir := ExtractFilePath(fRecent[0]);
  If OpenDialog1.Execute And StoreChanges() Then Begin
    LoadProject(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem42Click(Sender: TObject);
Var
  lpiFilename, fn, s: String;
  LPIFile: TDOMXML;
  NeedStore: Boolean;
  aList: TProjectFilesInfo;
  i: Integer;
Begin
  // Remove Selected Node from .lpi File
  aList := GetSelectedFileList();
  If aList = fFiles Then Begin
    showmessage('Nothing valid selected.');
    exit; // Sonst würden alle Dateien aus dem .lpi File entfernt
  End;
  s := '';
  For i := 0 To high(aList) Do Begin
    s := s + LineEnding + aList[i].Filename;
  End;
  If id_yes <> Application.MessageBox(pchar('Do you really want to remove the following files from the .lpi file?' + LineEnding + s), 'Question', MB_ICONQUESTION Or MB_YESNO) Then Begin
    exit;
  End;
  lpiFilename := ConcatRelativePath(fProject.RootFolder, fProject.LPISource);
  LPIFile := TDOMXML.Create;
  If Not LPIFile.LoadFromFile(lpiFilename) Then Begin
    LPIFile.free;
    showmessage('Error, no valid .lpi file.');
    exit;
  End;
  NeedStore := true;
  For i := 0 To high(aList) Do Begin
    fn := aList[i].Filename;
    fn := ConcatRelativePath(fProject.RootFolder, fn);
    If RemoveFileFromLPIFile(ExtractFilePath(lpiFilename), LPIFile, fn) = rrError Then Begin
      showmessage('Error, "' + aList[i].Filename + '" is not listed in the .lpi file, nothing was changed.');
      NeedStore := false; // Ein Fehler wir speichern nix !
    End;
  End;
  If NeedStore Then Begin
    Try
      SaveLPIFile(LPIFile, lpiFilename);
    Except
      ShowMessage('Error, unable to store: ' + fProject.LPISource);
    End;
    CalculateProject; // Wir haben im Projekt was geänder, dann muss die Graphbox auch aktualisiert werden.
  End;
  LPIFile.free;
End;

Procedure TForm1.MenuItem43Click(Sender: TObject);
Begin
  // Export as image
  SaveDialog2.FileName := fProject.Name + '.svg';
  If SaveDialog2.Execute Then GraphBox1.SaveToImage(SaveDialog2.FileName);
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Save Project
  If Not fProjectLoaded Then exit;
  If fProject.Filename <> '' Then Begin
    SaveProject(fProject.Filename);
  End
  Else Begin
    MenuItem5Click(Nil);
  End;
End;

Procedure TForm1.MenuItem51Click(Sender: TObject);
Begin
  // New Project with .lpi File
  If fRecent.Count > 0 Then OpenDialog3.InitialDir := ExtractFilePath(fRecent[0]);
  If OpenDialog3.Execute And StoreChanges() Then Begin
    LoadProject(OpenDialog3.FileName);
  End;
End;

Procedure TForm1.MenuItem52Click(Sender: TObject);
Var
  list: TProjectFilesInfo;
Begin
  // Open Code
  list := GetSelectedFileList();
  If (GraphBox1.SelectedCount = 0) Or (length(list) = 0) Or ((length(list) = length(fFiles)) And (length(fFiles) > 1)) Then Begin
    showmessage('Please select a unit of the project first.');
    exit;
  End;
  form13.OpenFile(fProject, list[0].Filename);
End;

Procedure TForm1.MenuItem53Click(Sender: TObject);
Var
  c: TLineComments;
Begin
  c := fProject.GetLineComments();
  If high(c) = -1 Then Begin
    showmessage('Nothing to export.');
    exit;
  End;
  If SaveDialog3.Execute Then Begin
    ExportCommentsAsCSV(c, SaveDialog3.FileName);
  End;
End;

Procedure TForm1.MenuItem54Click(Sender: TObject);
Var
  c: TLineComments;
  i, j: Integer;
Begin
  // Mark Files with comments
  c := fProject.GetLineComments();
  If length(c) = 0 Then Begin
    showmessage('There are no comments in this project.' + LineEnding +
      'To add one, open the code of a unit and click on a line number.');
    exit;
  End;
  For i := 0 To high(c) Do Begin
    For j := 0 To high(fFiles) Do Begin
      If CompareFilenames(fFiles[j].Filename, c[i].Filename) = 0 Then Begin
        GraphBox1.Graph.MarkNode(GraphBox1.Graph.GetNodeIndexByName(fFiles[j].UnitName));
        break;
      End;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  // Save Project As
  If fProject.FileName <> '' Then Begin
    SaveDialog1.FileName := fProject.FileName;
  End
  Else Begin
    SaveDialog1.InitialDir := fProject.RootFolder;
    SaveDialog1.FileName := fProject.Name + '.fpu';
  End;
  If SaveDialog1.Execute Then Begin
    SaveProject(SaveDialog1.Filename);
  End;
End;

Procedure TForm1.MenuItem57Click(Sender: TObject);
Begin
  // Search unit
  If Not MenuItem66.Checked Then Begin
    MenuItem66.Checked := true;
    MenuItem66Click(Nil);
  End;
  Edit1.SetFocus;
  Edit1.SelectAll;
End;

Procedure TForm1.MenuItem58Click(Sender: TObject);
Begin
  GraphBox1.ZoomBy(1.25);
End;

Procedure TForm1.MenuItem59Click(Sender: TObject);
Begin
  GraphBox1.ZoomBy(1 / 1.25);
End;

Procedure TForm1.MenuItem60Click(Sender: TObject);
Begin
  GraphBox1.ZoomReset;
End;

Procedure TForm1.MenuItem61Click(Sender: TObject);
Begin
  GraphBox1.FitToWindow;
End;

Procedure TForm1.MenuItem63Click(Sender: TObject);
Var
  i: Integer;
  Externals: TIntegerDynArray;
Begin
  // Show / Hide Externals
  If MenuItem63.Checked Then Begin
    MenuItem11Click(Nil);
  End
  Else Begin
    Externals := Nil;
    For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
      If UnitIndex(GraphBox1.Graph.GetNodeName(i)) = -1 Then Begin
        GraphBox1.Graph.ShowNode(i);
        setlength(Externals, length(Externals) + 1);
        Externals[high(Externals)] := i;
      End;
    End;
    GraphBox1.SeparateNodes(Externals);
    MenuItem63.Checked := true;
    ToolButton16.Down := true;
    UpdateUnitList;
  End;
  GraphBox1.FitToWindow;
End;

Procedure TForm1.MenuItem64Click(Sender: TObject);
Begin
  // Hide indirect dependencies
  MenuItem64.Checked := Not MenuItem64.Checked;
  ToolButton17.Down := MenuItem64.Checked;
  GraphBox1.HideIndirectEdges := MenuItem64.Checked;
End;

Procedure TForm1.MenuItem65Click(Sender: TObject);
Begin
  // Show outline of hidden units
  GraphBox1.ShowHiddenNodes := MenuItem65.Checked;
End;

Procedure TForm1.MenuItem66Click(Sender: TObject);
Begin
  // Show unit list
  Panel2.Visible := fProjectLoaded And MenuItem66.Checked;
  Splitter1.Visible := Panel2.Visible;
  Splitter1.Left := Panel2.Width; // Sonst landet er ggf. Links von der Liste
End;

Procedure TForm1.MenuItem68Click(Sender: TObject);
Begin
  // Mouse and keyboard
  MessageDlg('Mouse and keyboard',
    'Click: select a unit, this highlights its dependencies' + LineEnding +
    'Ctrl + click: add or remove a unit from the selection' + LineEnding +
    'Double click: choose what to show of the unit' + LineEnding +
    'Drag a unit: move all selected units' + LineEnding +
    'Drag the background: select all units inside the rectangle' + LineEnding +
    LineEnding +
    'Ctrl + mouse wheel: zoom' + LineEnding +
    'Mouse wheel, shift + mouse wheel: scroll up / down, left / right' + LineEnding +
    'Drag with the middle mouse button (or space + left button): move the view' + LineEnding +
    LineEnding +
    'Ctrl + F: search a unit' + LineEnding +
    'Ctrl + A, Esc: select all units, select nothing' + LineEnding +
    'Ctrl + E: open the code of the selected unit' + LineEnding +
    'Ctrl + 1 .. 5: statistics, classes, complexity, callgraph, charts' + LineEnding +
    'F8, Ctrl + 0: fit to window, 100%', mtInformation, [mbOK], 0);
End;

Procedure TForm1.MenuItem69Click(Sender: TObject);
Begin
  // About
  MessageDlg('About', fdefcaption + LineEnding + LineEnding +
    'Static code analysis for Free Pascal projects.' + LineEnding +
    'https://github.com/PascalCorpsman/fpc_understand', mtInformation, [mbOK], 0);
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.MenuItem72Click(Sender: TObject);
Begin
  // Hide all but selected and connected
  GraphBox1.HideUnrelated;
  UpdateUnitList;
End;

Procedure TForm1.MenuItem73Click(Sender: TObject);
Begin
  // New Project from a folder
  If fRecent.Count > 0 Then SelectDirectoryDialog1.InitialDir := ExtractFilePath(fRecent[0]);
  If SelectDirectoryDialog1.Execute And StoreChanges() Then Begin
    LoadProject(SelectDirectoryDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem75Click(Sender: TObject);
Begin
  // Load last project at start: ask / always / never
  If Sender = MenuItem76 Then SetLoadLastProject(llAlways)
  Else If Sender = MenuItem77 Then SetLoadLastProject(llNever)
  Else SetLoadLastProject(llAsk);
End;

Procedure TForm1.MenuItem78Click(Sender: TObject);
Begin
  // Show risks
  ShowAnalysis(aRisks);
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Var
  Backup: TProject;
  WasLoaded: Boolean;
Begin
  // Project settings
  If Not form2.LoadProjectToLCL(fProject) Then exit;
  If form2.ShowModal = mrOK Then Begin
    WasLoaded := fProjectLoaded;
    Backup := TProject.Create;
    Try
      Backup.Assign(fProject);
      form2.GetProjectFromLCL(fProject);
      fProject.Change();
      HideStartupInfo;
      If (Not CalculateProject()) And WasLoaded Then Begin
        // Die Units auf dem Bildschirm passen nicht zu den neuen Einstellungen
        fProject.Assign(Backup);
        UpdateCaption;
        StatusBar1.Panels[1].Text := 'Canceled, the settings were not changed';
      End;
    Finally
      Backup.Free;
    End;
  End;
End;

Procedure TForm1.MenuItem9Click(Sender: TObject);
Begin
  // Center out of range nodes
  GraphBox1.ArrangeOutOfRange;
  fProject.Change();
End;

Procedure TForm1.UpdateFileDependencies;
Var
  i, j, si, ei, OldCount, NewCount: Integer;
  n: TNode;
  NewUnits, NewExternals: TIntegerDynArray;
  s: String;
Begin
  // 1. Alle bisherigen als "ungültig" markieren
  OldCount := GraphBox1.Graph.NodeCount;
  GraphBox1.Graph.DelallEdges;
  GraphBox1.Graph.MarkAllNodesAsNotAdded;
  // Ist ein Name nicht mehr eindeutig, dann behält die 1. Unit mit diesem Namen den bisherigen Knoten (und damit dessen Position)
  For i := 0 To high(fFiles) Do Begin
    s := ExtractFileNameOnly(fFiles[i].Filename);
    If (fFiles[i].UnitName = s) Or (UnitIndex(s) <> -1) Or (GraphBox1.Graph.GetNodeIndexByName(fFiles[i].UnitName) <> -1) Then Continue;
    j := GraphBox1.Graph.GetNodeIndexByName(s);
    If j = -1 Then Continue;
    n := GraphBox1.Graph.Node[j];
    n.Name := fFiles[i].UnitName;
    n.Caption := fFiles[i].UnitName;
    GraphBox1.Graph.Node[j] := n;
  End;
  // 2. Alle Beziehungen eintragen
  For i := 0 To high(fFiles) Do Begin
    si := GraphBox1.Graph.AddNode(fFiles[i].UnitName, fFiles[i].UnitName); // Die Datei ist teil des Projektes, also muss sie auch eine Node bekommen !
    For j := 0 To high(fFiles[i].UsesNames) Do Begin
      ei := GraphBox1.Graph.AddNode(fFiles[i].UsesNames[j], fFiles[i].UsesNames[j]);
      GraphBox1.Graph.AddEdge(si, ei, clblack, Nil, true);
    End;
    For j := 0 To high(fFiles[i].ImplementationUsesNames) Do Begin
      ei := GraphBox1.Graph.AddNode(fFiles[i].ImplementationUsesNames[j], fFiles[i].ImplementationUsesNames[j]);
      GraphBox1.Graph.AddEdge(si, ei, ColorImplementationUse, Nil, true);
    End;
  End;
  // 3. Alle die nicht erneut hinzugefügt wurden fliegen wieder raus
  NewCount := GraphBox1.Graph.NodeCount - OldCount; // Neue Knoten stehen immer am Ende
  GraphBox1.Graph.DeleteAllNodesNotMarkedAsAdded;
  NewUnits := Nil;
  NewExternals := Nil;
  // Alle Knoten die zwar eingetragen sind, aber nicht in der FileList stehen werden nun Grau eingefärbt, damit kann man dann gleich "Fehlkonfigurationen" sehen..
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    If UnitIndex(GraphBox1.Graph.Node[i].Name) = -1 Then Begin
      n.Color := ColorExternal;
      n.Visible := MenuItem63.Checked; // Hide Externals via default
      If i >= GraphBox1.Graph.NodeCount - NewCount Then Begin
        setlength(NewExternals, length(NewExternals) + 1);
        NewExternals[high(NewExternals)] := i;
      End;
    End
    Else Begin
      n.Color := clWhite;
      n.Visible := true;
      If i >= GraphBox1.Graph.NodeCount - NewCount Then Begin
        setlength(NewUnits, length(NewUnits) + 1);
        NewUnits[high(NewUnits)] := i;
      End;
    End;
    GraphBox1.Graph.Node[i] := n;
  End;
  If OldCount = 0 Then Begin // Beim 1. Mal machen wir das gleich für den User ;)
    GraphBox1.ArrangeByDependency;
    GraphBox1.FitToWindow;
  End
  Else Begin
    GraphBox1.ArrangeBelow(NewUnits); // Alles was schon da war, bleibt wo es ist
  End;
  GraphBox1.ArrangeBelow(NewExternals);
  GraphBox1.Invalidate;
End;

Procedure TForm1.ShowStartupInfo;
Begin
  fProjectLoaded := false;
  Panel1.Visible := false;
  Panel2.Visible := false;
  Splitter1.Visible := false;
  Panel3.Visible := true;
  fProjectInfo := '';
  UpdateRecent;
  UpdateCaption;
  UpdateStatus;
  UpdateControls;
End;

Procedure TForm1.HideStartupInfo;
Begin
  fProjectLoaded := true;
  Panel3.Visible := false;
  Panel1.Visible := true;
  MenuItem66Click(Nil); // Die Unit Liste, wenn sie gewünscht ist
  // Ohne Fokus springt dieser beim 1. Klick ins Suchfeld und schließt damit das gerade geöffnete Menü wieder
  If Visible And Panel1.CanFocus Then Panel1.SetFocus;
End;

Procedure TForm1.OnIdle(Sender: TObject; Var Done: Boolean);
Begin
  If fChangedInCaption <> (fProjectLoaded And fProject.Changed) Then UpdateCaption;
End;

Procedure TForm1.UpdateCaption;
Var
  s: String;
Begin
  fChangedInCaption := fProjectLoaded And fProject.Changed;
  s := fdefcaption;
  If fProjectLoaded Then s := s + ': ' + fProject.Name;
  If fChangedInCaption Then s := s + '*';
  Caption := s;
End;

Procedure TForm1.UpdateControls;
Var
  i: Integer;
  HasUnits, HasSelection: Boolean;
Begin
  HasUnits := fProjectLoaded And (length(fFiles) > 0);
  HasSelection := fProjectLoaded And (GraphBox1.SelectedCount > 0);
  For i := 1 To ToolBar1.ButtonCount - 1 Do Begin // Öffnen geht immer
    ToolBar1.Buttons[i].Enabled := HasUnits;
  End;
  ToolButton2.Enabled := fProjectLoaded;
  ToolButton3.Enabled := fProjectLoaded;
  MenuItem4.Enabled := fProjectLoaded;
  MenuItem5.Enabled := fProjectLoaded;
  MenuItem43.Enabled := HasUnits;
  MenuItem16.Enabled := fProjectLoaded;
  MenuItem53.Enabled := fProjectLoaded;
  For i := 0 To MenuItem50.Count - 1 Do MenuItem50.Items[i].Enabled := HasUnits;
  For i := 0 To MenuItem62.Count - 1 Do MenuItem62.Items[i].Enabled := fProjectLoaded;
  For i := 0 To MenuItem7.Count - 1 Do MenuItem7.Items[i].Enabled := HasUnits;
  MenuItem15.Enabled := true;
  MenuItem70.Enabled := HasSelection;
  MenuItem19.Enabled := HasSelection;
  MenuItem20.Enabled := HasSelection;
  MenuItem21.Enabled := HasSelection;
  MenuItem22.Enabled := HasSelection;
End;

Procedure TForm1.UpdateStatus;
Var
  cnt: Integer;
Begin
  If Not fProjectLoaded Then Begin
    StatusBar1.Panels[0].Text := '';
    StatusBar1.Panels[1].Text := '';
    StatusBar1.Panels[2].Text := '';
    exit;
  End;
  StatusBar1.Panels[0].Text := fProjectInfo;
  cnt := GraphBox1.SelectedCount;
  Case cnt Of
    0: StatusBar1.Panels[1].Text := 'Nothing selected, all units will be analyzed';
    1: StatusBar1.Panels[1].Text := '1 unit selected';
  Else Begin
      StatusBar1.Panels[1].Text := inttostr(cnt) + ' units selected';
    End;
  End;
  StatusBar1.Panels[2].Text := 'Zoom ' + inttostr(round(GraphBox1.Zoom * 100)) + '%';
End;

Procedure TForm1.UpdateUnitList;
Type
  TUnitInfo = Record
    Name: String;
    Lines: Integer;
    CC: Integer;
    External: Boolean;
    NodeIndex: Integer;
  End;

  Function Compare(Const a, b: TUnitInfo): Integer;
  Begin
    result := ord(a.External) - ord(b.External); // Die Externen immer nach unten
    If result <> 0 Then exit;
    Case fListSort Of
      1: result := a.Lines - b.Lines;
      2: result := a.CC - b.CC;
    End;
    If result = 0 Then Begin
      result := CompareText(a.Name, b.Name);
      If fListSort <> 0 Then exit; // Bei gleichen Werten immer Alphabetisch aufsteigend
    End;
    If fListSortDescending Then result := -result;
  End;

Const
  Captions: Array[0..2] Of String = ('Unit', 'Lines', 'Max CC');
Var
  Units: Array Of TUnitInfo;
  u: TUnitInfo;
  i, j, index: Integer;
  filter: String;
  Item: TListItem;
Begin
  // 1. Alles einsammeln was angezeigt werden soll
  Units := Nil;
  filter := lowercase(trim(Edit1.Text));
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    u.Name := GraphBox1.Graph.GetNodeName(i);
    u.NodeIndex := i;
    If (filter <> '') And (pos(filter, lowercase(u.Name)) = 0) Then Continue;
    index := UnitIndex(u.Name);
    u.External := index = -1;
    If u.External And (Not MenuItem63.Checked) Then Continue;
    u.Lines := 0;
    u.CC := 0;
    If Not u.External Then Begin
      u.Lines := fFiles[index].FileInfo.NumberOfTotalLines;
      j := MostComplexMethod(index);
      If j <> -1 Then u.CC := fFiles[index].Methods[j].CC;
    End;
    // Sortiert einfügen
    j := length(Units);
    setlength(Units, j + 1);
    While (j > 0) And (Compare(u, Units[j - 1]) < 0) Do Begin
      Units[j] := Units[j - 1];
      dec(j);
    End;
    Units[j] := u;
  End;
  // 2. Anzeigen
  For i := 0 To 2 Do Begin
    ListView1.Columns[i].Caption := Captions[i];
    If i = fListSort Then Begin
      ListView1.Columns[i].Caption := Captions[i] + IfThen(fListSortDescending, ' ▼', ' ▲');
    End;
  End;
  fUpdatingSelection := true;
  ListView1.BeginUpdate;
  ListView1.Items.Clear;
  For i := 0 To high(Units) Do Begin
    Item := ListView1.Items.Add;
    Item.Caption := Units[i].Name;
    If Units[i].External Then Begin
      Item.SubItems.Add('external');
      Item.SubItems.Add('');
    End
    Else Begin
      Item.SubItems.Add(inttostr(Units[i].Lines));
      Item.SubItems.Add(inttostr(Units[i].CC));
    End;
    Item.Selected := GraphBox1.Graph.GetSelected(Units[i].NodeIndex);
  End;
  ListView1.EndUpdate;
  fUpdatingSelection := false;
End;

Procedure TForm1.UpdateDetails;

  Procedure AddList(Const aCaption: String; Const List: TStringList);
  Var
    Root, Node: TTreeNode;
    k: Integer;
    IsExternal: Boolean;
  Begin
    Root := TreeView1.Items.Add(Nil, aCaption + ' (' + inttostr(List.Count) + ')');
    For IsExternal := false To true Do Begin // Die Units des Projektes zuerst
      For k := 0 To List.Count - 1 Do Begin
        If (UnitIndex(List[k]) = -1) <> IsExternal Then Continue;
        Node := TreeView1.Items.AddChild(Root, List[k] + IfThen(IsExternal, ' (external)', ''));
        Node.Data := Pointer(PtrUInt(GraphBox1.Graph.GetNodeIndexByName(List[k]) + 1)); // +1 damit Nil = Kein Knoten
      End;
    End;
    Root.Expanded := true;
  End;

Var
  i, j, cnt, index, SelIndex: Integer;
  n: TNode;
  UsesList, UsedByList: TStringList;
Begin
  SelIndex := -1;
  cnt := 0;
  UsesList := TStringList.Create;
  UsesList.Sorted := true;
  UsesList.Duplicates := dupIgnore;
  UsedByList := TStringList.Create;
  UsedByList.Sorted := true;
  UsedByList.Duplicates := dupIgnore;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    If n.Selected Then Begin
      inc(cnt);
      SelIndex := i;
    End;
    For j := 0 To high(n.Edges) Do Begin
      If n.Selected = GraphBox1.Graph.GetSelected(n.Edges[j].EndIndex) Then Continue;
      If n.Selected Then Begin
        UsesList.Add(GraphBox1.Graph.GetNodeName(n.Edges[j].EndIndex));
      End
      Else Begin
        UsedByList.Add(n.Name);
      End;
    End;
  End;
  TreeView1.BeginUpdate;
  TreeView1.Items.Clear;
  Case cnt Of
    0: Label6.Caption := 'Select a unit to see its dependencies.';
    1: Begin
        n := GraphBox1.Graph.Node[SelIndex];
        index := UnitIndex(n.Name);
        If index = -1 Then Begin
          Label6.Caption := n.Name + LineEnding + 'not part of the project';
        End
        Else Begin
          Label6.Caption := fFiles[index].Filename + LineEnding +
            format('%d lines, %d methods, %d classes', [fFiles[index].FileInfo.NumberOfTotalLines, length(fFiles[index].Methods), length(fFiles[index].FileInfo.aClasses)]);
          j := MostComplexMethod(index);
          If j <> -1 Then Begin
            Label6.Caption := Label6.Caption + LineEnding +
              'highest complexity: ' + inttostr(fFiles[index].Methods[j].CC) + ' (' + fFiles[index].Methods[j].Name + ')';
          End;
        End;
      End;
  Else Begin
      Label6.Caption := inttostr(cnt) + ' units selected';
    End;
  End;
  If cnt > 0 Then Begin
    AddList('Uses', UsesList);
    AddList('Used by', UsedByList);
  End;
  TreeView1.EndUpdate;
  UsesList.Free;
  UsedByList.Free;
End;

Procedure TForm1.SelectUnit(NodeIndex: Integer);
Begin
  If (NodeIndex < 0) Or (NodeIndex >= GraphBox1.Graph.NodeCount) Then exit;
  If Not GraphBox1.Graph.IsNodeVisible(NodeIndex) Then Begin
    GraphBox1.Graph.ShowNode(NodeIndex);
    GraphBox1.SeparateNodes(TIntegerDynArray.Create(NodeIndex));
  End;
  GraphBox1.SelectNode(NodeIndex);
  GraphBox1.CenterNode(NodeIndex);
End;

Procedure TForm1.Edit1Change(Sender: TObject);
Begin
  UpdateUnitList;
End;

Procedure TForm1.Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If ListView1.Items.Count = 0 Then exit;
  Case key Of
    VK_RETURN: Begin
        SelectUnit(GraphBox1.Graph.GetNodeIndexByName(ListView1.Items[0].Caption));
        key := 0;
      End;
    VK_DOWN: Begin
        ListView1.SetFocus;
        If ListView1.SelCount = 0 Then ListView1.Items[0].Selected := true;
        key := 0;
      End;
  End;
End;

Procedure TForm1.ListView1ColumnClick(Sender: TObject; Column: TListColumn);
Begin
  If fListSort = Column.Index Then Begin
    fListSortDescending := Not fListSortDescending;
  End
  Else Begin
    fListSort := Column.Index;
    fListSortDescending := fListSort <> 0; // Bei Zahlen interessieren zuerst die Großen
  End;
  UpdateUnitList;
End;

Procedure TForm1.ListView1DblClick(Sender: TObject);
Begin
  If (ListView1.SelCount = 1) Then MenuItem52Click(Nil);
End;

Procedure TForm1.ListView1SelectItem(Sender: TObject; Item: TListItem;
  Selected: Boolean);
Var
  i, index: Integer;
Begin
  If fUpdatingSelection Then exit;
  fUpdatingSelection := true; // Der Graph darf die Liste jetzt nicht wieder Rückwärts ändern
  GraphBox1.Graph.DeSelectAll();
  index := -1;
  For i := 0 To ListView1.Items.Count - 1 Do Begin
    If ListView1.Items[i].Selected Then Begin
      index := GraphBox1.Graph.GetNodeIndexByName(ListView1.Items[i].Caption);
      GraphBox1.Graph.Select(index);
    End;
  End;
  If Selected And assigned(Item) Then index := GraphBox1.Graph.GetNodeIndexByName(Item.Caption);
  If index <> -1 Then GraphBox1.CenterNode(index);
  GraphBox1.Invalidate;
  UpdateDetails;
  UpdateStatus;
  UpdateControls;
  fUpdatingSelection := false;
End;

Procedure TForm1.TreeView1DblClick(Sender: TObject);
Begin
  If assigned(TreeView1.Selected) And assigned(TreeView1.Selected.Data) Then Begin
    SelectUnit(Integer(PtrUInt(TreeView1.Selected.Data)) - 1);
  End;
End;

Procedure TForm1.TreeView1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If key = VK_RETURN Then Begin
    TreeView1DblClick(Nil);
    key := 0;
  End;
End;

Procedure TForm1.ToolButton16Click(Sender: TObject);
Begin
  MenuItem63Click(Nil);
End;

Procedure TForm1.ToolButton17Click(Sender: TObject);
Begin
  MenuItem64Click(Nil);
End;

Procedure TForm1.PopupMenu1Popup(Sender: TObject);
Var
  HasSelection: Boolean;
Begin
  HasSelection := GraphBox1.SelectedCount > 0;
  MenuItem71.Enabled := HasSelection;
  MenuItem27.Enabled := HasSelection;
  MenuItem28.Enabled := HasSelection;
  MenuItem72.Enabled := HasSelection;
  MenuItem31.Enabled := HasSelection;
  MenuItem32.Enabled := HasSelection;
  MenuItem42.Enabled := HasSelection;
  MenuItem35.Enabled := HasSelection;
  MenuItem36.Enabled := HasSelection;
  MenuItem37.Enabled := HasSelection;
  MenuItem38.Enabled := HasSelection;
End;

Procedure TForm1.LoadRecent;
Var
  i: Integer;
  s: String;
Begin
  fRecent.Clear;
  For i := 0 To MaxRecentProjects - 1 Do Begin
    s := IniPropStorage1.ReadString('Recent' + inttostr(i), '');
    If s <> '' Then fRecent.Add(s);
  End;
  // Wer von einer älteren Version kommt hat noch keine Liste, aber ggf. ein letztes Projekt
  s := IniPropStorage1.ReadString('LastProject', '');
  If (fRecent.Count = 0) And (s <> '') And ProjectExists(s) Then fRecent.Add(s);
End;

Procedure TForm1.AddRecent(aFilename: String);
Var
  i: Integer;
Begin
  i := fRecent.IndexOf(aFilename);
  If i <> -1 Then fRecent.Delete(i);
  fRecent.Insert(0, aFilename);
  While fRecent.Count > MaxRecentProjects Do fRecent.Delete(fRecent.Count - 1);
  UpdateRecent;
End;

Procedure TForm1.RemoveRecent(aFilename: String);
Var
  i: Integer;
Begin
  i := fRecent.IndexOf(aFilename);
  If i <> -1 Then fRecent.Delete(i);
  UpdateRecent;
End;

Procedure TForm1.UpdateRecent;
Var
  i: Integer;
  s: String;
  m: TMenuItem;
Begin
  ListBox1.Items.Clear;
  MenuItem56.Clear;
  For i := 0 To MaxRecentProjects - 1 Do Begin
    s := '';
    If i < fRecent.Count Then s := fRecent[i];
    IniPropStorage1.WriteString('Recent' + inttostr(i), s);
    If s = '' Then Continue;
    ListBox1.Items.Add(ExtractFileName(s) + '   (' + ExtractFileDir(s) + ')');
    m := TMenuItem.Create(MenuItem56);
    m.Caption := StringReplace(s, '&', '&&', [rfReplaceAll]);
    m.Tag := i;
    m.OnClick := @RecentClick;
    MenuItem56.Add(m);
  End;
  MenuItem56.Enabled := fRecent.Count > 0;
  ListBox1.Visible := fRecent.Count > 0;
  Label1.Visible := ListBox1.Visible;
  // Ohne Liste rutschen die ersten Schritte nach oben
  Label5.Top := IfThen(ListBox1.Visible, ListBox1.Top + ListBox1.Height + Scale96ToForm(14), Label1.Top);
  Label7.Top := Label5.Top + Scale96ToForm(22);
End;

Procedure TForm1.RecentClick(Sender: TObject);
Begin
  // Nicht direkt, beim Laden wird das Menü neu erstellt und damit der Sender frei gegeben
  Application.QueueAsyncCall(@OpenRecent, (Sender As TMenuItem).Tag);
End;

Procedure TForm1.OpenRecent(Index: PtrInt);
Var
  fn: String;
Begin
  If (Index < 0) Or (Index >= fRecent.Count) Then exit;
  fn := fRecent[Index];
  If Not ProjectExists(fn) Then Begin
    showmessage('Error, could not find: ' + fn + LineEnding + 'It will be removed from the list.');
    RemoveRecent(fn);
    exit;
  End;
  If StoreChanges() Then LoadProject(fn);
End;

Procedure TForm1.ListBox1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    Key := 0;
    OpenRecent(ListBox1.ItemIndex);
  End;
End;

Procedure TForm1.ListBox1MouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Begin
  If Button = mbLeft Then OpenRecent(ListBox1.ItemAtPos(point(x, y), true));
End;

Procedure TForm1.GraphboxDblClick(Sender: TObject);
Begin
  // Popup zur Auswahl was gemacht werden soll ;)
  MenuItem52.Enabled := GraphBox1.SelectedCount > 0;
  PopupMenu2.PopUp;
End;

Procedure TForm1.GraphboxSelectionChanged(Sender: TObject);
Var
  i, index: Integer;
  First: TListItem;
Begin
  If Not fUpdatingSelection Then Begin
    fUpdatingSelection := true;
    First := Nil;
    For i := 0 To ListView1.Items.Count - 1 Do Begin
      index := GraphBox1.Graph.GetNodeIndexByName(ListView1.Items[i].Caption);
      ListView1.Items[i].Selected := GraphBox1.Graph.GetSelected(index);
      If ListView1.Items[i].Selected And (Not assigned(First)) Then First := ListView1.Items[i];
    End;
    If assigned(First) Then First.MakeVisible(false);
    fUpdatingSelection := false;
  End;
  UpdateDetails;
  UpdateStatus;
  UpdateControls;
End;

Procedure TForm1.GraphboxViewChanged(Sender: TObject);
Begin
  UpdateStatus;
End;

Procedure TForm1.GraphboxNodesMoved(Sender: TObject);
Begin
  fProject.Change();
End;

Function TForm1.GraphboxGetNodeHint(Sender: TObject; NodeIndex: Integer): String;
Var
  index, i, UsedBy: Integer;
Begin
  result := '';
  UsedBy := 0;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If (i <> NodeIndex) And EdgeExists(i, NodeIndex) Then inc(UsedBy);
  End;
  index := UnitIndex(GraphBox1.Graph.GetNodeName(NodeIndex));
  If index = -1 Then Begin
    result := GraphBox1.Graph.GetNodeName(NodeIndex) + ' (not part of the project)' + LineEnding +
      'used by ' + inttostr(UsedBy) + ' units';
    exit;
  End;
  i := MostComplexMethod(index);
  result := fFiles[index].Filename + LineEnding +
    format('%d lines, %d methods, %d classes', [fFiles[index].FileInfo.NumberOfTotalLines, length(fFiles[index].Methods), length(fFiles[index].FileInfo.aClasses)]) + LineEnding +
    format('uses %d units, used by %d units', [length(GraphBox1.Graph.GetNodeClientList(NodeIndex)), UsedBy]);
  If i <> -1 Then Begin
    result := result + LineEnding +
      format('highest complexity: %d (%s)', [fFiles[index].Methods[i].CC, fFiles[index].Methods[i].Name]);
  End;
End;

Function TForm1.GraphboxGetNodeStripe(Sender: TObject; NodeIndex: Integer): TColor;
Var
  index, i: Integer;
Begin
  result := clNone;
  index := UnitIndex(GraphBox1.Graph.GetNodeName(NodeIndex));
  If index = -1 Then exit;
  i := MostComplexMethod(index);
  If i <> -1 Then result := CCToColor(fProject.CCColors, fFiles[index].Methods[i].CC);
End;

Function TForm1.EdgeExists(StartNode, EndNode: Integer): Boolean;
Var
  i: Integer;
  list: TBoundArray;
Begin
  result := false;
  list := GraphBox1.Graph.GetNodeClientList(StartNode);
  For i := 0 To high(list) Do Begin
    If list[i] = EndNode Then Begin
      result := true;
      exit;
    End;
  End;
End;

Function TForm1.MostComplexMethod(FileIndex: Integer): Integer;
Var
  i: Integer;
Begin
  result := -1;
  For i := 0 To high(fFiles[FileIndex].Methods) Do Begin
    If (result = -1) Or (fFiles[FileIndex].Methods[i].CC > fFiles[FileIndex].Methods[result].CC) Then result := i;
  End;
End;

Function TForm1.GetUnitSearchPaths: TPathList;
Begin
  result := RelativePathListToAbsolutePathList(fProject.RootFolder, fProject.SearchPaths);
  // Units die im Projektordner liegen stehen in keinem Suchpfad
  setlength(result, length(result) + 1);
  result[high(result)].FromLPI := false;
  result[high(result)].Path := fProject.RootFolder;
End;

Function TForm1.GetSelectedFileList: TProjectFilesInfo;
Var
  i, index: Integer;
Begin
  result := Nil;
  (*
   * 2 Möglichkeiten.
   *)
   // 2. Es ist was angewählt, dann nur die
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      index := UnitIndex(GraphBox1.Graph.Node[i].Name);
      If index <> -1 Then Begin
        setlength(result, high(result) + 2);
        result[high(result)] := fFiles[index];
      End;
    End;
  End;
  // 1. es ist nichts angewählt, dann alle
  If length(result) = 0 Then Begin
    result := fFiles;
  End;
End;

Function TForm1.AnalysisForm(aAnalysis: TAnalysis): TForm;
Begin
  Case aAnalysis Of
    aStatistics: result := Form4;
    aClasses: result := Form3;
    aComplexity: result := Form5;
    aCallgraph: result := Form8;
    aCharts: result := Form11;
    aRisks: result := Form15;
  End;
End;

Function TForm1.LoadAnalysis(aAnalysis: TAnalysis): Boolean;
Const
  Titles: Array[TAnalysis] Of String = ('Code statistics', 'Class hierarchy', 'Cyclomatic complexity', 'Callgraph (beta)', 'Chart statistics', 'Risks');
Var
  List: TProjectFilesInfo;
  i, j: Integer;
  s: String;
Begin
  s := '';
  If fAnalysisFiles[aAnalysis] = Nil Then Begin
    List := fFiles;
    s := format('all %d units', [length(List)]);
  End
  Else Begin
    List := Nil;
    For i := 0 To high(fAnalysisFiles[aAnalysis]) Do Begin
      For j := 0 To high(fFiles) Do Begin
        If fFiles[j].Filename = fAnalysisFiles[aAnalysis][i] Then Begin
          setlength(List, length(List) + 1);
          List[high(List)] := fFiles[j];
          If length(List) <= 3 Then Begin
            If s <> '' Then s := s + ', ';
            s := s + fFiles[j].UnitName;
          End;
          break;
        End;
      End;
    End;
    If length(List) > 3 Then s := s + format(', ... (%d units)', [length(List)]);
  End;
  result := length(List) > 0;
  If Not result Then exit;
  Case aAnalysis Of
    aStatistics: Form4.CountFiles(List, fProject);
    aClasses: Form3.LoadClasses(List, fProject);
    aComplexity: Form5.LoadFunctions(List, fProject);
    aCallgraph: Form8.CreateCallerList(List, fProject);
    aCharts: Form11.InitCharts(fFiles, List, fProject);
    aRisks: Form15.LoadRisks(fFiles, List, fProject);
  End;
  AnalysisForm(aAnalysis).Caption := Titles[aAnalysis] + ': ' + s;
  If aAnalysis = aStatistics Then Form6.Caption := 'Code statistics per unit: ' + s;
End;

Procedure TForm1.ShowAnalysis(aAnalysis: TAnalysis);
Var
  List: TProjectFilesInfo;
  i: Integer;
Begin
  List := GetSelectedFileList();
  fAnalysisFiles[aAnalysis] := Nil;
  If List <> fFiles Then Begin
    setlength(fAnalysisFiles[aAnalysis], length(List));
    For i := 0 To high(List) Do fAnalysisFiles[aAnalysis][i] := List[i].Filename;
  End;
  Screen.Cursor := crHourGlass;
  Try
    If Not LoadAnalysis(aAnalysis) Then Begin
      showmessage('There are no units to analyze, please check the file list in the project settings (F4).');
      exit;
    End;
  Finally
    Screen.Cursor := crDefault;
  End;
  ShowToolWindow(AnalysisForm(aAnalysis));
End;

Procedure TForm1.UpdateAnalyses;
Var
  a: TAnalysis;
Begin
  For a In TAnalysis Do Begin
    If AnalysisForm(a).Visible Or ((a = aStatistics) And Form6.Visible) Then Begin
      If Not LoadAnalysis(a) Then Begin // Alle angezeigten Dateien gibt es nicht mehr
        AnalysisForm(a).Close;
        If a = aStatistics Then Form6.Close;
      End;
    End;
  End;
End;

Procedure TForm1.CloseAnalyses;
Var
  a: TAnalysis;
Begin
  For a In TAnalysis Do Begin
    If AnalysisForm(a).Visible Then AnalysisForm(a).Close;
  End;
  If Form6.Visible Then Form6.Close;
End;

Procedure TForm1.OnCodeSaved(Sender: TObject);
Begin
  // Nicht automatisch neu laden, das würde alle Offenen Fenster zurücksetzen
  StatusBar1.Panels[1].Text := 'The source code was changed, press F5 to update the analysis';
End;

Function TForm1.CalculateProject: Boolean;
Const
  MaxErrors = 15; // Mehr passt nicht sinnvoll in eine Meldung
Var
  FileList: TFileList;
  PathList, NamePaths: TPathList;
  i, j, Missing, Lines, Methods, ErrorCount, Ambiguous: Integer;
  Infos: TProjectFilesInfo;
  Filenames: TStringArray;
  t: Int64;
  SearchPaths: TStringlist;
  FolderScan: TFolderScan;
  ParserScan: TParserScan;
  Errors, e: String;
Begin
  result := false;
  If fProject.ScanFolder And ((fProject.RootFolder = '') Or (Not DirectoryExists(fProject.RootFolder))) Then Begin
    ShowError('Error, could not find the project folder: ' + fProject.RootFolder);
    exit;
  End;
  Missing := 0;
  Lines := 0;
  Methods := 0;
  Errors := '';
  ErrorCount := 0;
  Infos := Nil;
  Filenames := Nil;
  FolderScan := Nil;
  ParserScan := Nil;
  SearchPaths := TStringList.Create;
  GraphBox1.EmptyText := 'Reading files ...';
  Screen.Cursor := crHourGlass;
  Try
    t := GetTickCount64;
    // 1. Welche Dateien sollen ausgewertet werden ?
    If fProject.ScanFolder Then Begin
      FolderScan := TFolderScan.Create(fProject.RootFolder);
      If Not Form14.Run(FolderScan) Then Begin
        StatusBar1.Panels[1].Text := 'Canceled, press F5 to read the files';
        exit;
      End;
      FileList := GetFileList(fProject.RootFolder, fProject.LPISource, RelativeFileListToAbsoluteFileList(fProject.RootFolder, fProject.Files), FolderScan.Files);
      PathList := GetSearchPathList(fProject.RootFolder, fProject.LPISource, RelativePathListToAbsolutePathList(fProject.RootFolder, fProject.SearchPaths), FolderScan.Paths);
    End
    Else Begin
      FileList := GetFileList(fProject.RootFolder, fProject.LPISource, RelativeFileListToAbsoluteFileList(fProject.RootFolder, fProject.Files), Nil);
      PathList := GetSearchPathList(fProject.RootFolder, fProject.LPISource, RelativePathListToAbsolutePathList(fProject.RootFolder, fProject.SearchPaths), Nil);
    End;
    SearchPaths.Add(IncludeTrailingPathDelimiter(fProject.RootFolder));
    For i := 0 To high(PathList) Do Begin
      SearchPaths.Add(IncludeTrailingPathDelimiter(PathList[i].Path));
    End;
    For i := 0 To high(FileList) Do Begin
      If FileList[i].Enabled Then Begin
        setlength(Filenames, length(Filenames) + 1);
        Filenames[high(Filenames)] := FileList[i].FileName;
      End
      Else If Not FileExists(FileList[i].FileName) Then Begin
        // Fehlt die Datei nur, oder hat sie der User abgeschaltet ?
        inc(Missing);
        For j := 0 To high(fProject.Files) Do Begin
          If (Not fProject.Files[j].Enabled) And (ConcatRelativePath(fProject.RootFolder, fProject.Files[j].FileName) = FileList[i].FileName) Then Begin
            dec(Missing);
            break;
          End;
        End;
      End;
    End;
    // 2. Einlesen
    ParserScan := TParserScan.Create(Filenames, SearchPaths);
    If Not Form14.Run(ParserScan) Then Begin
      StatusBar1.Panels[1].Text := 'Canceled, press F5 to read the files';
      exit;
    End;
    For i := 0 To high(Filenames) Do Begin
      If ParserScan.Results[i].Parsed Then Begin
        setlength(Infos, length(Infos) + 1);
        Infos[high(Infos)].Filename := ExtractRelativePath(IncludeTrailingPathDelimiter(fProject.RootFolder), Filenames[i]);
        Infos[high(Infos)].FileInfo := ParserScan.Results[i].FileInfo;
        Infos[high(Infos)].Methods := ParserScan.Results[i].Methods;
        Lines := Lines + ParserScan.Results[i].FileInfo.NumberOfTotalLines;
        Methods := Methods + length(ParserScan.Results[i].Methods);
      End
      Else Begin
        inc(ErrorCount);
        e := ParserScan.Results[i].Error;
        If e = '' Then e := 'unknown error';
        If ErrorCount <= MaxErrors Then Begin
          Errors := Errors + LineEnding + ExtractRelativePath(IncludeTrailingPathDelimiter(fProject.RootFolder), Filenames[i]) + ': ' + e;
        End;
      End;
    End;
    // 3. Übernehmen
    NamePaths := PathList;
    If fProject.LPISource <> '' Then Begin // Der Ordner der .lpi Datei kommt vor allen Suchpfaden
      NamePaths := Nil;
      setlength(NamePaths, length(PathList) + 1);
      NamePaths[0].FromLPI := true;
      NamePaths[0].Path := ExtractFilePath(ConcatRelativePath(fProject.RootFolder, fProject.LPISource));
      For i := 0 To high(PathList) Do NamePaths[i + 1] := PathList[i];
    End;
    Ambiguous := AssignUnitNames(Infos, fProject.RootFolder, NamePaths);
    // Store Searchpathlist relative
    For i := 0 To high(PathList) Do Begin
      PathList[i].Path := ExcludeTrailingPathDelimiter(ExtractRelativePath(fProject.RootFolder, PathList[i].Path));
    End;
    fProject.SearchPaths := PathList;
    SetFileInfos(Infos);
    GraphBox1.EmptyText := EmptyGraphText;
    StatusBar1.Panels[1].Text := 'Arranging units ...';
    StatusBar1.Update;
    UpdateFileDependencies;
    t := GetTickCount64 - t;
  Finally
    Screen.Cursor := crDefault;
    GraphBox1.EmptyText := EmptyGraphText;
    SearchPaths.free;
    FolderScan.free;
    ParserScan.free;
  End;
  fMissingFiles := Missing;
  fFailedFiles := ErrorCount;
  fProjectInfo := format('%d units, %d lines, %d methods, ', [length(fFiles), Lines, Methods]);
  If Missing > 0 Then fProjectInfo := fProjectInfo + format('%d files not found, ', [Missing]);
  If Ambiguous > 0 Then fProjectInfo := fProjectInfo + format('%d units share their name with others, ', [Ambiguous]);
  fProjectInfo := fProjectInfo + format('loaded in %dms', [t]);
  GraphBox1.LegendStripes := 'complexity of the most complex method';
  GraphBox1.SetLegendStripeColors([fProject.CCColors.ColorGood, fProject.CCColors.ColorModerate, fProject.CCColors.ColorComplex, fProject.CCColors.ColorUnstable]);
  UpdateCaption;
  UpdateUnitList;
  GraphboxSelectionChanged(Nil);
  UpdateAnalyses;
  If ErrorCount > 0 Then Begin
    If ErrorCount > MaxErrors Then Errors := Errors + LineEnding + format('... and %d more', [ErrorCount - MaxErrors]);
    ShowError('The following files could not be analyzed:' + Errors);
  End;
  result := true;
End;

Procedure TForm1.RememberProject(Const aFilename: String);
Begin
  If IsReportMode() Then exit; // Die Kommandozeile soll an den Einstellungen nichts ändern
  IniPropStorage1.WriteString('LastProject', aFilename);
  AddRecent(aFilename);
End;

Procedure TForm1.LoadProject(aFilename: String);
Var
  ini: TIniFile;
  index, i: Integer;
  x, y: LongInt;
  n: String;
  node: TNode;
Begin
  aFilename := ExpandFileName(aFilename);
  If DirectoryExists(aFilename) Then Begin
    ImportFolder(aFilename);
    exit;
  End;
  If Not FileExists(aFilename) Then Begin
    ShowError('Error, could not find: ' + aFilename);
    exit;
  End;
  If lowercase(ExtractFileExt(aFilename)) = '.lpi' Then Begin
    ImportLPI(aFilename);
    exit;
  End;
  // Alles was kein Projekt ist ablehnen, sonst wird die Datei beim nächsten Speichern überschrieben
  ini := TIniFile.Create(aFilename);
  If Not ini.SectionExists('General') Then Begin
    ini.free;
    ShowError('Error, this is neither a FPC Understand project (.fpu), a Lazarus project (.lpi) nor a folder:' + LineEnding + aFilename);
    exit;
  End;
  ini.free;
  CloseAnalyses;
  HideStartupInfo;
  RememberProject(aFilename);
  fProject.LoadFromFile(aFilename, IsReportMode());
  // Laden der der Knoten Informationen
  ini := TIniFile.Create(aFilename);
  GraphBox1.Graph.Clear;
  For i := 0 To ini.ReadInteger('Nodes', 'Count', 0) - 1 Do Begin
    x := ini.ReadInteger('Nodes', 'Node' + inttostr(i) + 'X', 0);
    y := ini.ReadInteger('Nodes', 'Node' + inttostr(i) + 'Y', 0);
    n := ini.ReadString('Nodes', 'Node' + inttostr(i) + 'Name', '');
    index := GraphBox1.Graph.AddNode(n, n);
    node := GraphBox1.Graph.Node[index];
    node.Position.X := x;
    node.Position.Y := y;
    GraphBox1.Graph.Node[index] := node;
  End;
  ini.free;
  If Not CalculateProject() Then Begin
    CloseProject; // Ein nur halb geladenes Projekt könnte sonst gespeichert werden
    exit;
  End;
  GraphBox1.FitToWindow(0.5);
End;

Procedure TForm1.ImportLPI(aFilename: String);
Begin
  // Ein .lpi File ist kein Projekt, sondern wird in ein neues Projekt importiert
  CloseAnalyses;
  fProject.Clear;
  GraphBox1.Graph.Clear;
  fProject.Name := ExtractFileNameOnly(aFilename);
  fProject.RootFolder := ExtractFilePath(aFilename);
  fProject.LPISource := ExtractFileName(aFilename);
  RememberProject(aFilename);
  HideStartupInfo;
  If Not CalculateProject() Then Begin
    CloseProject;
    exit;
  End;
  fProject.NotChanged(); // So lange der User nichts gemacht hat, gibt es auch nichts was verloren gehen könnte
  UpdateCaption;
End;

Procedure TForm1.ImportFolder(aFolder: String);
Begin
  // Alle Pascal Dateien eines Ordners als neues Projekt
  aFolder := ChompPathDelim(aFolder);
  CloseAnalyses;
  fProject.Clear;
  GraphBox1.Graph.Clear;
  fProject.Name := ExtractFileName(aFolder);
  If fProject.Name = '' Then fProject.Name := aFolder; // Ein ganzes Laufwerk
  fProject.RootFolder := aFolder;
  fProject.ScanFolder := true;
  RememberProject(aFolder);
  HideStartupInfo;
  If Not CalculateProject() Then Begin
    CloseProject;
    exit;
  End;
  fProject.NotChanged(); // Siehe ImportLPI
  UpdateCaption;
End;

Procedure TForm1.SaveProject(aFilename: String);
Var
  ini: TIniFile;
  n: TNode;
  i: Integer;
Begin
  Form13.StoreComments; // Die Kommentare der gerade geöffneten Datei
  fProject.SaveToFile(aFilename);
  // Dazu Legen der
  ini := TIniFile.Create(aFilename);
  ini.CacheUpdates := true;
  ini.WriteInteger('Nodes', 'Count', GraphBox1.Graph.NodeCount);
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    ini.WriteInteger('Nodes', 'Node' + inttostr(i) + 'X', n.Position.X);
    ini.WriteInteger('Nodes', 'Node' + inttostr(i) + 'Y', n.Position.Y);
    ini.WriteString('Nodes', 'Node' + inttostr(i) + 'Name', n.Name);
  End;
  Try
    SaveIniFile(ini);
  Except
    fProject.Change(); // Ohne die Knoten ist das Projekt noch nicht komplett gespeichert
    Raise;
  End;
  RememberProject(aFilename);
  UpdateCaption;
  StatusBar1.Panels[0].Text := 'Saved: ' + aFilename;
End;

End.

