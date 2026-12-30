(******************************************************************************)
(* FPC Understand                                                  30.03.2023 *)
(*                                                                            *)
(* Version     : 0.36                                                         *)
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
(*                                                                            *)
(* Known Bugs  : - if a project holds 2 units with the same name              *)
(*                 the dependency graph will merge them to one                *)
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
  StdCtrls, ugraphs, ugraphview, ufpc_understand, ufpcparser, Types;

Const
  Version = '0.36';

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    IniPropStorage1: TIniPropStorage;
    Label1: TLabel;
    Label2: TLabel;
    MainMenu1: TMainMenu;
    MenuItem1: TMenuItem;
    GraphBox1: TGraphView;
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
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    OpenDialog1: TOpenDialog;
    OpenDialog2: TOpenDialog;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    SaveDialog1: TSaveDialog;
    SaveDialog2: TSaveDialog;
    SaveDialog3: TSaveDialog;
    ScrollBar1: TScrollBar;
    ScrollBar2: TScrollBar;
    Separator1: TMenuItem;
    Separator10: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    Separator6: TMenuItem;
    Separator7: TMenuItem;
    Separator8: TMenuItem;
    Separator9: TMenuItem;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure FormMouseWheelDown(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure FormMouseWheelUp(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure FormResize(Sender: TObject);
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
    Procedure MenuItem44Click(Sender: TObject);
    Procedure MenuItem46Click(Sender: TObject);
    Procedure MenuItem48Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem51Click(Sender: TObject);
    Procedure MenuItem52Click(Sender: TObject);
    Procedure MenuItem53Click(Sender: TObject);
    Procedure MenuItem54Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
  private
    fProject: TProject;
    fFiles: TProjectFilesInfo;
    fdefcaption: String;

    Procedure ShowStartupInfo;
    Procedure HideStartupInfo;
    Function StoreChanges(): Boolean; // Fragt ob nicht gespeicherte Änderungen gespeichert werden sollen, False wenn der User abgebrochen hat
    Procedure ImportLPI(aFilename: String);
    Procedure UpdateFileDependencies();

    Procedure GraphboxDblClick(Sender: TObject);
    Procedure GraphboxNodesMoved(Sender: TObject);
    Function GraphboxGetNodeHint(Sender: TObject; NodeIndex: Integer): String;
    Function GraphboxGetNodeStripe(Sender: TObject; NodeIndex: Integer): TColor;
    Function EdgeExists(StartNode, EndNode: Integer): Boolean;
    Function MostComplexMethod(FileIndex: Integer): Integer; // Index in fFiles[].Methods, -1 wenn es keine gibt
    Function GetSelectedFileList(): TProjectFilesInfo;
    Function GetUnitSearchPaths(): TPathList; // Alle Ordner in denen die Units liegen können, "Absolut"

    Procedure CalculateProject();
  public
    Procedure LoadProject(aFilename: String);
    Procedure SaveProject(aFilename: String);
  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses LCLIntf, LCLType, IniFiles, Math, LazFileUtils
  , uDOMXML
  , Unit2 // Projekt Einstellungen
  , unit3 // Klassen Ansicht
  , unit4 // Code Counter
  , unit5 // CC
  // , unit6 // CC / Line Übersicht diverser Dateien
  // , unit7 // Project editor
  , unit8 // Callgraph
  // , unit9 // Node detail Info
  // , unit10 // Select Node form
  , Unit11 // Chart Statistics
  // , Unit12 // AddSearchpath
  , unit13 // Code Window
  ;

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Var
  lp: String;
Begin
  IniPropStorage1.IniFileName := GetAppConfigFile(false);
  fdefcaption := 'FPC Understand ver. ' + Version + ' by Corpsman';
  caption := fdefcaption;
  DoubleBuffered := true;
  GraphBox1 := TGraphView.Create(self);
  GraphBox1.Name := 'GraphBox1';
  GraphBox1.Parent := Self;
  GraphBox1.Top := Scale96ToForm(8);
  GraphBox1.Left := Scale96ToForm(8);
  GraphBox1.Width := Width - Scale96ToForm(16) - ScrollBar2.Width;
  GraphBox1.Height := Height - Scale96ToForm(16) - ScrollBar1.Height;
  GraphBox1.Anchors := [akBottom, akLeft, akRight, akTop];
  GraphBox1.HorzScrollBar := ScrollBar1;
  GraphBox1.VertScrollBar := ScrollBar2;
  GraphBox1.OnDblClick := @GraphboxDblClick;
  GraphBox1.OnNodesMoved := @GraphboxNodesMoved;
  GraphBox1.OnGetNodeHint := @GraphboxGetNodeHint;
  GraphBox1.OnGetNodeStripe := @GraphboxGetNodeStripe;
  GraphBox1.PopupMenu := PopupMenu1;
  GraphBox1.AddLegend(clBlack, 'uses in interface');
  GraphBox1.AddLegend(clRed, 'uses in implementation');
  GraphBox1.LegendUses := 'used by the selected unit';
  GraphBox1.LegendUsedBy := 'uses the selected unit';
  fProject := TProject.Create();
  lp := IniPropStorage1.ReadString('LastProject', '');
  MenuItem15.Checked := IniPropStorage1.ReadBoolean('Grid', true);
  GraphBox1.Grid := MenuItem15.Checked;
  // Overrule last Project with a project that is passed as param.
  If ParamCount >= 1 Then Begin
    If FileExists(ParamStr(1)) Then Begin
      lp := ParamStr(1);
    End;
  End;
  ShowStartupInfo;
  If FileExists(lp) And (lp <> '') Then Begin
    LoadProject(lp);
  End;
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Begin
  If length(FileNames) = 0 Then exit;
  If StoreChanges() Then LoadProject(FileNames[0]);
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

Procedure TForm1.FormResize(Sender: TObject);
Begin
  If label1.Visible Then Begin
    ShowStartupInfo;
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  IniPropStorage1.WriteBoolean('Grid', MenuItem15.Checked);
  If Not StoreChanges() Then Begin
    CanClose := false;
    exit;
  End;
  If CanClose Then Begin
    fProject.Free;
  End;
End;

Function TForm1.StoreChanges(): Boolean;
Begin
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
  form2.LoadProjectToLCL(fProject);
  If form2.SelectLPIAndShow And (form2.ModalResult = mrOK) Then Begin
    form2.GetProjectFromLCL(fProject);
    HideStartupInfo;
    CalculateProject();
  End;
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Load a FPU-Project
  MenuItem3Click(Nil);
End;

Procedure TForm1.MenuItem10Click(Sender: TObject);
Begin
  // Order all visible Nodes as Circle
  GraphBox1.ArrangeAsCircle;
  fProject.Change();
End;

Procedure TForm1.MenuItem11Click(Sender: TObject);
Var
  n: TNode;
  i: Integer;
Begin
  // Hide Externals = Alle die die nicht in fFiles sind !
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    n.Visible := (NameInList(fFiles, n.Name) <> -1);
    If Not n.Visible Then Begin // Wir schalten nur ab, nicht an !
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem12Click(Sender: TObject);
Begin
  // Show all
  GraphBox1.Graph.ShowAllNodes();
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem13Click(Sender: TObject);
Begin
  // Show Statistiks
  If form4.CountFiles(GetSelectedFileList(), fProject) Then Begin
    form4.ShowModal;
  End
  Else Begin
    showmessage('Error, nothing to load.');
  End;
End;

Procedure TForm1.MenuItem14Click(Sender: TObject);
Begin
  // Show Classes
  If form3.LoadClasses(GetSelectedFileList(), fProject) Then Begin
    form3.ShowModal;
  End
  Else Begin
    showmessage('Error, nothing to load.');
  End;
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
    Showmessage('Error, no selected nodes, please select nodes first.');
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
    Showmessage('Error, no selected nodes, please select nodes first.');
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
    Showmessage('Error, no selected nodes, please select nodes first.');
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
    Showmessage('Error, no selected nodes, please select nodes first.');
  End;
End;

Procedure TForm1.MenuItem23Click(Sender: TObject);
Begin
  // MarkNodesWithNoParents
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Graph.MarkNodesWithNoParents();
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem24Click(Sender: TObject);
Begin
  // MarkNodesWithNoChildrens
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Graph.MarkNodesWithNoChildrens();
  GraphBox1.Invalidate;
End;

Procedure TForm1.MenuItem25Click(Sender: TObject);
Begin
  // Show CC
  If form5.LoadFunctions(GetSelectedFileList(), fProject) Then Begin
    form5.ShowModal;
  End
  Else Begin
    showmessage('Error, nothing to load.');
  End;
End;

Procedure TForm1.MenuItem44Click(Sender: TObject);
Begin
  // Show Callgraph
  form8.CreateCallerList(GetSelectedFileList(), fProject.FileName);
  form8.ShowModal;
End;

Procedure TForm1.MenuItem46Click(Sender: TObject);
Begin
  // Show Chart Statistics
  form11.InitCharts(GetSelectedFileList(), fProject);
  form11.ShowModal;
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
  fProject.Clear;
  fFiles := Nil;
  GraphBox1.Graph.Clear;
  GraphBox1.FitToWindow;
  caption := fdefcaption;
  IniPropStorage1.WriteString('LastProject', '');
  ShowStartupInfo;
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
    LPIFile.Indent := '  ';
    Try
      LPIFile.SaveToFile(lpiFilename);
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
    LPIFile.Indent := '  ';
    Try
      LPIFile.SaveToFile(lpiFilename);
    Except
      ShowMessage('Error, unable to store: ' + fProject.LPISource);
    End;
    CalculateProject; // Wir haben im Projekt was geänder, dann muss die Graphbox auch aktualisiert werden.
  End;
  LPIFile.free;
End;

Procedure TForm1.MenuItem43Click(Sender: TObject);
Var
  png: TPortableNetworkGraphic;
Begin
  // Export as image
  If SaveDialog2.Execute Then Begin
    png := GraphBox1.RenderToPNG;
    png.SaveToFile(SaveDialog2.FileName);
    png.free;
  End;
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Save Project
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
  MenuItem2Click(Nil);
  If Not fProject.Changed Then Button1Click(Nil); // Sonst wurde das Anlegen des neuen Projektes abgebrochen
End;

Procedure TForm1.MenuItem52Click(Sender: TObject);
Var
  list: TProjectFilesInfo;
Begin
  // Open Code
  list := GetSelectedFileList();
  If length(list) > 0 Then Begin
    form13.OpenFile(fProject, list[0].Filename);
  End;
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
  n: TNode;
  nam: String;
Begin
  // Mark Files with comments
  c := fProject.GetLineComments();
  For i := 0 To high(c) Do Begin
    nam := ExtractFileNameOnly(c[i].Filename);
    nam := ExtractFileNameWithoutExt(nam);
    For j := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
      n := GraphBox1.Graph.Node[j];
      If GraphBox1.Graph.Node[j].Name = nam Then Begin
        n := GraphBox1.Graph.Node[j];
        n.Marked := true;
        GraphBox1.Graph.Node[j] := n;
        GraphBox1.Invalidate;
      End;
    End;
  End;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  // Save Project As
  If SaveDialog1.Execute Then Begin
    SaveProject(SaveDialog1.Filename);
  End;
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.MenuItem8Click(Sender: TObject);
Begin
  form2.LoadProjectToLCL(fProject);
  If form2.ShowModal = mrOK Then Begin
    form2.GetProjectFromLCL(fProject);
    caption := fdefcaption + ': ' + fProject.Name;
    CalculateProject();
    HideStartupInfo;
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
  //s: String;
Begin
  // 1. Alle bisherigen als "ungültig" markieren
  OldCount := GraphBox1.Graph.NodeCount;
  GraphBox1.Graph.DelallEdges;
  GraphBox1.Graph.MarkAllNodesAsNotAdded;
  // 2. Alle Beziehungen eintragen
  For i := 0 To high(fFiles) Do Begin
    // TODO: Start here with Fixing, the known Bug!
    //si := GraphBox1.Graph.AddNode(ExtractRelativePath(fProject.RootFolder, fFiles[i].Filename), ExtractFileNameOnly(fFiles[i].filename)); // Die Datei ist teil des Projektes, also muss sie auch eine Node bekommen !
    si := GraphBox1.Graph.AddNode(ExtractFileNameOnly(fFiles[i].filename), ExtractFileNameOnly(fFiles[i].filename)); // Die Datei ist teil des Projektes, also muss sie auch eine Node bekommen !
    For j := 0 To high(fFiles[i].FileInfo.aUses) Do Begin
      ei := GraphBox1.Graph.AddNode(fFiles[i].FileInfo.aUses[j], fFiles[i].FileInfo.aUses[j]);
      GraphBox1.Graph.AddEdge(si, ei, clblack, Nil, true);
    End;
    For j := 0 To high(fFiles[i].FileInfo.aImplementationUses) Do Begin
      ei := GraphBox1.Graph.AddNode(fFiles[i].FileInfo.aImplementationUses[j], fFiles[i].FileInfo.aImplementationUses[j]);
      GraphBox1.Graph.AddEdge(si, ei, clred, Nil, true);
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
    If NameInList(fFiles, GraphBox1.Graph.Node[i].Name) = -1 Then Begin
      n.Color := ColorExternal;
      n.Visible := false; // Hide Externals via default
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
  label1.BringToFront;
  label2.BringToFront;

  Label1.top := height Div 2 - Scale96ToFont(88);
  Label1.left := (width - label1.Width) Div 2;

  Button2.left := (width - button2.Width) Div 2;
  Button2.top := Label1.Top + Label1.Height + Scale96ToForm(8);

  Label2.left := (width - label2.Width) Div 2;
  Label2.top := button2.Top + button2.Height + Scale96ToForm(8);

  Button1.left := (width - button1.Width) Div 2;
  Button1.top := label2.Top + label2.Height + Scale96ToForm(8);

  label1.visible := true;
  label2.visible := true;
  button1.Visible := true;
  button2.Visible := true;
End;

Procedure TForm1.HideStartupInfo;
Begin
  label1.visible := false;
  label2.visible := false;
  button1.Visible := false;
  button2.Visible := false;
End;

Procedure TForm1.GraphboxDblClick(Sender: TObject);
Begin
  // Popup zur Auswahl was gemacht werden soll ;)
  PopupMenu2.PopUp;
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
  index := NameInList(fFiles, GraphBox1.Graph.GetNodeName(NodeIndex));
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
  index := NameInList(fFiles, GraphBox1.Graph.GetNodeName(NodeIndex));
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
      index := NameInList(fFiles, GraphBox1.Graph.Node[i].Name);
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

Procedure TForm1.CalculateProject;
Var
  FileList: TFileList;
  PathList: TPathList;
  i: Integer;
  FPCParser: TFPCParser;
  f: TProjectFileInfo;
  t: Int64;
  SearchPaths: TStringlist;
  Errors: String;
Begin
  t := GetTickCount64;
  Errors := '';
  fFiles := Nil;
  FileList := GetFileList(fProject.RootFolder, fProject.LPISource, RelativeFileListToAbsoluteFileList(fProject.RootFolder, fProject.Files));
  PathList := GetSearchPathList(fProject.RootFolder, fProject.LPISource, RelativePathListToAbsolutePathList(fProject.RootFolder, fProject.SearchPaths));
  // Store Searchpathlist relative
  SearchPaths := TStringList.Create;
  SearchPaths.Add(IncludeTrailingPathDelimiter(fProject.RootFolder));
  For i := 0 To high(PathList) Do Begin
    SearchPaths.Add(IncludeTrailingPathDelimiter(PathList[i].Path));
    PathList[i].Path := ExcludeTrailingPathDelimiter(ExtractRelativePath(fProject.RootFolder, PathList[i].Path));
  End;
  fProject.SearchPaths := PathList;
  FPCParser := TFPCParser.Create;
  For i := 0 To high(FileList) Do Begin
    If FileList[i].Enabled Then Begin
      f.Filename := ExtractRelativePath(IncludeTrailingPathDelimiter(fProject.RootFolder), FileList[i].FileName);
      If FPCParser.ParseFile(FileList[i].FileName, SearchPaths) Then Begin
        f.FileInfo := FPCParser.FileInfo;
        f.Methods := FPCParser.ProcInfos;
        setlength(fFiles, high(fFiles) + 2);
        fFiles[high(fFiles)] := f;
      End
      Else Begin
        Errors := Errors + LineEnding + f.Filename + ': ' + FPCParser.LastError;
      End;
    End;
  End;
  SearchPaths.free;
  FPCParser.free;
  UpdateFileDependencies;
  t := GetTickCount64 - t;
  //t := t Div 1000;
  //If t > 2 Then Begin
  //ShowMessage(inttostr(t));
  //End;
  caption := fdefcaption + ': ' + fProject.Name + ', loaded in ' + inttostr(t) + 'ms';
  If Errors <> '' Then Begin
    showmessage('The following files could not be analyzed:' + Errors);
  End;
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
  If Not FileExists(aFilename) Then Begin
    showmessage('Error, could not find: ' + aFilename);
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
    showmessage('Error, this is neither a FPC Understand project (.fpu) nor a Lazarus project (.lpi):' + LineEnding + aFilename);
    exit;
  End;
  ini.free;
  HideStartupInfo;
  IniPropStorage1.WriteString('LastProject', aFilename);
  fProject.LoadFromFile(aFilename);
  // Laden der der Knoten Informationen
  ini := TIniFile.Create(aFilename);
  GraphBox1.Graph.Clear;
  For i := 0 To ini.ReadInteger('Nodes', 'Count', 0) - 1 Do Begin
    x := ini.ReadInteger('Nodes', 'Node' + inttostr(i) + 'X', 0);
    y := ini.ReadInteger('Nodes', 'Node' + inttostr(i) + 'Y', 0);
    n := ini.ReadString('Nodes', 'Node' + inttostr(i) + 'Name', '');
    // TODO: Add code here, that handles the new naming of nodes
    index := GraphBox1.Graph.AddNode(n, n);
    node := GraphBox1.Graph.Node[index];
    node.Position.X := x;
    node.Position.Y := y;
    GraphBox1.Graph.Node[index] := node;
  End;
  ini.free;
  caption := fdefcaption + ': ' + fProject.Name;
  CalculateProject;
  GraphBox1.FitToWindow(0.5);
End;

Procedure TForm1.ImportLPI(aFilename: String);
Begin
  // Ein .lpi File ist kein Projekt, sondern wird in ein neues Projekt importiert
  fProject.Clear;
  GraphBox1.Graph.Clear;
  fProject.Name := ExtractFileNameOnly(aFilename);
  fProject.RootFolder := ExtractFilePath(aFilename);
  fProject.LPISource := ExtractFileName(aFilename);
  HideStartupInfo;
  CalculateProject;
End;

Procedure TForm1.SaveProject(aFilename: String);
Var
  ini: TIniFile;
  n: TNode;
  i: Integer;
Begin
  IniPropStorage1.WriteString('LastProject', aFilename);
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
  ini.UpdateFile;
  ini.free;
End;

End.

