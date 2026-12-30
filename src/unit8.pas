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
Unit Unit8;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Menus, StdCtrls,
  ExtCtrls, ComCtrls, LCLType, Types, ufpc_understand, ugraphs, ugraphview;

Type

  TMethodDeclaration = Record
    Name: String;
    lName: String; // =Lowercase(Name);
    FileName: String;
    ClassName: String;
    RelativeFileName: String; // Relativ zum Projektverzeichnis
    Line: Integer;
    FilesInfo: TPoint; // FFiles[x].Methods[y]
  End;

  TCall = Record
    Caller: Integer; // Der Aufrufende
    Calle: Integer; // Der Aufgerufene
  End;

  TMode = (mNone, mMethods, mClasses, mUnits);


  { TForm8 }

  TForm8 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    ComboBox1: TComboBox;
    Edit1: TEdit;
    GraphBox1: TGraphView;
    Label1: TLabel;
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
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    MenuItem7: TMenuItem;
    MenuItem8: TMenuItem;
    MenuItem9: TMenuItem;
    Panel1: TPanel;
    Panel2: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    SaveDialog2: TSaveDialog;
    ScrollBar1: TScrollBar;
    ScrollBar2: TScrollBar;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    Separator6: TMenuItem;
    Separator7: TMenuItem;
    Separator8: TMenuItem;
    StatusBar1: TStatusBar;
    Procedure ComboBox1Change(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormMouseWheelDown(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure FormMouseWheelUp(Sender: TObject; Shift: TShiftState;
      MousePos: TPoint; Var Handled: Boolean);
    Procedure MenuItem10Click(Sender: TObject);
    Procedure MenuItem11Click(Sender: TObject);
    Procedure MenuItem12Click(Sender: TObject);
    Procedure MenuItem13Click(Sender: TObject);
    Procedure MenuItem15Click(Sender: TObject);
    Procedure MenuItem16Click(Sender: TObject);
    Procedure MenuItem17Click(Sender: TObject);
    Procedure MenuItem19Click(Sender: TObject);
    Procedure MenuItem20Click(Sender: TObject);
    Procedure MenuItem21Click(Sender: TObject);
    Procedure MenuItem22Click(Sender: TObject);
    Procedure MenuItem23Click(Sender: TObject);
    Procedure MenuItem24Click(Sender: TObject);
    Procedure MenuItem25Click(Sender: TObject);
    Procedure MenuItem26Click(Sender: TObject);
    Procedure MenuItem27Click(Sender: TObject);
    Procedure MenuItem28Click(Sender: TObject);
    Procedure MenuItem29Click(Sender: TObject);
    Procedure MenuItem31Click(Sender: TObject);
    Procedure MenuItem32Click(Sender: TObject);
    Procedure MenuItem33Click(Sender: TObject);
    Procedure MenuItem34Click(Sender: TObject);
    Procedure MenuItem35Click(Sender: TObject);
    Procedure MenuItem36Click(Sender: TObject);
    Procedure MenuItem37Click(Sender: TObject);
    Procedure MenuItem38Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem41Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure MenuItem8Click(Sender: TObject);
    Procedure MenuItem9Click(Sender: TObject);
    Procedure PopupMenu1Popup(Sender: TObject);
  private
    fMode: TMode;
    fMethods: Array Of TMethodDeclaration; // Liste Aller Verfügbaren Methoden
    Calls: Array Of TCall;
    fProject: TProject;

    Function getMethodIndex(Value: String): integer;

    Procedure GraphboxDblClick(Sender: TObject);
    Procedure GraphboxViewChanged(Sender: TObject);
    Function GraphboxGetNodeHint(Sender: TObject; NodeIndex: Integer): String;

    Procedure UpdateStatus;
    Procedure SearchNode(SearchNext: Boolean); // Sucht Edit1.Text, SearchNext = True -> weiter ab dem gerade angewählten
    Function SelectedNode(): Integer; // -1, wenn keiner oder mehrere angewählt sind
    Procedure Arrange;
    Procedure LoadNodesPos();
    Procedure SaveNodesPos();

    Procedure LoadGraph(aMode: TMode);
    Procedure OnDeleteUserDataEvent(Sender: TObject; UserData: Pointer);
  public
    Procedure CreateCallerList(Const FFiles: TProjectFilesInfo; Const Project: TProject);
  End;

Var
  Form8: TForm8;

Implementation

Uses IniFiles, StrUtils, LazFileUtils, Unit9, Unit10
  , unit13 // Code Window
  ;

{$R *.lfm}

Operator = (a, b: TMethodDeclaration): Boolean;
Begin
  result := (a.lName = b.lName)
    And (a.FileName = b.FileName) // Dadurch dass die Dateinamen direkt vom System kommen brauchen wir die nicht Case Sensitiv machen ;)
  And (lowercase(a.ClassName) = lowercase(b.ClassName));
End;

Function MethodDeclaration(aClassName, aName, aFilename: String): TMethodDeclaration;
Begin
  result.ClassName := aClassName;
  result.Name := aName;
  result.lName := LowerCase(aName);
  result.FileName := aFilename;
End;

{ TForm8 }

Procedure TForm8.FormCreate(Sender: TObject);
Begin
  fMode := mNone;
  caption := 'Callgraph (beta)';
  Panel2.DoubleBuffered := true;
  GraphBox1 := TGraphView.Create(self);
  GraphBox1.Name := 'GraphBox1';
  GraphBox1.Parent := Panel2;
  GraphBox1.Align := alClient;
  GraphBox1.HorzScrollBar := ScrollBar1;
  GraphBox1.VertScrollBar := ScrollBar2;
  GraphBox1.OnDblClick := @GraphboxDblClick;
  GraphBox1.OnSelectionChanged := @GraphboxViewChanged;
  GraphBox1.OnViewChanged := @GraphboxViewChanged;
  GraphBox1.OnGetNodeHint := @GraphboxGetNodeHint;
  GraphBox1.PopupMenu := PopupMenu1;
  GraphBox1.Graph.OnDeleteNodeUserData := @OnDeleteUserDataEvent;
  GraphBox1.AddLegend(clBlack, 'calls');
  GraphBox1.LegendUses := 'called by the selected node';
  GraphBox1.LegendUsedBy := 'calls the selected node';
  GraphBox1.EmptyText := 'No calls found.';
End;

Procedure TForm8.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If (ssCtrl In Shift) And (Key = VK_F) Then Begin
    Edit1.SetFocus;
    Edit1.SelectAll;
    Key := 0;
  End;
  If (ssCtrl In Shift) And (Key = VK_A) And (Not (ActiveControl Is TCustomEdit)) Then Begin
    GraphBox1.SelectAll;
    Key := 0;
  End;
  If (Key = VK_ESCAPE) And (Shift = []) Then Begin
    // Erst die Auswahl aufheben, dann das Fenster schließen
    If GraphBox1.SelectedCount > 0 Then Begin
      GraphBox1.SelectNode(-1);
    End
    Else Begin
      Close;
    End;
    Key := 0;
  End;
End;

Procedure TForm8.FormMouseWheelDown(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; Var Handled: Boolean);
Begin
  Handled := GraphBox1.HandleMouseWheel(Shift, -1, Mouse.CursorPos);
End;

Procedure TForm8.FormMouseWheelUp(Sender: TObject; Shift: TShiftState;
  MousePos: TPoint; Var Handled: Boolean);
Begin
  Handled := GraphBox1.HandleMouseWheel(Shift, 1, Mouse.CursorPos);
End;

Procedure TForm8.ComboBox1Change(Sender: TObject);
Begin
  Case ComboBox1.ItemIndex Of
    0: LoadGraph(mUnits);
    1: LoadGraph(mClasses);
    2: LoadGraph(mMethods);
  End;
End;

Procedure TForm8.Edit1Change(Sender: TObject);
Begin
  Edit1.Font.Color := clDefault;
  SearchNode(false);
End;

Procedure TForm8.Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
  );
Begin
  If Key = VK_RETURN Then Begin
    SearchNode(true);
    Key := 0;
  End;
End;

Procedure TForm8.SearchNode(SearchNext: Boolean);
Var
  s: String;
  i, index: Integer;
Begin
  s := LowerCase(Edit1.Text);
  If (s = '') Or (GraphBox1.Graph.NodeCount = 0) Then exit;
  index := SelectedNode();
  If (index <> -1) And (Not SearchNext) Then dec(index); // Den Aktuellen mit Prüfen
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    index := (index + 1) Mod GraphBox1.Graph.NodeCount;
    If GraphBox1.Graph.IsNodeVisible(index) And (pos(s, LowerCase(GraphBox1.Graph.Node[index].Caption)) <> 0) Then Begin
      GraphBox1.SelectNode(index);
      GraphBox1.CenterNode(index);
      exit;
    End;
  End;
  Edit1.Font.Color := clRed; // Nichts gefunden
End;

Function TForm8.SelectedNode(): Integer;
Var
  i: Integer;
Begin
  result := -1;
  If GraphBox1.SelectedCount <> 1 Then exit;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then exit(i);
  End;
End;

Procedure TForm8.UpdateStatus;
Var
  i, vis, cnt: Integer;
Begin
  vis := 0;
  cnt := 0;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    cnt := cnt + length(GraphBox1.Graph.Node[i].Edges);
    If GraphBox1.Graph.IsNodeVisible(i) Then inc(vis);
  End;
  StatusBar1.Panels[0].Text := format('%d %s, %d connections', [GraphBox1.Graph.NodeCount, LowerCase(ComboBox1.Text), cnt]);
  If vis <> GraphBox1.Graph.NodeCount Then StatusBar1.Panels[0].Text := StatusBar1.Panels[0].Text + format(', %d hidden', [GraphBox1.Graph.NodeCount - vis]);
  Case GraphBox1.SelectedCount Of
    0: StatusBar1.Panels[1].Text := 'Click a node to highlight its calls';
    1: StatusBar1.Panels[1].Text := GraphBox1.Graph.Node[SelectedNode()].Caption;
  Else Begin
      StatusBar1.Panels[1].Text := inttostr(GraphBox1.SelectedCount) + ' nodes selected';
    End;
  End;
  StatusBar1.Panels[2].Text := 'Zoom ' + inttostr(round(GraphBox1.Zoom * 100)) + '%';
End;

Procedure TForm8.GraphboxViewChanged(Sender: TObject);
Begin
  UpdateStatus;
End;

Function TForm8.GraphboxGetNodeHint(Sender: TObject; NodeIndex: Integer): String;
Var
  p: ^TMethodDeclaration;
  i, j, cnt: Integer;
Begin
  p := GraphBox1.Graph.Node[NodeIndex].UserData;
  result := p^.RelativeFileName;
  If (fMode <> mUnits) And (p^.ClassName <> '') Then result := result + LineEnding + p^.ClassName;
  If fMode = mMethods Then Begin
    result := result + IfThen(p^.ClassName <> '', '.', LineEnding) + p^.Name + format(' (line %d)', [p^.Line]);
  End;
  cnt := 0;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If i = NodeIndex Then Continue;
    For j := 0 To high(GraphBox1.Graph.Node[i].Edges) Do Begin
      If GraphBox1.Graph.Node[i].Edges[j].EndIndex = NodeIndex Then Begin
        inc(cnt);
        break;
      End;
    End;
  End;
  result := result + LineEnding + format('calls %d, called by %d %s', [length(GraphBox1.Graph.Node[NodeIndex].Edges), cnt, LowerCase(ComboBox1.Text)]);
End;

Procedure TForm8.Arrange;
Begin
  Screen.Cursor := crHourGlass;
  Try
    GraphBox1.ArrangeByDependency;
  Finally
    Screen.Cursor := crDefault;
  End;
  GraphBox1.FitToWindow;
End;

Procedure TForm8.PopupMenu1Popup(Sender: TObject);
Begin
  MenuItem37.Enabled := SelectedNode() <> -1;
  MenuItem38.Enabled := SelectedNode() <> -1;
  MenuItem39.Enabled := GraphBox1.SelectedCount > 0;
  MenuItem41.Enabled := GraphBox1.SelectedCount > 0;
End;

Procedure TForm8.MenuItem28Click(Sender: TObject);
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

Procedure TForm8.MenuItem29Click(Sender: TObject);
Begin
  Arrange;
End;

Procedure TForm8.MenuItem31Click(Sender: TObject);
Begin
  GraphBox1.ZoomBy(1.25);
End;

Procedure TForm8.MenuItem32Click(Sender: TObject);
Begin
  GraphBox1.ZoomBy(1 / 1.25);
End;

Procedure TForm8.MenuItem33Click(Sender: TObject);
Begin
  GraphBox1.ZoomReset;
End;

Procedure TForm8.MenuItem34Click(Sender: TObject);
Begin
  GraphBox1.FitToWindow;
End;

Procedure TForm8.MenuItem35Click(Sender: TObject);
Begin
  GraphBox1.ArrangeAsCircle;
End;

Procedure TForm8.MenuItem36Click(Sender: TObject);
Begin
  // Hide indirect calls
  MenuItem36.Checked := Not MenuItem36.Checked;
  GraphBox1.HideIndirectEdges := MenuItem36.Checked;
End;

Procedure TForm8.MenuItem37Click(Sender: TObject);
Var
  p: ^TMethodDeclaration;
Begin
  // Open code
  If SelectedNode() = -1 Then exit;
  p := GraphBox1.Graph.Node[SelectedNode()].UserData;
  If fMode = mMethods Then Begin
    form13.OpenFile(fProject, p^.RelativeFileName, p^.Line);
  End
  Else Begin
    form13.OpenFile(fProject, p^.RelativeFileName);
  End;
End;

Procedure TForm8.MenuItem38Click(Sender: TObject);
Begin
  GraphboxDblClick(Nil);
End;

Procedure TForm8.MenuItem10Click(Sender: TObject);
Var
  sl: TStringList;
  i, j: Integer;
  aunit: String;
  p: ^TMethodDeclaration;
  n: TNode;
Begin
  // Mark by Unit
  sl := TStringList.Create;
  sl.Sorted := True;
  sl.Duplicates := dupIgnore;
  For i := 0 To high(fMethods) Do Begin
    aunit := lowercase(ExtractFileNameOnly(fMethods[i].FileName));
    sl.add(aunit);
  End;
  form10.CheckListBox1.items.Clear;
  form10.CheckListBox1.items.AddCommaText(sl.CommaText);
  If form10.ShowModal = mrOK Then Begin
    For i := 0 To form10.CheckListBox1.Items.Count - 1 Do Begin
      If form10.CheckListBox1.Checked[i] Then Begin
        For j := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
          p := GraphBox1.Graph.Node[j].UserData;
          If lowercase(ExtractFileNameOnly(p^.FileName)) = form10.CheckListBox1.Items[i] Then Begin
            n := GraphBox1.Graph.Node[j];
            n.Marked := true;
            GraphBox1.Graph.Node[j] := n;
          End;
        End;
      End;
    End;
    GraphBox1.Invalidate;
  End;
  sl.free;
End;

Procedure TForm8.MenuItem11Click(Sender: TObject);
Var
  sl: TStringList;
  i, j: Integer;
  aunit: String;
  p: ^TMethodDeclaration;
  n: TNode;
Begin
  // Mark by Class
  sl := TStringList.Create;
  sl.Sorted := True;
  sl.Duplicates := dupIgnore;
  For i := 0 To high(fMethods) Do Begin
    aunit := lowercase(fMethods[i].ClassName);
    sl.add(aunit);
  End;
  form10.CheckListBox1.items.Clear;
  form10.CheckListBox1.items.AddCommaText(sl.CommaText);
  If form10.ShowModal = mrOK Then Begin
    For i := 0 To form10.CheckListBox1.Items.Count - 1 Do Begin
      If form10.CheckListBox1.Checked[i] Then Begin
        For j := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
          p := GraphBox1.Graph.Node[j].UserData;
          If lowercase(p^.ClassName) = form10.CheckListBox1.Items[i] Then Begin
            n := GraphBox1.Graph.Node[j];
            n.Marked := true;
            GraphBox1.Graph.Node[j] := n;
          End;
        End;
      End;
    End;
    GraphBox1.Invalidate;
  End;
  sl.free;
End;

Procedure TForm8.MenuItem12Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // Mark by selected
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Marked := true;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm8.MenuItem13Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // UnMark by selected
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Marked := false;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
End;

Procedure TForm8.MenuItem15Click(Sender: TObject);
Begin
  // Show all
  GraphBox1.Graph.ShowAllNodes();
  GraphBox1.Invalidate;
  UpdateStatus;
End;

Procedure TForm8.MenuItem16Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // Hide Selected
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Selected Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Visible := false;
      n.Selected := false;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
  UpdateStatus;
End;

Procedure TForm8.MenuItem17Click(Sender: TObject);
Var
  i: Integer;
  n: TNode;
Begin
  // Hide Marked
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Marked Then Begin
      n := GraphBox1.Graph.Node[i];
      n.Visible := false;
      GraphBox1.Graph.Node[i] := n;
    End;
  End;
  GraphBox1.Invalidate;
  UpdateStatus;
End;

Procedure TForm8.MenuItem19Click(Sender: TObject);
Begin
  LoadGraph(mMethods);
End;

Procedure TForm8.MenuItem20Click(Sender: TObject);
Begin
  LoadGraph(mClasses);
End;

Procedure TForm8.MenuItem21Click(Sender: TObject);
Begin
  LoadGraph(mUnits);
End;

Procedure TForm8.MenuItem22Click(Sender: TObject);
Begin
  If fMode = mNone Then Begin // Default laden wir mal die Units dass ist am wenigsten "Verstörend" ;)
    LoadGraph(mUnits);
  End
  Else Begin
    LoadGraph(fMode);
  End;
End;

Procedure TForm8.MenuItem23Click(Sender: TObject);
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

Procedure TForm8.MenuItem24Click(Sender: TObject);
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

Procedure TForm8.MenuItem25Click(Sender: TObject);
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

Procedure TForm8.MenuItem26Click(Sender: TObject);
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

Procedure TForm8.MenuItem27Click(Sender: TObject);
Begin
  // Mark Cycles
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Graph.MarkCycles();
  GraphBox1.Invalidate;
  If GraphBox1.MarkedCount = 0 Then Showmessage('No cycles found.');
End;

Procedure TForm8.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  // Speichern
  SaveNodesPos();
End;

Procedure TForm8.MenuItem3Click(Sender: TObject);
Begin
  GraphBox1.Grid := MenuItem3.Checked;
  If MenuItem3.Checked Then GraphBox1.AlignToGrid;
End;

Procedure TForm8.MenuItem41Click(Sender: TObject);
Begin
  // Hide all but selected and connected
  If GraphBox1.SelectedCount = 0 Then Begin
    Showmessage('Error, no selected nodes, please select nodes first.');
    exit;
  End;
  GraphBox1.HideUnrelated;
  UpdateStatus;
End;

Procedure TForm8.MenuItem4Click(Sender: TObject);
Begin
  // Center out of range nodes
  GraphBox1.ArrangeOutOfRange;
End;

Procedure TForm8.MenuItem5Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm8.MenuItem6Click(Sender: TObject);
Var
  sl: TStringList;
  i: Integer;
Begin
  // Export as CSV
  //Exportieren der gesamten Liste, dann Fehler finden.
  If SaveDialog1.Execute Then Begin
    sl := TStringList.Create;
    sl.add('Caller;;;Calle;');
    sl.add('Filename;Classname;Name;Filename;Classname;Name;');
    For i := 0 To high(Calls) Do Begin
      sl.add(
        fMethods[Calls[i].Caller].FileName + ';' +
        fMethods[Calls[i].Caller].ClassName + ';' +
        fMethods[Calls[i].Caller].Name + ';' +
        fMethods[Calls[i].Calle].FileName + ';' +
        fMethods[Calls[i].Calle].ClassName + ';' +
        fMethods[Calls[i].Calle].Name + ';');
    End;
    sl.SaveToFile(SaveDialog1.FileName);
    sl.free;
  End;
End;

Procedure TForm8.MenuItem8Click(Sender: TObject);
Begin
  // Clear Marks
  GraphBox1.Graph.UndoMarkings;
  GraphBox1.Invalidate;
End;

Procedure TForm8.MenuItem9Click(Sender: TObject);
Var
  sl: TStringList;
  i: Integer;
  p: ^TMethodDeclaration;
Begin
  // Export Marks as CSV
  sl := TStringList.Create;
  sl.add('Filename;Classname;Name;');
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    If GraphBox1.Graph.Node[i].Marked Then Begin
      p := GraphBox1.Graph.Node[i].UserData;
      Case fMode Of
        mMethods: sl.add(p^.FileName + ';' + p^.ClassName + ';' + p^.Name + ';');
        mClasses: sl.add(p^.FileName + ';' + p^.ClassName + ';;');
      Else Begin
          sl.add(p^.FileName + ';;;');
        End;
      End;
    End;
  End;
  If sl.Count = 1 Then Begin
    showmessage('Error, no marked nodes, please mark nodes first.');
  End
  Else If SaveDialog1.Execute Then Begin
    sl.SaveToFile(SaveDialog1.FileName);
  End;
  sl.free;
End;

Function TForm8.getMethodIndex(Value: String): integer;
Var
  l, r, m: Integer;
Begin
  // fMethods ist nach lName sortiert -> Binäre Suche, bei mehrfach gleichen Einträgen wird der 1. zurück gegeben
  result := -1;
  value := LowerCase(Value);
  l := 0;
  r := high(fMethods);
  While l <= r Do Begin
    m := (l + r) Div 2;
    If CompareStr(fMethods[m].lName, Value) < 0 Then Begin
      l := m + 1;
    End
    Else Begin
      r := m - 1;
    End;
  End;
  If (l <= high(fMethods)) And (fMethods[l].lName = Value) Then result := l;
End;

Procedure TForm8.GraphboxDblClick(Sender: TObject);
Var
  index: integer;
  p: ^TMethodDeclaration;
  fn, cn, n: String;
Begin
  index := SelectedNode();
  If index <> -1 Then Begin
    p := GraphBox1.Graph.Node[index].UserData;
    fn := p^.RelativeFileName;
    cn := p^.ClassName;
    n := p^.Name;
    Case fMode Of
      mMethods: Begin
          // nichts
        End;
      mClasses: Begin
          n := '';
        End;
      mUnits: Begin
          cn := '';
          n := '';
        End;
    End;
    form9.LoadNode(fn, cn, n);
    If form9.ShowModal = mrOK Then MenuItem37Click(Nil);
  End;
End;

Procedure TForm8.LoadNodesPos;
Var
  i, FirstY: Integer;
  ini: TIniFile;
  g: String;
  n: TNode;
  Arranged: Boolean;
  NewNodes: TIntegerDynArray;
Begin
  Case fMode Of
    mMethods: g := 'MethodsNodes';
    mClasses: g := 'ClassesNodes';
    mUnits: g := 'UnitsNodes';
    mNone: Exit; // irgendwas stimmt hier nicht, raus ..
  End;
  ini := TIniFile.Create(fProject.FileName);
  Arranged := false;
  FirstY := low(Integer);
  NewNodes := Nil;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    If ini.ValueExists(g, n.Name + 'X') Then Begin
      n.position.x := ini.ReadInteger(g, n.Name + 'X', n.Position.X);
      n.position.Y := ini.ReadInteger(g, n.Name + 'Y', n.Position.Y);
      GraphBox1.Graph.Node[i] := n;
      If FirstY = low(Integer) Then FirstY := n.Position.Y;
      If n.Position.Y <> FirstY Then Arranged := true; // Alle in einer Zeile ist der Zustand den ältere Versionen speichern, wenn der User nichts anordnet
    End
    Else Begin
      setlength(NewNodes, length(NewNodes) + 1);
      NewNodes[high(NewNodes)] := i;
    End;
  End;
  ini.free;
  If Arranged Then Begin
    GraphBox1.ArrangeBelow(NewNodes);
    GraphBox1.FitToWindow;
  End
  Else Begin
    Arrange;
  End;
  MenuItem3Click(Nil); // ggf ausrichten am Raster
End;

Procedure TForm8.SaveNodesPos;
Var
  i: Integer;
  ini: TIniFile;
  g: String;
  n: TNode;
Begin
  Case fMode Of
    mMethods: g := 'MethodsNodes';
    mClasses: g := 'ClassesNodes';
    mUnits: g := 'UnitsNodes';
    mNone: exit;
  End;
  If GraphBox1.Graph.NodeCount = 0 Then exit;
  If fProject.FileName = '' Then exit; // Das Projekt wurde noch nicht gespeichert
  ini := TIniFile.Create(fProject.FileName);
  ini.CacheUpdates := true;
  For i := 0 To GraphBox1.Graph.NodeCount - 1 Do Begin
    n := GraphBox1.Graph.Node[i];
    ini.WriteInteger(g, n.Name + 'X', n.Position.X);
    ini.WriteInteger(g, n.Name + 'Y', n.Position.Y);
  End;
  Try
    SaveIniFile(ini);
  Except
    // Nicht weiter reichen, sonst lässt sich das Fenster nicht mehr schließen
    On E: Exception Do showmessage('Error, unable to store the node positions: ' + E.Message);
  End;
End;

Procedure TForm8.LoadGraph(aMode: TMode);
Var
  NodeOf: Array Of Integer; // Methode -> Knoten, die Suche nach dem Namen ist bei großen Projekten zu langsam

  Function GetNode(Index: Integer): Integer;
  Begin
    If NodeOf[Index] = -1 Then Begin
      Case aMode Of
        mMethods: NodeOf[Index] := GraphBox1.Graph.AddNode(fMethods[Index].FileName + '.' + fMethods[Index].ClassName + '.' + fMethods[Index].lName, fMethods[Index].Name, @fMethods[Index]);
        mClasses: NodeOf[Index] := GraphBox1.Graph.AddNode(fMethods[Index].FileName + '.' + fMethods[Index].ClassName, fMethods[Index].ClassName, @fMethods[Index]);
      Else Begin
          NodeOf[Index] := GraphBox1.Graph.AddNode(fMethods[Index].FileName, ExtractFileNameOnly(fMethods[Index].FileName), @fMethods[Index]);
        End;
      End;
    End;
    result := NodeOf[Index];
  End;

Var
  i, si, ei: Integer;
Begin
  SaveNodesPos;
  fMode := aMode;
  Case fMode Of
    mMethods: MenuItem19.Checked := true;
    mClasses: MenuItem20.Checked := true;
  Else Begin
      MenuItem21.Checked := true;
    End;
  End;
  ComboBox1.ItemIndex := ord(mUnits) - ord(fMode);
  GraphBox1.Graph.Clear;
  NodeOf := Nil;
  setlength(NodeOf, length(fMethods));
  For i := 0 To high(NodeOf) Do NodeOf[i] := -1;
  For i := 0 To high(Calls) Do Begin
    If (fMode = mClasses) And ((fMethods[Calls[i].Caller].ClassName = '') Or (fMethods[Calls[i].Calle].ClassName = '')) Then Continue;
    si := GetNode(Calls[i].Caller);
    ei := GetNode(Calls[i].Calle);
    If (Not MenuItem22.Checked) Or (si <> ei) Then Begin // Der Name reicht nicht, viele Klassen haben z.B. ein Create
      GraphBox1.Graph.AddEdge(si, ei, clblack, Nil, true);
    End;
  End;
  LoadNodesPos();
  GraphBox1.Invalidate;
  UpdateStatus;
End;

Procedure TForm8.OnDeleteUserDataEvent(Sender: TObject; UserData: Pointer);
Begin
  // Nichts sind ja addressen in ein definiertes Array !
End;

Procedure TForm8.CreateCallerList(Const FFiles: TProjectFilesInfo;
  Const Project: TProject);
  Procedure Quick(li, re: integer);
  Var
    l, r: Integer;
    h: TMethodDeclaration;
    p: String;
  Begin
    If Li < Re Then Begin
      p := fMethods[Trunc((li + re) / 2)].lName; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareStr(fMethods[l].lName, p) < 0 Do
          inc(l);
        While CompareStr(fMethods[r].lName, p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := fMethods[l];
          fMethods[l] := fMethods[r];
          fMethods[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

Var
  CallsCnt, MethodsCnt, i, j, l, index, k: integer;
  found: Boolean;
  unitfile: String;
Begin
  If Visible Then SaveNodesPos(); // Beim neu Laden sollen die verschobenen Knoten nicht verloren gehen
  // Der alte Graph zeigt auf die alte Methodenliste und gehört ggf. zu einem anderen Projekt -> der darf nicht mehr gespeichert werden
  GraphBox1.Graph.Clear;
  fProject := Project;
  // 1. Erstellen einer Liste aller Verfügbarer Funktionen aus Allen Dateien
  setlength(fMethods, 1024);
  MethodsCnt := 0;
  For i := 0 To high(FFiles) Do Begin
    For j := 0 To high(FFiles[i].Methods) Do Begin
      fMethods[MethodsCnt].ClassName := FFiles[i].Methods[j].ClassName;
      fMethods[MethodsCnt].Name := FFiles[i].Methods[j].Name;
      fMethods[MethodsCnt].lName := lowercase(FFiles[i].Methods[j].Name);
      fMethods[MethodsCnt].FileName := FFiles[i].Methods[j].Filename;
      fMethods[MethodsCnt].RelativeFileName := FFiles[i].Filename;
      fMethods[MethodsCnt].Line := FFiles[i].Methods[j].BeginLineInFile;
      fMethods[MethodsCnt].FilesInfo := point(i, j);
      inc(MethodsCnt);
      If MethodsCnt > high(fMethods) Then Begin
        setlength(fMethods, high(fMethods) + 1025);
      End;
    End;
  End;
  // 2. Sortieren der Liste (damit getMethodIndex functioniert)
  setlength(fMethods, MethodsCnt);
  Quick(0, MethodsCnt - 1);
  // 3. Durchgehen aller Identifiers aller Funktionen und schaun ob diese in der Liste aller Funktionen enthalten ist
  //    \-> ja, dann haben wir ne Kante für den Graphen ;)
  callsCnt := 0;
  setlength(Calls, 1024);

  For i := 0 To high(fMethods) Do Begin
    For k := 0 To FFiles[fMethods[i].FilesInfo.X].Methods[fMethods[i].FilesInfo.Y].IdentifierListCnt - 1 Do Begin
      l := getMethodIndex(FFiles[fMethods[i].FilesInfo.X].Methods[fMethods[i].FilesInfo.Y].IdentifierList[k]);
      If l >= 0 Then Begin
        // Theoretisch will der nun i auf l verlinken
        index := l;
        // Aber nicht nur l auch alle nachfolger die den Selben namen haben !
        While (index <= high(fMethods)) And (fMethods[l].lName = fMethods[index].lName) Do Begin
          (*
           Das Problem ist, dass wir hier viel zu viele finden, weil wir ja keine echt Code analyse haben
           Ruft eine Funktion TXY.Create z.b. inherited create auf -> Dann findet die viel zu viele
           das muss nun eingeschränkt werden
           1. Durch die Uses (ist die ziel funktion in einer anderen unit geht das gar nicht -> Raus
           2. (Zukunft) über die Anzahl der Parameter, denn auch die muss stimmen ;)
              \-> Die Anzahl der Parameter der Funktionen ist noch einfach zu bestimmen, aber ob ein Identifier eine Nachfolgende Parameterliste hast nicht mehr ganz so einfach ...
              \=> Beides muss der ufpsparser bereit stellen, sonst geht gar nichts !
           *)
          // 1. Prüfen der Uses
          unitfile := lowercase(ExtractFileNameOnly(fMethods[index].FileName));
          found := unitfile = lowercase(ExtractFileNameOnly(fMethods[i].FileName)); // Alle "eigenen" Funktionen werden ja auf jeden Fall gefunden
          If Not found Then Begin
            For j := 0 To high(FFiles[fMethods[i].FilesInfo.X].FileInfo.aUses) Do Begin
              If lowercase(FFiles[fMethods[i].FilesInfo.X].FileInfo.aUses[j]) = unitfile Then Begin
                found := true;
                break;
              End;
            End;
          End;
          If Not found Then Begin
            For j := 0 To high(FFiles[fMethods[i].FilesInfo.X].FileInfo.aImplementationUses) Do Begin
              If lowercase(FFiles[fMethods[i].FilesInfo.X].FileInfo.aImplementationUses[j]) = unitfile Then Begin
                found := true;
                break;
              End;
            End;
          End;
          If found Then Begin
            calls[CallsCnt].Caller := i;
            calls[CallsCnt].Calle := index;
            inc(CallsCnt);
            If CallsCnt > high(Calls) Then Begin
              setlength(Calls, high(Calls) + 1025);
            End;
          End;
          inc(index);
        End;
      End;
    End;
  End;
  setlength(Calls, CallsCnt);
  MenuItem22Click(Nil);
End;

End.

