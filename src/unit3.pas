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
Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  Menus, ExtCtrls, LCLType, laz.VirtualTrees, ufpc_understand, uclasstree;

Type

  TNodeData = Record
    Columns: Array Of String;
    FileIndex: integer; // Index in fList
  End;

  PNodeData = ^TNodeData;

  { TForm3 }

  TForm3 = Class(TForm)
    Button1: TButton;
    Edit1: TEdit;
    LazVirtualStringTree1: TLazVirtualStringTree;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    StatusBar1: TStatusBar;
    Procedure Button1Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure LazVirtualStringTree1DblClick(Sender: TObject);
    Procedure LazVirtualStringTree1FreeNode(Sender: TBaseVirtualTree;
      Node: PVirtualNode);
    Procedure LazVirtualStringTree1GetNodeDataSize(Sender: TBaseVirtualTree;
      Var NodeDataSize: Integer);
    Procedure LazVirtualStringTree1GetText(Sender: TBaseVirtualTree;
      Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType;
      Var CellText: String);
    Procedure LazVirtualStringTree1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure LazVirtualStringTree1PaintText(Sender: TBaseVirtualTree;
      Const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      TextType: TVSTTextType);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
  private
    CSV_export: TStringList;
    fList: TProjectFilesInfo; // Das wird aktuell noch nicht verwendet, könnte aber
    fProject: TProject;
    Procedure SearchClass(SearchNext: Boolean); // Sucht Edit1.Text, SearchNext = True -> weiter ab dem gerade angewählten
  public
    Function LoadClasses(aList: TProjectFilesInfo; Project: TProject): Boolean;
  End;

Var
  Form3: TForm3;

Implementation

{$R *.lfm}

Uses
  math, strutils
  , unit13; // Code Window

{ TForm3 }

Procedure TForm3.FormCreate(Sender: TObject);
Begin
  caption := 'Class hierarchy';
  LazVirtualStringTree1.TreeOptions.SelectionOptions := LazVirtualStringTree1.TreeOptions.SelectionOptions + [toFullRowSelect];
  LazVirtualStringTree1.TreeOptions.MiscOptions := LazVirtualStringTree1.TreeOptions.MiscOptions - [toToggleOnDblClick]; // Der Doppelklick öffnet den Code
  CSV_export := TStringList.Create;
End;

Procedure TForm3.FormShow(Sender: TObject);
Begin
  LazVirtualStringTree1.SetFocus;
End;

Procedure TForm3.SearchClass(SearchNext: Boolean);
Var
  n: PVirtualNode;
  s: String;
  i: Integer;
  aData: PNodeData;
Begin
  s := LowerCase(Edit1.Text);
  If s = '' Then exit;
  n := LazVirtualStringTree1.GetFirstSelected();
  If SearchNext And assigned(n) Then n := LazVirtualStringTree1.GetNext(n);
  For i := 0 To LazVirtualStringTree1.TotalCount Do Begin // Einmal komplett rum
    If Not assigned(n) Then n := LazVirtualStringTree1.GetFirst();
    If Not assigned(n) Then break;
    aData := LazVirtualStringTree1.GetNodeData(n);
    If pos(s, LowerCase(aData^.Columns[0])) <> 0 Then Begin
      LazVirtualStringTree1.ClearSelection;
      LazVirtualStringTree1.FocusedNode := n;
      LazVirtualStringTree1.Selected[n] := true;
      LazVirtualStringTree1.ScrollIntoView(n, true);
      Edit1.Font.Color := clDefault;
      exit;
    End;
    n := LazVirtualStringTree1.GetNext(n);
  End;
  Edit1.Font.Color := clRed; // Nichts gefunden
End;

Procedure TForm3.Edit1Change(Sender: TObject);
Begin
  Edit1.Font.Color := clDefault;
  SearchClass(false);
End;

Procedure TForm3.Edit1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    SearchClass(true);
    Key := 0;
  End;
End;

Procedure TForm3.FormDestroy(Sender: TObject);
Begin
  CSV_export.free;
End;

Procedure TForm3.LazVirtualStringTree1DblClick(Sender: TObject);
Var
  n: PVirtualNode;
  aData: PNodeData;
Begin
  // Open Code
  n := LazVirtualStringTree1.GetFirstSelected();
  If assigned(n) Then Begin
    aData := LazVirtualStringTree1.GetNodeData(n);
    If length(adata^.Columns) >= 3 Then Begin
      If adata^.Columns[1] <> '' Then Begin
        //adata^.Columns[0] := Root^.RootElement.Name;
        //adata^.Columns[1] := Root^.RootElement.FileName;
        //adata^.Columns[2] := Root^.RootElement.Line;
        Form13.OpenFile(fProject, adata^.Columns[1], strtointdef(adata^.Columns[2], -1));
      End
      Else Begin
        LazVirtualStringTree1.Expanded[n] := Not LazVirtualStringTree1.Expanded[n]; // Gehört nicht zum Projekt
      End;
    End;
  End;
End;

Procedure TForm3.LazVirtualStringTree1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    LazVirtualStringTree1DblClick(Nil);
    Key := 0;
  End;
End;

Procedure TForm3.LazVirtualStringTree1PaintText(Sender: TBaseVirtualTree;
  Const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  TextType: TVSTTextType);
Var
  aData: PNodeData;
Begin
  // Klassen die nicht zum Projekt gehören
  aData := LazVirtualStringTree1.GetNodeData(Node);
  If (length(aData^.Columns) >= 2) And (aData^.Columns[1] = '') And (Not (vsSelected In Node^.States)) Then Begin
    TargetCanvas.Font.Color := clGrayText;
  End;
End;

Procedure TForm3.LazVirtualStringTree1FreeNode(Sender: TBaseVirtualTree;
  Node: PVirtualNode);
Var
  Data: PNodeData;
Begin
  Data := LazVirtualStringTree1.GetNodeData(Node);
  If Assigned(Data) Then Begin
    setlength(data^.Columns, 0);
  End;
End;

Procedure TForm3.LazVirtualStringTree1GetNodeDataSize(Sender: TBaseVirtualTree;
  Var NodeDataSize: Integer);
Begin
  NodeDataSize := SizeOf(TNodeData);
End;

Procedure TForm3.LazVirtualStringTree1GetText(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType;
  Var CellText: String);
Var
  Data: PNodeData;
Begin
  CellText := '';
  Data := LazVirtualStringTree1.GetNodeData(Node);
  If (Column >= 0) And (Column <= high(data^.Columns)) Then Begin
    CellText := Data^.Columns[Column];
  End;
End;

Procedure TForm3.MenuItem1Click(Sender: TObject);
Begin
  // Export as CSV
  If SaveDialog1.Execute Then Begin
    CSV_export.SaveToFile(SaveDialog1.FileName);
  End;
End;

Procedure TForm3.MenuItem3Click(Sender: TObject);
Begin
  // Expand all
  LazVirtualStringTree1.FullExpand();
End;

Procedure TForm3.MenuItem4Click(Sender: TObject);
Begin
  // Collapse all
  LazVirtualStringTree1.FullCollapse();
End;

Function TForm3.LoadClasses(aList: TProjectFilesInfo; Project: TProject
  ): Boolean;
Var
  ClassCount: integer;
  InterfaceCount: integer;

  Function Traverse(Root: PRoot; aRoot: PVirtualNode): PVirtualNode;
  Var
    i: Integer;
    aData: PNodeData;
  Begin
    result := LazVirtualStringTree1.AddChild(aRoot);
    aData := LazVirtualStringTree1.GetNodeData(result);
    If Root^.RootElement.FileName <> '' Then Begin
      CSV_export.Add(Format('%s;%s;%s;%s', [Root^.RootElement.Name, Root^.RootElement.parent, Root^.RootElement.FileName, Root^.RootElement.Line]));
    End;
    aData^.FileIndex := root^.RootElement.FileIndex;
    setlength(adata^.Columns, 3);
    adata^.Columns[0] := Root^.RootElement.Name;
    adata^.Columns[1] := Root^.RootElement.FileName;
    adata^.Columns[2] := Root^.RootElement.Line;

    If (Root^.RootElement.FileName <> '') Then Begin
      If (Root^.RootElement.IsInterface) Then Begin
        inc(InterfaceCount);
      End
      Else Begin
        inc(ClassCount);
      End;
    End;

    For i := 0 To high(Root^.Childs) Do Begin
      Traverse(Root^.Childs[i], result);
    End;
  End;

Var
  CS: TClassSorter;
  aRoot, aroot2: PVirtualNode;
  WithInterfaces: Boolean;
Begin
  fProject := Project;
  result := false;
  If high(aList) = -1 Then exit;
  fList := aList;

  cs := CreateClassTree(aList);
  WithInterfaces := length(cs.Roots) > 1;
  (*
   * Die Einträge dürfen leider nicht sortiert werden
   * Da sonst Kinder vor Eltern in den  LazVirtualStringTree1 geadded werden würden !
   *)
  ClassCount := 0;
  InterfaceCount := 0;
  LazVirtualStringTree1.Clear;
  CSV_export.Clear;
  CSV_export.Add('Class;Parent;File;Line');
  aroot := Traverse(cs.Roots[0], Nil);
  If WithInterfaces Then Begin
    aroot2 := Traverse(cs.Roots[1], Nil);
  End;
  cs.free;
  LazVirtualStringTree1.FullExpand(aRoot);
  If WithInterfaces Then Begin
    LazVirtualStringTree1.FullExpand(aroot2);
  End;
  LazVirtualStringTree1.Header.AutoFitColumns(false, smaAllColumns, 0, 0);
  LazVirtualStringTree1.Header.Columns[0].Width := max(260, LazVirtualStringTree1.Header.Columns[0].Width);
  If WithInterfaces Then Begin
    StatusBar1.Panels[0].Text := format('%d interfaces, %d classes', [InterfaceCount, ClassCount]);
  End
  Else Begin
    StatusBar1.Panels[0].Text := format('%d classes', [ClassCount]);
  End;
  result := true;
End;

Procedure TForm3.Button1Click(Sender: TObject);
Begin
  close;
End;

End.

