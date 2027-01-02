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
Unit Unit5;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ComCtrls, StdCtrls,
  Grids, ExtCtrls, Menus, LCLType, ufpc_understand, ufpcparser;

Type

  { TForm5 }

  TForm5 = Class(TForm)
    Button1: TButton;
    CheckBox1: TCheckBox;
    Edit1: TEdit;
    Label1: TLabel;
    ListBox1: TListBox;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    PaintBox1: TPaintBox;
    Panel1: TPanel;
    Panel2: TPanel;
    Panel3: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    Splitter1: TSplitter;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure ListBox1Click(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure PaintBox1Paint(Sender: TObject);
    Procedure StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
      BRow: Integer; Var Result: integer);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
      aState: TGridDrawState);
  private
    fCCColors: TCCColors;
    fFileInfos: Array Of TProcInfos; // Index = Index in ListBox1 - 1
    fProject: TProject;
    Procedure FillGrid(ListIndex: Integer; Filter: String; MinCC: Integer); // ListIndex = 0 -> Alle
  public
    Function LoadFunctions(aList: TProjectFilesInfo; Project: TProject): Boolean;
  End;

Var
  Form5: TForm5;

Implementation

{$R *.lfm}

Uses math
  , Unit13 // Code Window
  , ugraphview
  , uformtools
  ;

Const
  IndexFilename = 0;
  IndexKind = 1;
  IndexClass = 2;
  IndexName = 3;
  IndexCC = 4;
  IndexCaseCC = 5;
  IndexLine = 6;
  IndexLength = 7;

  { TForm5 }

Procedure TForm5.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm5.FormCreate(Sender: TObject);
Begin
  caption := 'Cyclomatic complexity viewer';
  SortGrid(StringGrid1, IndexCC, soDescending);
End;

Procedure TForm5.FormShow(Sender: TObject);
Begin
  StringGrid1.SetFocus;
End;

Procedure TForm5.Edit1Change(Sender: TObject);
Begin
  ListBox1Click(Nil);
End;

Procedure TForm5.FillGrid(ListIndex: Integer; Filter: String; MinCC: Integer);
Var
  i, j, cnt: Integer;
Begin
  Filter := LowerCase(Filter);
  StringGrid1.BeginUpdate;
  // Erst mal Platz für alle machen, dass ist deutlich schneller als jede Zeile einzeln anzufügen
  cnt := 0;
  For i := 0 To high(fFileInfos) Do cnt := cnt + length(fFileInfos[i]);
  StringGrid1.RowCount := cnt + 1;
  cnt := 0;
  For i := 0 To high(fFileInfos) Do Begin
    If (ListIndex <> 0) And (ListIndex - 1 <> i) Then Continue;
    For j := 0 To high(fFileInfos[i]) Do Begin
      If fFileInfos[i][j].CC < MinCC Then Continue;
      If (Filter <> '') And (pos(Filter, LowerCase(fFileInfos[i][j].ClassName + '.' + fFileInfos[i][j].Name)) = 0) Then Continue;
      inc(cnt);
      StringGrid1.Cells[IndexFilename, cnt] := ListBox1.Items[i + 1];
      StringGrid1.Cells[IndexKind, cnt] := fFileInfos[i][j].Method;
      StringGrid1.Cells[IndexClass, cnt] := fFileInfos[i][j].ClassName;
      StringGrid1.Cells[IndexName, cnt] := fFileInfos[i][j].Name;
      StringGrid1.Cells[IndexCC, cnt] := inttostr(fFileInfos[i][j].CC);
      StringGrid1.Cells[IndexCaseCC, cnt] := inttostr(fFileInfos[i][j].CaseCC);
      StringGrid1.Cells[IndexLine, cnt] := inttostr(fFileInfos[i][j].BeginLineInFile);
      StringGrid1.Cells[IndexLength, cnt] := inttostr(fFileInfos[i][j].EndLineInFile - fFileInfos[i][j].BeginLineInFile + 1);
    End;
  End;
  StringGrid1.RowCount := cnt + 1;
  StringGrid1.Columns[IndexFilename].Visible := (ListIndex = 0) And ListBox1.Visible;
  SortGrid(StringGrid1, StringGrid1.SortColumn, StringGrid1.SortOrder);
  StringGrid1.EndUpdate;
End;

Procedure TForm5.ListBox1Click(Sender: TObject);
Var
  MinCC, i: Integer;
Begin
  If ListBox1.ItemIndex <> -1 Then Begin
    MinCC := 0;
    If CheckBox1.Checked Then MinCC := fCCColors.LevelGood + 1;
    FillGrid(ListBox1.ItemIndex, Edit1.Text, MinCC);
    If StringGrid1.RowCount > 1 Then StringGrid1.Row := 1;
    StringGrid1.AutoSizeColumns;
    For i := 0 To StringGrid1.ColCount - 1 Do Begin // Ein einzelner sehr langer Name soll nicht die Zahlen aus dem Bild schieben
      If StringGrid1.ColWidths[i] > 230 Then StringGrid1.ColWidths[i] := 230;
    End;
    label1.Caption := format('%d methods', [StringGrid1.RowCount - 1]);
  End;
End;

Procedure TForm5.MenuItem1Click(Sender: TObject);
Begin
  // Export as CSV
  If SaveDialog1.Execute Then Begin
    StringGrid1.SaveToCSVFile(SaveDialog1.FileName, ';', true, true);
  End;
End;

Procedure TForm5.MenuItem2Click(Sender: TObject);
Var
  m: TMemoryStream;
  i: Integer;
Begin
  // Export All as CSV
  If SaveDialog1.Execute Then Begin
    m := TMemoryStream.Create;
    For i := 1 To ListBox1.Items.Count - 1 Do Begin // 0 = Alle
      FillGrid(i, '', 0);
      StringGrid1.SaveToCSVStream(m, ';', i = 1, false);
    End;
    m.SaveToFile(SaveDialog1.FileName);
    m.free;
    ListBox1Click(Nil);
  End;
End;

Procedure TForm5.PaintBox1Paint(Sender: TObject);
Begin
  PaintCCLegend(PaintBox1, fCCColors);
End;

Procedure TForm5.StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
  BRow: Integer; Var Result: integer);
Begin
  If acol <> bCol Then Begin
    Raise Exception.Create('TForm2.StringGrid1CompareCells, falsche Sortierung!');
  End;
  If acol In [IndexCC, IndexLine, IndexCaseCC, IndexLength] Then Begin
    result := strtointdef(StringGrid1.Cells[ACol, ARow], 0) - strtointdef(StringGrid1.Cells[BCol, BRow], 0);
  End
  Else Begin
    result := CompareText(StringGrid1.Cells[ACol, ARow], StringGrid1.Cells[BCol, BRow]);
  End;
  If StringGrid1.SortOrder = soDescending Then Begin
    result := -Result;
  End;
End;

Procedure TForm5.StringGrid1DblClick(Sender: TObject);
Begin
  // Open Code
  If (Sender = StringGrid1) And (Not MouseOverRow(StringGrid1)) Then exit; // Doppelklick auf die Überschrift
  If (StringGrid1.RowCount > 1) And (StringGrid1.Row > 0) Then Begin
    // Es gibt etwas zum Anspringen
    form13.OpenFile(fProject, StringGrid1.Cells[IndexFilename, StringGrid1.Row], strtointdef(StringGrid1.Cells[IndexLine, StringGrid1.Row], -1));
  End
  Else Begin
    // Die Datei hat gar keine Erkannten Funktionen
    If ListBox1.ItemIndex > 0 Then Begin
      form13.OpenFile(fProject, ListBox1.Items[ListBox1.ItemIndex]);
    End;
  End;
End;

Procedure TForm5.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    StringGrid1DblClick(MenuItem3);
    Key := 0;
  End;
End;

Procedure TForm5.StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
  aState: TGridDrawState);
Begin
  If (acol In [IndexCC, IndexCaseCC]) And (aRow > 0) And (StringGrid1.Cells[aCol, aRow] <> '0') Then Begin
    StringGrid1.Canvas.Brush.Color := CCToColor(fCCColors, StrToIntDef(StringGrid1.Cells[aCol, aRow], 0));
    StringGrid1.Canvas.Font.Color := ReadableTextColor(StringGrid1.Canvas.Brush.Color);
  End;
End;

Function TForm5.LoadFunctions(aList: TProjectFilesInfo; Project: TProject): Boolean;
Var
  i: Integer;
  old: String;
Begin
  fProject := Project;
  fCCColors := Project.CCColors;
  result := false;
  old := '';
  If ListBox1.ItemIndex > 0 Then old := ListBox1.Items[ListBox1.ItemIndex];
  ListBox1.Clear;
  setlength(fFileInfos, length(aList));
  If high(aList) = -1 Then exit;
  listbox1.items.add(format('All (%d units)', [length(aList)]));
  For i := 0 To high(aList) Do Begin
    listbox1.items.add(alist[i].FileName);
    fFileInfos[i] := alist[i].Methods;
  End;
  ListBox1.Visible := length(aList) > 1;
  Splitter1.Visible := ListBox1.Visible;
  Splitter1.Left := ListBox1.Left + ListBox1.Width; // Sonst landet er ggf. Links von der Liste
  CheckBox1.Hint := format('Shows only methods with a complexity greater than %d', [fCCColors.LevelGood]);
  ListBox1.ItemIndex := max(0, ListBox1.Items.IndexOf(old)); // Beim Aktualisieren die Auswahl behalten
  ListBox1Click(Nil);
  PaintBox1.Invalidate;
  result := true;
End;

End.

