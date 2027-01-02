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
Unit Unit15;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  Grids, Menus, LCLType, ufpc_understand, uprojectrisks;

Type

  { TForm15 }

  TForm15 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    CheckBox1: TCheckBox;
    Edit1: TEdit;
    Label1: TLabel;
    Label2: TLabel;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    PaintBox1: TPaintBox;
    Panel1: TPanel;
    Panel2: TPanel;
    Panel3: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure PaintBox1Paint(Sender: TObject);
    Procedure StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
      BRow: Integer; Var Result: integer);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
      aState: TGridDrawState);
    Procedure StringGrid1Selection(Sender: TObject; aCol, aRow: Integer);
  private
    fProject: TProject;
    fAllFiles, fFiles: TProjectFilesInfo;
    fRisks: TRisks;
    Function RiskOfRow(aRow: Integer): Integer; // Index in fRisks, -1 = keiner
    Procedure FillGrid;
    Procedure UpdateDetails;
  public
    (*
     * AllFiles = Alle Dateien des Projektes, aList = Die Dateien die angezeigt werden sollen
     *)
    Function LoadRisks(aAllFiles, aList: TProjectFilesInfo; Project: TProject): Boolean;
  End;

Var
  Form15: TForm15;

Implementation

{$R *.lfm}

Uses Math
  , unit13 // Code Window
  , uformtools
  , ugraphview
  ;

Const
  IndexLevel = 0;
  IndexName = 1;
  IndexUnit = 2;
  IndexReason = 3;
  IndexUsedBy = 4;
  IndexAccepted = 5;

  { TForm15 }

Procedure TForm15.FormCreate(Sender: TObject);
Begin
  Caption := 'Risks';
  fRisks := Nil;
End;

Procedure TForm15.FormShow(Sender: TObject);
Begin
  StringGrid1.SetFocus;
End;

Procedure TForm15.Button1Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm15.Button2Click(Sender: TObject);
Var
  r: Integer;
Begin
  // Open Code
  r := RiskOfRow(StringGrid1.Row);
  If r <> -1 Then form13.OpenFile(fProject, fRisks[r].Filename, fRisks[r].Line);
End;

Procedure TForm15.Button3Click(Sender: TObject);
Var
  r: Integer;
  Reason: String;
Begin
  // Accept / Revoke
  r := RiskOfRow(StringGrid1.Row);
  If r = -1 Then exit;
  If fRisks[r].Accepted Then Begin
    fProject.RevokeRisk(fRisks[r].Id);
  End
  Else Begin
    Reason := '';
    If Not InputQuery('Accept risk', 'Why is this acceptable: ' + fRisks[r].Name, Reason) Then exit;
    If trim(Reason) = '' Then Begin
      showmessage('Please enter a reason, it is also shown in the report.');
      exit;
    End;
    fProject.AcceptRisk(fRisks[r].Id, ord(fRisks[r].Level), trim(Reason));
  End;
  LoadRisks(fAllFiles, fFiles, fProject);
End;

Procedure TForm15.Edit1Change(Sender: TObject);
Begin
  FillGrid;
End;

Procedure TForm15.MenuItem3Click(Sender: TObject);
Begin
  // Export as CSV
  If SaveDialog1.Execute Then Begin
    StringGrid1.SaveToCSVFile(SaveDialog1.FileName, ';', true, true);
  End;
End;

Procedure TForm15.PaintBox1Paint(Sender: TObject);
Var
  l: TRiskLevel;
  x, w, h: Integer;
  s: String;
  Counts: TRiskCounts;
Begin
  // Die "Ampel": wie viele Risiken gibt es in welcher Stufe
  If fProject = Nil Then exit;
  Counts := CountRisks(fRisks, false);
  h := PaintBox1.Canvas.TextHeight('Ag') + 10;
  x := 0;
  For l := high(TRiskLevel) Downto low(TRiskLevel) Do Begin
    s := format('%d %s', [Counts[l], RiskLevelToString(l)]);
    w := PaintBox1.Canvas.TextWidth(s) + 20;
    PaintBox1.Canvas.Brush.Style := bsSolid;
    PaintBox1.Canvas.Brush.Color := CCLevelToColor(fProject.CCColors, RiskLevelToCCLevel(l));
    PaintBox1.Canvas.FillRect(x, 0, x + w, h);
    PaintBox1.Canvas.Font.Color := ReadableTextColor(PaintBox1.Canvas.Brush.Color);
    PaintBox1.Canvas.TextOut(x + 10, 5, s);
    x := x + w + 8;
  End;
End;

Function TForm15.RiskOfRow(aRow: Integer): Integer;
Begin
  result := -1;
  If (aRow < 1) Or (aRow >= StringGrid1.RowCount) Then exit;
  result := PtrInt(StringGrid1.Objects[0, aRow]) - 1;
  If result > high(fRisks) Then result := -1;
End;

Procedure TForm15.FillGrid;
Var
  i, cnt: Integer;
  Filter: String;
Begin
  Filter := lowercase(Edit1.Text);
  StringGrid1.BeginUpdate;
  StringGrid1.RowCount := length(fRisks) + 1;
  cnt := 0;
  For i := 0 To high(fRisks) Do Begin
    If fRisks[i].Accepted And (Not CheckBox1.Checked) Then Continue;
    If (Filter <> '') And (pos(Filter, lowercase(fRisks[i].Name + ' ' + fRisks[i].UnitName)) = 0) Then Continue;
    inc(cnt);
    StringGrid1.Objects[0, cnt] := TObject(PtrInt(i + 1));
    StringGrid1.Cells[IndexLevel, cnt] := RiskLevelToString(fRisks[i].Level);
    StringGrid1.Cells[IndexName, cnt] := fRisks[i].Name;
    StringGrid1.Cells[IndexUnit, cnt] := fRisks[i].UnitName;
    StringGrid1.Cells[IndexReason, cnt] := String.Join(', ', fRisks[i].Reasons);
    StringGrid1.Cells[IndexUsedBy, cnt] := inttostr(fRisks[i].UsedBy);
    StringGrid1.Cells[IndexAccepted, cnt] := fRisks[i].AcceptReason;
  End;
  StringGrid1.RowCount := cnt + 1;
  StringGrid1.Columns[IndexAccepted].Visible := CheckBox1.Checked;
  StringGrid1.AutoSizeColumns;
  For i := 0 To StringGrid1.ColCount - 1 Do Begin
    If StringGrid1.ColWidths[i] > 380 Then StringGrid1.ColWidths[i] := 380;
  End;
  If StringGrid1.SortColumn <> -1 Then StringGrid1.SortColRow(true, StringGrid1.SortColumn);
  StringGrid1.EndUpdate;
  If cnt > 0 Then StringGrid1.Row := EnsureRange(StringGrid1.Row, 1, cnt);
  label1.Caption := format('%d risks', [cnt]);
  UpdateDetails;
End;

Procedure TForm15.UpdateDetails;
Var
  r: Integer;
  s: String;
Begin
  r := RiskOfRow(StringGrid1.Row);
  Button2.Enabled := r <> -1;
  Button3.Enabled := r <> -1;
  Button3.Caption := 'Accept ...';
  If r = -1 Then Begin
    label2.Caption := 'No risks found.';
    If length(fRisks) > 0 Then label2.Caption := 'No risks to show, please check the filter.';
    exit;
  End;
  s := fRisks[r].Name + ': ' + String.Join(', ', fRisks[r].Reasons) + LineEnding + fRisks[r].Advice;
  If fRisks[r].Accepted Then Begin
    Button3.Caption := 'Revoke';
    s := s + LineEnding + 'Accepted: ' + fRisks[r].AcceptReason;
  End;
  label2.Caption := s;
End;

Procedure TForm15.StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
  BRow: Integer; Var Result: integer);
Var
  a, b: Integer;
Begin
  a := RiskOfRow(ARow);
  b := RiskOfRow(BRow);
  result := 0;
  If (a = -1) Or (b = -1) Then exit;
  Case ACol Of
    IndexLevel: result := ord(fRisks[a].Level) - ord(fRisks[b].Level);
    IndexUsedBy: result := fRisks[a].UsedBy - fRisks[b].UsedBy;
  Else Begin
      result := CompareText(StringGrid1.Cells[ACol, ARow], StringGrid1.Cells[BCol, BRow]);
    End;
  End;
  If StringGrid1.SortOrder = soDescending Then result := -result;
  If result = 0 Then result := a - b; // Gleiches bleibt in der Reihenfolge der Dringlichkeit
End;

Procedure TForm15.StringGrid1DblClick(Sender: TObject);
Begin
  If MouseOverRow(StringGrid1) Then Button2Click(Nil);
End;

Procedure TForm15.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    Button2Click(Nil);
    Key := 0;
  End;
End;

Procedure TForm15.StringGrid1PrepareCanvas(Sender: TObject; aCol,
  aRow: Integer; aState: TGridDrawState);
Var
  r: Integer;
Begin
  r := RiskOfRow(aRow);
  If r = -1 Then exit;
  If aCol = IndexLevel Then Begin
    StringGrid1.Canvas.Brush.Color := CCLevelToColor(fProject.CCColors, RiskLevelToCCLevel(fRisks[r].Level));
    StringGrid1.Canvas.Font.Color := ReadableTextColor(StringGrid1.Canvas.Brush.Color);
  End
  Else If fRisks[r].Accepted And (Not (gdSelected In aState)) Then Begin
    StringGrid1.Canvas.Font.Color := clGrayText;
  End;
End;

Procedure TForm15.StringGrid1Selection(Sender: TObject; aCol, aRow: Integer);
Begin
  UpdateDetails;
End;

Function TForm15.LoadRisks(aAllFiles, aList: TProjectFilesInfo;
  Project: TProject): Boolean;
Begin
  result := length(aList) > 0;
  If Not result Then exit;
  fProject := Project;
  fAllFiles := aAllFiles;
  fFiles := aList;
  fRisks := FindRisks(aAllFiles, aList, Project);
  FillGrid;
  PaintBox1.Invalidate;
End;

End.
