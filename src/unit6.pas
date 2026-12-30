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
Unit Unit6;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Grids, Menus,
  ExtCtrls, LCLType, ufpcparser, ufpc_understand;

Type

  { TForm6 }

  TForm6 = Class(TForm)
    Button1: TButton;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    PaintBox1: TPaintBox;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    SaveDialog1: TSaveDialog;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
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
    fProject: TProject;
  public
    Procedure ClearGrid(Const Project: TProject);
    Procedure AddDataset(Filename: String; Const AData: TFileInfo;
      MethodCount: integer; AvgCC: Single; MaxCC: Integer);
    Procedure Finish; // Muss nach dem letzten AddDataset aufgerufen werden
  End;

Var
  Form6: TForm6;

Implementation

Uses math
  , Unit13 // Code Window
  , ugraphview
  , uformtools
  ;

{$R *.lfm}

Const
  IndexFilename = 0;
  IndexCodeLines = 1;
  IndesTotalLines = 2;
  IndexClassesCount = 3;
  IndexMethodsCount = 4;
  IndexAveraceCC = 5;
  IndexMaxCC = 6;

  { TForm6 }

Procedure TForm6.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm6.FormCreate(Sender: TObject);
Begin
  caption := 'Code statistics per unit';
End;

Procedure TForm6.MenuItem1Click(Sender: TObject);
Begin
  // Export as CSV
  If SaveDialog1.Execute Then Begin
    StringGrid1.SaveToCSVFile(SaveDialog1.FileName, ';', true);
  End;
End;

Procedure TForm6.PaintBox1Paint(Sender: TObject);
Begin
  PaintCCLegend(PaintBox1, fCCColors);
End;

Procedure TForm6.StringGrid1CompareCells(Sender: TObject; ACol, ARow, BCol,
  BRow: Integer; Var Result: integer);
Begin
  If acol <> bCol Then Begin
    Raise Exception.Create('TForm2.StringGrid1CompareCells, falsche Sortierung!');
  End;
  If acol = IndexFilename Then Begin
    result := CompareText(StringGrid1.Cells[ACol, ARow], StringGrid1.Cells[BCol, BRow]);
  End
  Else Begin
    If acol = IndexAveraceCC Then Begin
      result := CompareValue(StrToFloatDef(StringGrid1.Cells[ACol, ARow], 0), StrToFloatDef(StringGrid1.Cells[BCol, BRow], 0));
    End
    Else Begin
      result := strtointdef(StringGrid1.Cells[ACol, ARow], 0) - strtointdef(StringGrid1.Cells[BCol, BRow], 0);
    End;
  End;
  If StringGrid1.SortOrder = soDescending Then Begin
    result := -Result;
  End;
End;

Procedure TForm6.StringGrid1DblClick(Sender: TObject);
Begin
  // Open Code
  If (Sender = StringGrid1) And (Not MouseOverRow(StringGrid1)) Then exit; // Doppelklick auf die Überschrift
  If StringGrid1.Row > 0 Then Begin
    form13.OpenFile(fProject, StringGrid1.Cells[IndexFilename, StringGrid1.Row]);
  End;
End;

Procedure TForm6.StringGrid1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If Key = VK_RETURN Then Begin
    StringGrid1DblClick(MenuItem2);
    Key := 0;
  End;
End;

Procedure TForm6.StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
  aState: TGridDrawState);
Var
  val: integer;
Begin
  If (acol In [IndexAveraceCC, IndexMaxCC]) And (aRow > 0) And (StringGrid1.Cells[IndexMethodsCount, aRow] <> '0') Then Begin
    If acol In [IndexAveraceCC] Then Begin
      val := ceil(StrToFloatDef(StringGrid1.Cells[aCol, aRow], 0));
    End
    Else Begin
      val := StrToIntDef(StringGrid1.Cells[aCol, aRow], 0);
    End;
    StringGrid1.Canvas.Brush.Color := CCToColor(fCCColors, val);
    StringGrid1.Canvas.Font.Color := ReadableTextColor(StringGrid1.Canvas.Brush.Color);
  End;
End;

Procedure TForm6.ClearGrid(Const Project: TProject);
Begin
  fProject := Project;
  fCCColors := Project.CCColors;
  StringGrid1.RowCount := 1;
End;

Procedure TForm6.Finish;
Begin
  If StringGrid1.SortColumn = -1 Then Begin
    SortGrid(StringGrid1, IndexFilename, soAscending);
  End
  Else Begin
    SortGrid(StringGrid1, StringGrid1.SortColumn, StringGrid1.SortOrder);
  End;
  StringGrid1.AutoSizeColumns;
  If StringGrid1.RowCount > 1 Then StringGrid1.Row := 1;
  PaintBox1.Invalidate;
End;

Procedure TForm6.AddDataset(Filename: String; Const AData: TFileInfo;
  MethodCount: integer; AvgCC: Single; MaxCC: Integer);
Var
  i: Integer;
Begin
  StringGrid1.RowCount := StringGrid1.RowCount + 1;
  i := StringGrid1.RowCount - 1;
  StringGrid1.Cells[IndexFilename, i] := Filename;
  StringGrid1.Cells[IndexCodeLines, i] := inttostr(AData.NumberOfCodeLines);
  StringGrid1.Cells[IndesTotalLines, i] := inttostr(AData.NumberOfTotalLines);
  StringGrid1.Cells[IndexClassesCount, i] := inttostr(length(AData.aClasses));
  StringGrid1.Cells[IndexMethodsCount, i] := inttostr(MethodCount);
  StringGrid1.Cells[IndexAveraceCC, i] := format('%0.1f', [AvgCC]);
  StringGrid1.Cells[IndexMaxCC, i] := inttostr(MaxCC);
End;

End.

