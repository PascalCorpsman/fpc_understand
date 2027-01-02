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
Unit Unit4;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  Grids, Menus, ufpc_understand;

Type

  TStatisticLine = Record
    Level: Integer; // Stufe der Complexity für die Einfärbung, -1 = keine
    Filename: String; // Was beim Doppelklick geöffnet werden soll, '' = nichts
    Line: Integer;
  End;

  { TForm4 }

  TForm4 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    MenuItem1: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure StringGrid1DblClick(Sender: TObject);
    Procedure StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
      aState: TGridDrawState);
  private
    fColors: TCCColors;
    fProject: TProject;
    fLines: Array Of TStatisticLine; // Index = Zeile in StringGrid1
    Procedure AddLine(aName, aValue, aInfo: String; aLevel: Integer = -1);
    Procedure AddMethod(aName, aMethod, aFilename: String; aCC, aLine: Integer);
  public
    Function CountFiles(aList: TProjectFilesInfo; Project: TProject): Boolean;
  End;

Var
  Form4: TForm4;

Implementation

{$R *.lfm}

Uses unit6, ufpcparser, Math
  , Unit13 // Code Window
  , ugraphview
  , uformtools
  ;

{ TForm4 }

Procedure TForm4.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm4.Button2Click(Sender: TObject);
Begin
  // Details
  ShowToolWindow(form6);
End;

Procedure TForm4.FormCreate(Sender: TObject);
Begin
  caption := 'Code statistics';
End;

Procedure TForm4.MenuItem1Click(Sender: TObject);
Begin
  // Copy to clipboard
  StringGrid1.CopyToClipboard();
End;

Procedure TForm4.StringGrid1DblClick(Sender: TObject);
Begin
  // Open Code
  If (StringGrid1.Row >= 0) And (StringGrid1.Row <= high(fLines)) Then Begin
    If fLines[StringGrid1.Row].Filename <> '' Then Begin
      form13.OpenFile(fProject, fLines[StringGrid1.Row].Filename, fLines[StringGrid1.Row].Line);
    End;
  End;
End;

Procedure TForm4.StringGrid1PrepareCanvas(Sender: TObject; aCol, aRow: Integer;
  aState: TGridDrawState);
Begin
  If gdSelected In aState Then exit;
  If (aCol = 1) And (aRow <= high(fLines)) Then Begin
    If fLines[aRow].Level <> -1 Then Begin
      StringGrid1.Canvas.Brush.Color := CCLevelToColor(fColors, fLines[aRow].Level);
      StringGrid1.Canvas.Font.Color := ReadableTextColor(StringGrid1.Canvas.Brush.Color);
    End;
  End;
End;

Procedure TForm4.AddLine(aName, aValue, aInfo: String; aLevel: Integer);
Var
  i: Integer;
Begin
  i := length(fLines);
  setlength(fLines, i + 1);
  fLines[i].Level := aLevel;
  fLines[i].Filename := '';
  fLines[i].Line := -1;
  StringGrid1.RowCount := i + 1;
  StringGrid1.Cells[0, i] := aName;
  StringGrid1.Cells[1, i] := aValue;
  StringGrid1.Cells[2, i] := aInfo;
End;

Procedure TForm4.AddMethod(aName, aMethod, aFilename: String; aCC,
  aLine: Integer);
Begin
  AddLine(aName, inttostr(aCC), aMethod + ' (' + aFilename + ')', CCToLevel(fColors, aCC));
  fLines[high(fLines)].Filename := aFilename;
  fLines[high(fLines)].Line := aLine;
End;

Function TForm4.CountFiles(aList: TProjectFilesInfo; Project: TProject
  ): Boolean;

  Function Percent(Value, Total: Integer): String;
  Begin
    result := format('%0.1f%%', [100 * Value / max(1, Total)]);
  End;

Var
  minCCLine, maxCCLine: Integer;
  Levels: Array[0..3] Of Integer;
  j, minCC, i, MethodeCount, CCSum, maxCC: Integer;
  minCCName, maxCCName, minCCFileName, maxCCFileName: String;
  ClassCount: Integer;
  FileCount: integer;
  NumberOfCodeLines, NumberofCommentLines, TotalLines, EmptyLines: integer;
  lmaxCC, lCCSum: Integer;
Begin
  fProject := Project;
  result := false;
  If high(aList) = -1 Then exit;
  fColors := Project.CCColors;
  MethodeCount := 0;
  CCSum := 0;
  minCC := high(Integer);
  maxCC := 0;
  minCCName := '';
  maxCCName := '';
  minCCFileName := '';
  maxCCFileName := '';
  minCCLine := -1;
  maxCCLine := -1;
  For i := 0 To high(Levels) Do Levels[i] := 0;
  ClassCount := 0;
  FileCount := 0;
  NumberOfCodeLines := 0;
  NumberofCommentLines := 0;
  TotalLines := 0;
  EmptyLines := 0;
  form6.ClearGrid(Project);
  For i := 0 To high(aList) Do Begin
    ClassCount := ClassCount + length(alist[i].FileInfo.aClasses);
    NumberOfCodeLines := NumberOfCodeLines + alist[i].FileInfo.NumberOfCodeLines;
    NumberofCommentLines := NumberofCommentLines + alist[i].FileInfo.NumberofCommentLines;
    TotalLines := TotalLines + alist[i].FileInfo.NumberOfTotalLines;
    EmptyLines := EmptyLines + alist[i].FileInfo.NumberOfEmptyLines;
    inc(FileCount);
    MethodeCount := MethodeCount + length(alist[i].Methods);
    lmaxCC := 0;
    lCCSum := 0;
    For j := 0 To high(alist[i].Methods) Do Begin
      CCSum := CCSum + alist[i].Methods[j].CC;
      lCCSum := lCCSum + alist[i].Methods[j].CC;
      lmaxCC := max(lmaxCC, alist[i].Methods[j].CC);
      inc(Levels[CCToLevel(fColors, alist[i].Methods[j].CC)]);
      If alist[i].Methods[j].CC < minCC Then Begin
        minCC := alist[i].Methods[j].CC;
        minCCFileName := alist[i].Filename;
        minCCLine := alist[i].Methods[j].BeginLineInFile;
        If alist[i].Methods[j].ClassName <> '' Then Begin
          minCCName := alist[i].Methods[j].ClassName + '.' + alist[i].Methods[j].Name;
        End
        Else Begin
          minCCName := alist[i].Methods[j].Name;
        End;
      End;
      If alist[i].Methods[j].CC > maxCC Then Begin
        maxCC := alist[i].Methods[j].CC;
        maxCCFileName := alist[i].Filename;
        maxCCLine := alist[i].Methods[j].BeginLineInFile;
        If alist[i].Methods[j].ClassName <> '' Then Begin
          maxCCName := alist[i].Methods[j].ClassName + '.' + alist[i].Methods[j].Name;
        End
        Else Begin
          maxCCName := alist[i].Methods[j].Name;
        End;
      End;
    End;
    // Fürs Detail
    Form6.AddDataset(alist[i].FileName, alist[i].FileInfo, length(alist[i].Methods), lCCSum / max(1, length(alist[i].Methods)), lmaxCC);
  End;
  form6.Finish;
  fLines := Nil;
  AddLine('Units', inttostr(FileCount), '');
  AddLine('Classes and interfaces', inttostr(ClassCount), '');
  AddLine('Methods', inttostr(MethodeCount), '');
  AddLine('', '', '');
  AddLine('Code lines', inttostr(NumberOfCodeLines), Percent(NumberOfCodeLines, TotalLines));
  AddLine('Comment lines', inttostr(NumberofCommentLines), Percent(NumberofCommentLines, TotalLines));
  AddLine('Empty lines', inttostr(EmptyLines), Percent(EmptyLines, TotalLines));
  AddLine('Total lines', inttostr(TotalLines), 'code and comment can share a line');
  // CC Informationen
  If MethodeCount > 0 Then Begin
    AddLine('', '', '');
    AddLine('Average complexity (CC)', format('%0.1f', [CCSum / MethodeCount]), 'cyclomatic complexity by McCabe', CCToLevel(fColors, ceil(CCSum / MethodeCount)));
    AddMethod('Highest complexity', maxCCName, maxCCFileName, maxCC, maxCCLine);
    AddMethod('Lowest complexity', minCCName, minCCFileName, minCC, minCCLine);
    AddLine('Sum of all complexities', inttostr(CCSum), '');
    AddLine('', '', '');
    For i := 0 To high(Levels) Do Begin
      AddLine('Methods with CC ' + CCLevelToString(fColors, i), inttostr(Levels[i]), Percent(Levels[i], MethodeCount), i);
    End;
  End;
  StringGrid1.AutoSizeColumns;
  StringGrid1.Row := 0;
  result := true;
End;

End.

