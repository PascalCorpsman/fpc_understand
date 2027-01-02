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
Unit Unit16;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  Spin, ureport;

Type

  { TForm16 }

  TForm16 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    CheckBox1: TCheckBox;
    ComboBox1: TComboBox;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    RadioGroup1: TRadioGroup;
    RadioGroup2: TRadioGroup;
    SaveDialog1: TSaveDialog;
    SpinEdit1: TSpinEdit;
    Procedure Button1Click(Sender: TObject);
    Procedure CheckBox1Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private
    fData: TReportData;
    Function PosterSettings: TPosterSettings;
  public
    Procedure Execute(Const aData: TReportData);
  End;

Var
  Form16: TForm16;

Implementation

{$R *.lfm}

Uses LCLIntf, LazFileUtils;

{ TForm16 }

Procedure TForm16.FormCreate(Sender: TObject);
Begin
  caption := 'Create report';
  ComboBox1.ItemIndex := 0;
  RadioGroup1.ItemIndex := 0;
  RadioGroup2.ItemIndex := 0;
End;

Procedure TForm16.Execute(Const aData: TReportData);
Begin
  fData := aData;
  CheckBox1.Enabled := assigned(fData.Graph);
  CheckBox1Change(Nil);
  ShowModal;
End;

Function TForm16.PosterSettings: TPosterSettings;
Begin
  result.A3 := ComboBox1.ItemIndex = 1;
  result.Zoom := SpinEdit1.Value;
End;

Procedure TForm16.CheckBox1Change(Sender: TObject);
Var
  Layout: TPosterLayout;
Begin
  ComboBox1.Enabled := CheckBox1.Checked And CheckBox1.Enabled;
  SpinEdit1.Enabled := ComboBox1.Enabled;
  If Not assigned(fData.Graph) Then exit;
  Layout := CalcPosterLayout(fData.Graph, PosterSettings);
  If Layout.Columns * Layout.Rows = 1 Then Label3.Caption := '1 sheet'
  Else Label3.Caption := format('%d x %d = %d sheets', [Layout.Columns, Layout.Rows, Layout.Columns * Layout.Rows]);
End;

Procedure TForm16.Button1Click(Sender: TObject);
Var
  aPoster: String;
  Layout: TPosterLayout;
Begin
  If ComboBox1.Enabled Then Begin
    Layout := CalcPosterLayout(fData.Graph, PosterSettings);
    If Layout.Columns * Layout.Rows > 100 Then Begin
      If MessageDlg('Poster', format('The poster needs %d sheets, continue?', [Layout.Columns * Layout.Rows]), mtConfirmation, [mbYes, mbNo], 0) <> mrYes Then exit;
    End;
  End;
  If RadioGroup1.ItemIndex = 1 Then Begin
    SaveDialog1.Filter := 'Markdown|*.md';
    SaveDialog1.DefaultExt := '.md';
  End
  Else Begin
    SaveDialog1.Filter := 'PDF|*.pdf';
    SaveDialog1.DefaultExt := '.pdf';
  End;
  SaveDialog1.FileName := fData.Project.Name + ' report' + SaveDialog1.DefaultExt;
  If Not SaveDialog1.Execute Then exit;
  aPoster := ExtractFileNameWithoutExt(SaveDialog1.FileName) + ' poster.pdf';
  If ComboBox1.Enabled And FileExists(aPoster) Then Begin // Danach hat der Dialog nicht gefragt
    If MessageDlg('Overwrite', 'Replace the existing file?' + LineEnding + aPoster, mtConfirmation, [mbYes, mbNo], 0) <> mrYes Then exit;
  End;
  Screen.Cursor := crHourGlass;
  Try
    Try
      CreateReport(SaveDialog1.FileName, fData, RadioGroup2.ItemIndex = 0);
      If ComboBox1.Enabled Then CreatePoster(aPoster, fData.Graph, fData.Project.Name, fData.ProgramVersion, PosterSettings);
    Finally
      Screen.Cursor := crDefault;
    End;
  Except
    On av: Exception Do Begin
      showmessage('Could not create the report: ' + av.Message);
      exit;
    End;
  End;
  If MessageDlg('Report', 'The report was created:' + LineEnding + SaveDialog1.FileName + LineEnding + LineEnding + 'Do you want to open it?', mtConfirmation, [mbYes, mbNo], 0) = mrYes Then Begin
    OpenDocument(SaveDialog1.FileName);
  End;
  ModalResult := mrOK;
End;

End.

