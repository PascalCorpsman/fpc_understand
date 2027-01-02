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
Unit Unit2;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ComCtrls, StdCtrls,
  CheckLst, ExtCtrls, ufpc_understand, uprojectscan;

Type

  { TForm2 }

  TForm2 = Class(TForm)
    Button1: TButton;
    Button10: TButton;
    Button11: TButton;
    Button12: TButton;
    Button13: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    Button8: TButton;
    Button9: TButton;
    CheckBox1: TCheckBox;
    CheckListBox1: TCheckListBox;
    ColorDialog1: TColorDialog;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Edit5: TEdit;
    Edit6: TEdit;
    Edit7: TEdit;
    Edit8: TEdit;
    Edit9: TEdit;
    Edit10: TEdit;
    Edit11: TEdit;
    Edit12: TEdit;
    Edit13: TEdit;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    Label13: TLabel;
    Label14: TLabel;
    Label15: TLabel;
    Label16: TLabel;
    Label17: TLabel;
    Label18: TLabel;
    Label19: TLabel;
    Label20: TLabel;
    Label21: TLabel;
    Label22: TLabel;
    Label23: TLabel;
    Label24: TLabel;
    Label25: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    ListBox1: TListBox;
    OpenDialog1: TOpenDialog;
    OpenDialog2: TOpenDialog;
    PageControl1: TPageControl;
    SelectDirectoryDialog1: TSelectDirectoryDialog;
    Shape1: TShape;
    Shape2: TShape;
    Shape3: TShape;
    Shape4: TShape;
    TabSheet1: TTabSheet;
    TabSheet2: TTabSheet;
    TabSheet3: TTabSheet;
    TabSheet4: TTabSheet;
    Procedure Button10Click(Sender: TObject);
    Procedure Button11Click(Sender: TObject);
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure Button8Click(Sender: TObject);
    Procedure Button9Click(Sender: TObject);
    Procedure CheckBox1Change(Sender: TObject);
    Procedure CheckListBox1ClickCheck(Sender: TObject);
    Procedure Edit4Change(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure Shape1ChangeBounds(Sender: TObject);
    Procedure ShapeClick(Sender: TObject);
  private
    fProject: TProject;
    fList: TFileList; // Dateiliste des Projekts "Absolute" Dateinamen
    fpathList: TPathList;
    fFolderScan: TFolderScan; // Der Inhalt des Projektordners, Nil so lange dieser nicht gebraucht wird
    fDisabled: TFileList; // Alle abgeschalteten Dateien aus .lpi und Projektordner, auch wenn diese gerade nicht in fList stehen
    Function UpdateFolderScan(): Boolean; // Durchsucht den Projektordner, wenn das gewünscht und noch nicht passiert ist, False = Abbruch durch den User
    Procedure SetScanFolder(aValue: Boolean); // Ohne CheckBox1Change
    Procedure UpdateDisabled(); // Übernimmt fList in fDisabled
    Procedure UpdateFileList();
    Procedure UpadeteSearchPathList();
    Procedure AddSearchPathToProject(Const Searchpath: String);
  public
    Function LoadProjectToLCL(Const aProject: TProject): Boolean; // False, wenn der User abgebrochen hat
    Procedure GetProjectFromLCL(Const aProject: TProject);
  End;

Var
  Form2: TForm2;

Implementation

{$R *.lfm}

Uses LCLVersion
  , LCLType, LazFileUtils
  , uDOMXML
  , Unit7 // Project File Edit dialog
  , Unit12 // Question Dialog "Add search paths"
  , Unit14 // Progress
  ;

{ TForm2 }

Procedure TForm2.FormCreate(Sender: TObject);
Begin
{$IFDEF Windows}
  PageControl1.TabPosition := tpTop;
{$ENDIF}
  Caption := 'Project settings';
  Constraints.MinHeight := 480;
  Constraints.MinWidth := Width;
  Shape1.OnClick := @ShapeClick;
  Shape2.OnClick := @ShapeClick;
  Shape3.OnClick := @ShapeClick;
  Shape4.OnClick := @ShapeClick;
End;

Procedure TForm2.FormDestroy(Sender: TObject);
Begin
  FreeAndNil(fFolderScan);
End;

Function TForm2.UpdateFolderScan: Boolean;
Var
  Scan: TFolderScan;
Begin
  result := true;
  If (Not CheckBox1.Checked) Or (Label6.Caption = '') Then Begin // Ohne Ordner wird das nachgeholt, sobald es einen gibt
    FreeAndNil(fFolderScan);
    exit;
  End;
  If assigned(fFolderScan) And (fFolderScan.RootFolder = IncludeTrailingPathDelimiter(Label6.Caption)) Then exit;
  Scan := TFolderScan.Create(Label6.Caption);
  result := Form14.Run(Scan);
  If result Then Begin
    FreeAndNil(fFolderScan);
    fFolderScan := Scan;
  End
  Else Begin
    Scan.Free; // Der bisherige bleibt erhalten, der Aufrufer stellt den passenden Ordner wieder her
  End;
End;

Procedure TForm2.SetScanFolder(aValue: Boolean);
Begin
  CheckBox1.OnChange := Nil;
  CheckBox1.Checked := aValue;
  CheckBox1.OnChange := @CheckBox1Change;
End;

Procedure TForm2.CheckBox1Change(Sender: TObject);
Begin
  // Use all files of the root folder
  If Not UpdateFolderScan() Then SetScanFolder(false);
  UpdateFileList();
  UpadeteSearchPathList();
End;

Procedure TForm2.UpdateDisabled;
Var
  i, j, k: Integer;
Begin
  For i := 0 To high(fList) Do Begin
    If Not (fList[i].FromLPI Or fList[i].FromFolder) Then Continue;
    j := 0;
    While (j <= high(fDisabled)) And (CompareFilenames(ResolveDots(fDisabled[j].FileName), ResolveDots(fList[i].FileName)) <> 0) Do inc(j);
    If fList[i].Enabled Then Begin
      If j > high(fDisabled) Then Continue;
      For k := j To high(fDisabled) - 1 Do fDisabled[k] := fDisabled[k + 1];
      setlength(fDisabled, high(fDisabled));
    End
    Else Begin
      If j > high(fDisabled) Then setlength(fDisabled, j + 1);
      fDisabled[j] := fList[i];
    End;
  End;
End;

Procedure TForm2.Button5Click(Sender: TObject);
Var
  lpiFile, OldRoot, OldLPI: String;
Begin
  // Select Root Folder
  SelectDirectoryDialog1.InitialDir := Label6.Caption;
  If SelectDirectoryDialog1.Execute Then Begin
    OldRoot := Label6.Caption;
    OldLPI := Label2.Caption;
    lpiFile := ConcatRelativePath(Label6.Caption, Label2.Caption);
    label6.Caption := ExcludeTrailingPathDelimiter(SelectDirectoryDialog1.FileName);
    // Das .lpi File ist relativ zum Root Folder gespeichert
    If label2.Caption <> '' Then label2.Caption := ExtractRelativePath(IncludeTrailingPathDelimiter(Label6.Caption), lpiFile);
    If Not UpdateFolderScan() Then Begin
      Label6.Caption := OldRoot;
      Label2.Caption := OldLPI;
      exit;
    End;
    UpdateFileList();
    UpadeteSearchPathList();
  End;
End;

Procedure TForm2.Button6Click(Sender: TObject);
Begin
  label2.Caption := '';
  UpdateFileList();
  UpadeteSearchPathList();
End;

Procedure TForm2.Button7Click(Sender: TObject);
Var
  lpiFile: String;
Begin
  // Edit .lpi File
  lpiFile := ConcatRelativePath(Label6.Caption, Label2.Caption);
  //  -> Hinzufügen / Entfernen von Dateien, Kompatibel zum .lpi Dateiformat
  If FileExists(lpiFile) Then Begin
    form7.LoadLPIFile(lpiFile);
    form7.ShowModal;
    UpdateFileList();
    UpadeteSearchPathList();
  End
  Else Begin
    ShowMessage('Error, could not locate: ' + lpiFile);
  End;
End;

Procedure TForm2.AddSearchPathToProject(Const Searchpath: String);
Var
  i: Integer;
  p, lpiFile, val, PDelim: String;
  DOMLPIFile: TDOMXML;
  CompilerOptions, SearchPaths, OtherUnitFiles: TDomNode;
Begin
  For i := 0 To high(fpathList) Do Begin
    If IncludeTrailingPathDelimiter(fpathList[i].Path) = IncludeTrailingPathDelimiter(Searchpath) Then Begin
      showmessage('Error, path: "' + IncludeTrailingPathDelimiter(Searchpath) + '" already in list.');
      exit;
    End;
  End;
  lpiFile := ConcatRelativePath(Label6.Caption, Label2.Caption);
  form12.Label2.caption := ExtractRelativePath(IncludeTrailingPathDelimiter(label6.Caption), IncludeTrailingPathDelimiter(Searchpath));
  If FileExists(LPIFile) Then Begin
    form12.ModalResult := mrNone;
    form12.RadioButton1.Checked := true; // Default ab ins LPI
    Form12.ShowModal;
  End
  Else Begin
    Form12.ModalResult := mrOK;
    form12.RadioButton1.Checked := false; // es gibt kein LPI -> Also ins Projekt
  End;
  If Form12.ModalResult = mrOK Then Begin
    If form12.RadioButton1.Checked Then Begin
      // Add to LPI Suchpfaden
      DOMLPIFile := TDOMXML.Create;
      DOMLPIFile.LoadFromFile(lpiFile);
      PDelim := GetPathDelimFromLPIFile(DOMLPIFile);
      // Im .lpi File sind alle Pfade relativ zum .lpi File
      p := ExcludeTrailingPathDelimiter(ExtractRelativePath(ExtractFilePath(lpiFile), IncludeTrailingPathDelimiter(Searchpath)));
      If PathDelim <> PDelim Then Begin
        p := StringReplace(p, PathDelim, PDelim, [rfReplaceAll]);
      End;
      SearchPaths := DOMLPIFile.DocumentElement.FindPath('CONFIG.CompilerOptions.SearchPaths');
      If Not assigned(SearchPaths) Then Begin // Ein Projekt mit nur Standardeinstellungen hat diese Knoten nicht
        CompilerOptions := DOMLPIFile.DocumentElement.FindPath('CONFIG.CompilerOptions');
        If Not assigned(CompilerOptions) Then Begin
          CompilerOptions := DOMLPIFile.DocumentElement.FindPath('CONFIG').AddChild('CompilerOptions', '');
        End;
        SearchPaths := CompilerOptions.AddChild('SearchPaths', '');
      End;
      OtherUnitFiles := SearchPaths.FindPath('OtherUnitFiles');
      If assigned(OtherUnitFiles) Then Begin
        val := OtherUnitFiles.AttributeValue['Value'];
        val := val + ';' + p;
        OtherUnitFiles.AttributeValue['Value'] := val;
      End
      Else Begin
        OtherUnitFiles := SearchPaths.AddChild('OtherUnitFiles', '');
        OtherUnitFiles.AddAttribute('Value', p);
      End;
      SaveLPIFile(DOMLPIFile, lpiFile);
      DOMLPIFile.Free;
    End
    Else Begin
      // Add to FPU-Projekt Suchpfaden
      setlength(fpathList, length(fpathList) + 1);
      fpathList[high(fpathList)].FromLPI := false;
      fpathList[high(fpathList)].Path := IncludeTrailingPathDelimiter(Searchpath);
    End;
  End;
  UpadeteSearchPathList;
End;

Procedure TForm2.Button8Click(Sender: TObject);
Begin
  // Add search path
  SelectDirectoryDialog1.InitialDir := Label6.Caption;
  If SelectDirectoryDialog1.Execute Then Begin
    AddSearchPathToProject(SelectDirectoryDialog1.FileName);
  End;
End;

Procedure TForm2.Button9Click(Sender: TObject);
Var
  j, i: Integer;
  domLPIFile: TDOMXML;
  p, lpiFile, fp, s: String;
  found: Boolean;
  units, unitfile, fn, OtherUnitFiles: TDomNode;
  spa: TStringArray;
Begin
  // Remove search path
  If ListBox1.ItemIndex = -1 Then Begin
    showmessage('Please select the search path to remove first.');
    exit;
  End;
  If fpathList[ListBox1.ItemIndex].FromFolder Then Begin
    showmessage('This folder is used because "' + CheckBox1.Caption + '" is checked, it can not be removed.');
    exit;
  End;
  p := ExcludeTrailingPathDelimiter(ListBox1.Items[ListBox1.ItemIndex]);
  If fpathList[ListBox1.ItemIndex].FromLPI Then Begin
    lpiFile := ConcatRelativePath(Label6.Caption, Label2.Caption);
    DOMLPIFile := TDOMXML.Create;
    DOMLPIFile.LoadFromFile(lpiFile);
    // So umrechnen, wie es im .lpi File steht
    p := ExcludeTrailingPathDelimiter(ExtractRelativePath(ExtractFilePath(lpiFile), IncludeTrailingPathDelimiter(fpathList[ListBox1.ItemIndex].Path)));
    p := StringReplace(p, PathDelim, GetPathDelimFromLPIFile(domLPIFile), [rfReplaceAll]);
    found := false;
    units := DOMLPIFile.DocumentElement.FindPath('CONFIG.ProjectOptions.units');
    unitfile := Nil;
    If assigned(units) Then unitfile := units.FirstChild;
    While assigned(unitfile) Do Begin
      fn := unitfile.FindNode('Filename');
      fp := '';
      If assigned(fn) Then fp := ExcludeTrailingPathDelimiter(ExtractFilePath(fn.AttributeValue['Value']));
      unitfile := units.NextSibling;
      If p = fp Then Begin
        found := true;
        unitfile := Nil;
      End;
    End;
    If found Then Begin
      If id_no = Application.MessageBox(pchar('Searchpath "' + p + '" is in use, remove anyway?'), 'Question', MB_ICONQUESTION Or MB_YESNO) Then Begin
        domLPIFile.Free;
        exit;
      End;
    End;
    OtherUnitFiles := DOMLPIFile.DocumentElement.FindPath('CONFIG.CompilerOptions.SearchPaths.OtherUnitFiles');
    If Not assigned(OtherUnitFiles) Then Begin
      domLPIFile.Free;
      exit;
    End;
    spa := OtherUnitFiles.AttributeValue['Value'].Split(';');
    For i := 0 To high(spa) Do Begin
      If spa[i] = p Then Begin
        For j := i To high(spa) - 1 Do Begin
          spa[j] := spa[j + 1];
        End;
        setlength(spa, high(spa));
        break;
      End;
    End;
    s := '';
    For i := 0 To high(spa) Do Begin
      If s <> '' Then s := s + ';';
      s := s + spa[i];
    End;
    If s <> '' Then Begin
      OtherUnitFiles.AttributeValue['Value'] := s;
    End
    Else Begin
      OtherUnitFiles.Free;
    End;
    SaveLPIFile(DOMLPIFile, lpiFile);
    DOMLPIFile.Free;
  End
  Else Begin
    found := false;
    For i := 0 To CheckListBox1.Items.Count - 1 Do Begin
      If CheckListBox1.Checked[i] Then Begin
        If pos(p, CheckListBox1.Items[i]) <> 0 Then Begin
          found := true;
          break;
        End;
      End;
    End;
    If found Then Begin
      If id_no = Application.MessageBox(pchar('Searchpath "' + p + '" is in use, remove anyway?'), 'Question', MB_ICONQUESTION Or MB_YESNO) Then Begin
        exit;
      End;
    End;
    For j := ListBox1.ItemIndex To high(fpathList) - 1 Do Begin
      fpathList[j] := fpathList[j + 1];
    End;
    SetLength(fpathList, high(fpathList));
  End;
  UpadeteSearchPathList;
End;

Procedure TForm2.CheckListBox1ClickCheck(Sender: TObject);
Var
  i: Integer;
Begin
  // Sonst geht die Auswahl beim nächsten UpdateFileList wieder verloren
  For i := 0 To high(fList) Do Begin
    fList[i].Enabled := CheckListBox1.Checked[i];
  End;
End;

Procedure TForm2.Button11Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Check all / Uncheck all
  For i := 0 To high(fList) Do Begin
    fList[i].Enabled := (Sender = Button11) And FileExists(fList[i].FileName);
    CheckListBox1.Checked[i] := fList[i].Enabled;
  End;
End;

Procedure TForm2.Edit4Change(Sender: TObject);
Begin
  label18.Caption := Edit4.Text;
End;

Procedure TForm2.Button10Click(Sender: TObject);
Begin
  // Default values
  edit2.text := inttostr(Default_CCLevelGood);
  edit3.text := inttostr(Default_CCLevelModerate);
  edit4.text := inttostr(Default_CCLevelComplex);
  Shape1.Brush.Color := Default_CCLevelGoodColor;
  Shape2.Brush.Color := Default_CCLevelModerateColor;
  Shape3.Brush.Color := Default_CCLevelComplexColor;
  Shape4.Brush.Color := Default_CCLevelUnstableColor;
End;

Procedure TForm2.Button2Click(Sender: TObject);
Begin
  // Select .lpi File
  OpenDialog1.InitialDir := Label6.Caption;
  If OpenDialog1.Execute Then Begin
    If label6.caption = '' Then Begin
      label6.caption := ExcludeTrailingPathDelimiter(ExtractFilePath(OpenDialog1.FileName));
      label2.caption := ExtractFileName(OpenDialog1.FileName);
      If edit1.text = Default_ProjectName Then edit1.text := ExtractFileNameOnly(OpenDialog1.FileName);
    End
    Else Begin
      label2.caption := ExtractRelativePath(IncludeTrailingPathDelimiter(Label6.Caption), OpenDialog1.FileName);
      If label6.caption <> ExcludeTrailingPathDelimiter(ExtractFilePath(OpenDialog1.FileName)) Then Begin
        showmessage('Warning, setting the project root folder other than the .lpi folder can cause unwanted behavior.');
      End;
    End;
    If Not UpdateFolderScan() Then SetScanFolder(false);
    UpdateFileList();
    UpadeteSearchPathList();
  End;
End;

Procedure TForm2.Button3Click(Sender: TObject);
  Function IsFileInSearchPath(Const Filename: String): Boolean;
  Var
    fp: String;
    i: Integer;
  Begin
    fp := IncludeTrailingPathDelimiter(ExtractFilePath(Filename));
    // Im Projektordner und im Ordner des .lpi Files wird immer gesucht
    result := (fp = IncludeTrailingPathDelimiter(Label6.Caption)) Or
      ((Label2.Caption <> '') And (fp = ExtractFilePath(ConcatRelativePath(Label6.Caption, Label2.Caption))));
    For i := 0 To high(fpathList) Do Begin
      If fp = IncludeTrailingPathDelimiter(fpathList[i].Path) Then Begin
        result := true;
        exit;
      End;
    End;
  End;

  Function FileInList(Const Filename: String): integer; // -1 = nicht enthalten
  Var
    i: Integer;
  Begin
    result := -1;
    For i := 0 To high(fList) Do Begin
      If CompareFilenames(fList[i].FileName, Filename) = 0 Then Begin
        result := i;
        exit;
      End;
    End;
  End;

Var
  i, j: Integer;
Begin
  OpenDialog2.InitialDir := Label6.Caption;
  If OpenDialog2.Execute Then Begin
    // Ohne Projektordner könnten die Dateinamen nicht relativ gespeichert werden
    If Label6.Caption = '' Then Label6.Caption := ExcludeTrailingPathDelimiter(ExtractFilePath(OpenDialog2.FileName));
    If Not UpdateFolderScan() Then SetScanFolder(false);
    For i := 0 To OpenDialog2.Files.Count - 1 Do Begin
      j := FileInList(OpenDialog2.Files[i]);
      If j <> -1 Then Begin
        fList[j].Enabled := true; // Jede Datei darf nur einmal ausgewertet werden
        Continue;
      End;
      setlength(fList, high(fList) + 2);
      fList[high(fList)].FileName := OpenDialog2.Files[i];
      fList[high(fList)].FromLPI := false;
      fList[high(fList)].Enabled := true;
      If Not IsFileInSearchPath(OpenDialog2.Files[i]) Then Begin
        AddSearchPathToProject(ExtractFilePath(OpenDialog2.Files[i]));
      End;
    End;
    UpdateFileList();
    UpadeteSearchPathList();
  End;
End;

Procedure TForm2.Button4Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Remove file
  If CheckListBox1.ItemIndex = -1 Then Begin
    showmessage('Please select the file to remove first.');
    exit;
  End;
  (*
   * Ist die Datei aus dem .lpi File oder dem Projektordner -> Warnung kann nur deaktiviert werden
   * sonst raus damit
   *)
  If assigned(fFolderScan) And (fFolderScan.Files.IndexOf(fList[CheckListBox1.ItemIndex].FileName) <> -1) Then Begin
    // Auch eine von Hand hinzugefügte Datei würde dort gleich wieder gefunden
    fList[CheckListBox1.ItemIndex].FromFolder := Not fList[CheckListBox1.ItemIndex].FromLPI;
    showmessage('The selected file is part of the project root folder, it can only be disabled.');
    CheckListBox1.Checked[CheckListBox1.ItemIndex] := false;
    fList[CheckListBox1.ItemIndex].Enabled := false;
    exit;
  End;
  If fList[CheckListBox1.ItemIndex].FromLPI Then Begin
    showmessage('The selected file is loaded through the .lpi file, it can only be disabled.' + LineEnding +
      'To remove the file from the .lpi file use the "' + Button7.Caption + '" button.');
    CheckListBox1.Checked[CheckListBox1.ItemIndex] := false;
    fList[CheckListBox1.ItemIndex].Enabled := false;
  End
  Else Begin
    // Eine Händisch hinzu gefügte Datei kann einfach gelöscht werden
    For i := CheckListBox1.ItemIndex To CheckListBox1.Count - 2 Do Begin
      fList[i] := fList[i + 1];
    End;
    setlength(fList, high(fList));
    CheckListBox1.Items.Delete(CheckListBox1.ItemIndex);
  End;
End;

Procedure TForm2.Button1Click(Sender: TObject);
Var
  Good, Moderate, Complex: Integer;
Begin
  // OK
  Good := strtointdef(Edit2.Text, Default_CCLevelGood);
  Moderate := strtointdef(Edit3.Text, Default_CCLevelModerate);
  Complex := strtointdef(Edit4.Text, Default_CCLevelComplex);
  If (Good >= Moderate) Or (Moderate >= Complex) Then Begin
    PageControl1.ActivePage := TabSheet1;
    showmessage('Each limit of the cyclomatic complexity has to be greater than the one above.');
    If Good >= Moderate Then Edit3.SetFocus
    Else Edit4.SetFocus;
    exit;
  End;
  ModalResult := mrOK;
End;

Procedure TForm2.ShapeClick(Sender: TObject);
Begin
  ColorDialog1.Color := TShape(sender).Brush.Color;
  If ColorDialog1.Execute Then Begin
    TShape(sender).Brush.Color := ColorDialog1.Color;
  End;
End;

Procedure TForm2.Shape1ChangeBounds(Sender: TObject);
Begin
  // Nichts, das ist nur dass man schneller zum "Klick" kommt und der steht direct drüber ;)
End;

Procedure TForm2.UpdateFileList;
Var
  i, j: Integer;
  s: String;
Begin
  UpdateDisabled();
  // GetFileList kennt nur was es gerade gibt, das Abgeschaltete soll aber auch das Aus- und wieder Einschalten einer Quelle überleben
  i := length(fList);
  setlength(fList, i + length(fDisabled));
  For j := 0 To high(fDisabled) Do fList[i + j] := fDisabled[j];
  If assigned(fFolderScan) Then Begin
    fList := GetFileList(Label6.Caption, label2.Caption, fList, fFolderScan.Files);
  End
  Else Begin
    fList := GetFileList(Label6.Caption, label2.Caption, fList, Nil);
  End;
  CheckListBox1.items.BeginUpdate;
  CheckListBox1.Clear;
  For i := 0 To high(fList) Do Begin
    s := ExtractRelativePath(IncludeTrailingPathDelimiter(Label6.Caption), fList[i].FileName);
    If (Not fList[i].FromFolder) And (Not FileExists(fList[i].FileName)) Then s := s + ' (file not found)';
    CheckListBox1.Items.Add(s);
    CheckListBox1.Checked[i] := fList[i].Enabled;
  End;
  CheckListBox1.items.EndUpdate;
  // Lange Pfade passen nicht immer ganz ins Label
  Label6.Hint := Label6.Caption;
  Label2.Hint := Label2.Caption;
  Button6.Enabled := Label2.Caption <> '';
  Button7.Enabled := Label2.Caption <> '';
End;

Procedure TForm2.UpadeteSearchPathList;
Var
  i: Integer;
Begin
  If assigned(fFolderScan) Then Begin
    fpathList := GetSearchPathList(Label6.Caption, label2.Caption, fpathList, fFolderScan.Paths);
  End
  Else Begin
    fpathList := GetSearchPathList(Label6.Caption, label2.Caption, fpathList, Nil);
  End;
  ListBox1.Items.BeginUpdate;
  ListBox1.Clear;
  For i := 0 To high(fpathList) Do Begin
    ListBox1.Items.Add(ExcludeTrailingPathDelimiter(ExtractRelativePath(IncludeTrailingPathDelimiter(Label6.Caption), fpathList[i].Path)));
  End;
  ListBox1.Items.EndUpdate;
End;

Function TForm2.LoadProjectToLCL(Const aProject: TProject): Boolean;
Begin
  PageControl1.ActivePageIndex := 0; // Immer Reset auf die Generellen Einstellungen
  fProject := aProject;
  // General
  edit1.text := aProject.Name;
  Shape1.Brush.Color := aProject.CCColors.ColorGood;
  Shape2.Brush.Color := aProject.CCColors.ColorModerate;
  Shape3.Brush.Color := aProject.CCColors.ColorComplex;
  Shape4.Brush.Color := aProject.CCColors.ColorUnstable;
  edit2.text := inttostr(aProject.CCColors.LevelGood);
  edit3.text := inttostr(aProject.CCColors.LevelModerate);
  edit4.text := inttostr(aProject.CCColors.LevelComplex);
  // Files
  label6.Caption := ExcludeTrailingPathDelimiter(aProject.RootFolder);
  label2.Caption := aProject.LPISource;
  FreeAndNil(fFolderScan); // Seit dem letzten mal könnten Dateien dazu gekommen sein
  SetScanFolder(aProject.ScanFolder);
  result := UpdateFolderScan();
  If Not result Then exit;
  // Chart statistics
  edit5.Text := inttostr(aProject.ChartStatisticSettings.BoarderForLargestFunction);
  edit6.Text := inttostr(aProject.ChartStatisticSettings.BoarderForLargestFiles);
  edit7.Text := inttostr(aProject.ChartStatisticSettings.BoarderForMostComplexFunction);
  edit8.Text := inttostr(aProject.ChartStatisticSettings.BoarderForAverageMostComplexFiles);
  // Risks
  edit9.Text := inttostr(aProject.RiskSettings.MethodLines);
  edit10.Text := inttostr(aProject.RiskSettings.UnitLines);
  edit11.Text := inttostr(aProject.RiskSettings.UnitMethods);
  edit12.Text := inttostr(aProject.RiskSettings.UsedBy);
  edit13.Text := inttostr(aProject.RiskSettings.CommentPercent);

  // Relativ zu intern "Absolut"
  fDisabled := Nil;
  fList := RelativeFileListToAbsoluteFileList(fProject.RootFolder, fProject.Files);
  UpdateFileList();

  fpathList := RelativePathListToAbsolutePathList(fProject.RootFolder, fProject.SearchPaths);
  UpadeteSearchPathList();
End;

Procedure TForm2.GetProjectFromLCL(Const aProject: TProject);
Var
  i, j: Integer;
  c: TCCColors;
  found: Boolean;
  fn: String;
Begin
  // General
  aProject.Name := edit1.text;
  c.ColorGood := Shape1.Brush.Color;
  c.ColorModerate := Shape2.Brush.Color;
  c.ColorComplex := Shape3.Brush.Color;
  c.ColorUnstable := Shape4.Brush.Color;
  c.LevelGood := strtointdef(Edit2.Text, Default_CCLevelGood);
  c.LevelModerate := strtointdef(Edit3.Text, Default_CCLevelModerate);
  c.LevelComplex := strtointdef(Edit4.Text, Default_CCLevelComplex);
  aProject.CCColors := c;

  // Chart statistics
  aProject.ChartStatisticSettings.BoarderForMostComplexFunction := strtointdef(edit7.Text, Default_CCLevelGood);
  aProject.ChartStatisticSettings.BoarderForLargestFunction := strtointdef(edit5.Text, Default_BoarderForLargestFunction);
  aProject.ChartStatisticSettings.BoarderForLargestFiles := strtointdef(edit6.Text, Default_BoarderForLargestFiles);
  aProject.ChartStatisticSettings.BoarderForAverageMostComplexFiles := strtointdef(edit8.Text, Default_BoarderForAverageMostComplexFiles);

  // Risks
  aProject.RiskSettings.MethodLines := strtointdef(edit9.Text, Default_RiskMethodLines);
  aProject.RiskSettings.UnitLines := strtointdef(edit10.Text, Default_RiskUnitLines);
  aProject.RiskSettings.UnitMethods := strtointdef(edit11.Text, Default_RiskUnitMethods);
  aProject.RiskSettings.UsedBy := strtointdef(edit12.Text, Default_RiskUsedBy);
  aProject.RiskSettings.CommentPercent := strtointdef(edit13.Text, Default_RiskCommentPercent);

  // Files
  aProject.RootFolder := label6.Caption;
  aProject.LPISource := label2.Caption;
  aProject.ScanFolder := CheckBox1.Checked And (Label6.Caption <> '');
  For i := 0 To high(fList) Do Begin
    fList[i].Enabled := CheckListBox1.Checked[i];
  End;
  UpdateDisabled();
  For i := 0 To high(fList) Do Begin
    // Wieder zu Relativ zurück wandeln
    fList[i].FileName := ExtractRelativePath(aProject.RootFolder, fList[i].FileName);
  End;
  // Abgeschaltete Dateien die es gerade nicht gibt (z.B. anderer Branch) bleiben abgeschaltet
  For i := 0 To high(fDisabled) Do Begin
    If fDisabled[i].FromLPI And (aProject.LPISource = '') Then Continue;
    If fDisabled[i].FromFolder And (Not aProject.ScanFolder) Then Continue;
    fn := ExtractRelativePath(aProject.RootFolder, fDisabled[i].FileName);
    If fDisabled[i].FromFolder And ((pos('..' + PathDelim, fn) = 1) Or FilenameIsAbsolute(fn)) Then Continue; // Der Projektordner wurde gewechselt
    found := false;
    For j := 0 To high(fList) Do Begin
      If CompareFilenames(fList[j].FileName, fn) = 0 Then Begin
        found := true;
        break;
      End;
    End;
    If found Then Continue;
    setlength(fList, length(fList) + 1);
    fList[high(fList)] := fDisabled[i];
    fList[high(fList)].FileName := fn;
  End;
  aProject.Files := fList;

  // Suchpfade
  For i := 0 To high(fpathList) Do Begin
    fpathList[i].Path := ExcludeTrailingPathDelimiter(ExtractRelativePath(aProject.RootFolder, fpathList[i].Path));
  End;
  aProject.SearchPaths := fpathList;
End;

End.

