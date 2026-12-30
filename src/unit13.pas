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
Unit Unit13;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Menus,
  ExtCtrls, SynEdit, SynHighlighterPas, SynEditMarks, uCommentFrame,
  ufpc_understand;

Type

  { TForm13 }

  TForm13 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    ImageList1: TImageList;
    Label1: TLabel;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    SaveDialog3: TSaveDialog;
    ScrollBox1: TScrollBox;
    Splitter1: TSplitter;
    SynEdit1: TSynEdit;
    SynPasSyn1: TSynPasSyn;
    Procedure Button1Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure ScrollBox1Resize(Sender: TObject);
    Procedure SynEdit1Change(Sender: TObject);
    Procedure SynEdit1GutterClick(Sender: TObject; X, Y, Line: integer;
      mark: TSynEditMark);
  private
    fProject: TProject;
    frelativeFilename: String;
    fAbsoluteFilename: String;
    fFrameNameCounter: integer;
    fformShowOnce: Boolean;
    fLineBreak: String; // Die Art der Zeilenumbrüche der geladenen Datei
    fBOM: String; // Das BOM der geladenen Datei, '' wenn es keins gibt
    fLastLineBreak: Boolean; // True, wenn die geladene Datei mit einem Zeilenumbruch endet
    fSource: String; // Der Inhalt der Datei beim Laden bzw. letzten Speichern
    Function ReadSource(): String; // Der aktuelle Inhalt der Datei
    Procedure LoadSource;
    Function SaveSource(): Boolean; // False wenn der User abgebrochen hat
    Procedure LoadComments;
    Procedure UpdateTitle;
    Procedure GotoLine(aLine: Integer);
    Function StoreFile(): Boolean; // Speichern der Kommentare und ggf. der Datei, False wenn der User abgebrochen hat
    Procedure FocusComment(Data: PtrInt);
    Procedure SelectComment(Const aFrame: TCommentFrame);
    Procedure RepositionAllComments;
    Function AddLineMark(Line: Integer): TCommentFrame;
    Procedure RemoveComment(Data: PtrInt);
    Procedure OnRemoveCommentClick(Sender: TObject);
    Procedure OnSelectLineComment(Sender: TObject);
  public
    OnSaved: TNotifyEvent; // Der Quellcode wurde geändert
    Procedure OpenFile(Project: TProject; Const Filename: String; aLine: integer = -1);
    Procedure StoreComments; // Übernimmt die Kommentare der gerade offenen Datei in das Projekt
    Function CloseFile(): Boolean; // Schließt das Fenster, False wenn der User abgebrochen hat
  End;

Var
  Form13: TForm13;

Implementation

{$R *.lfm}

Uses LCLType, math, uformtools;

{ TForm13 }

Procedure TForm13.Button1Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm13.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If Not StoreFile() Then CanClose := false;
End;

Function TForm13.ReadSource(): String;
Var
  m: TMemoryStream;
Begin
  result := '';
  m := TMemoryStream.Create;
  Try
    m.LoadFromFile(fAbsoluteFilename);
    setlength(result, m.Size);
    If result <> '' Then m.Read(result[1], length(result));
  Finally
    m.free;
  End;
End;

Procedure TForm13.LoadSource;
Var
  s: String;
Begin
  s := ReadSource();
  fSource := s;
  fBOM := '';
  If pos(#$EF#$BB#$BF, s) = 1 Then Begin
    fBOM := #$EF#$BB#$BF;
    delete(s, 1, 3);
  End;
  fLineBreak := LineEnding;
  If pos(#13#10, s) <> 0 Then Begin
    fLineBreak := #13#10;
  End
  Else If pos(#10, s) <> 0 Then Begin
    fLineBreak := #10;
  End;
  fLastLineBreak := (s = '') Or (s[length(s)] In [#10, #13]);
  SynEdit1.Lines.Text := s;
  SynEdit1.Modified := false;
End;

Function TForm13.SaveSource(): Boolean;
Var
  m: TMemoryStream;
  s: String;
  i: Integer;
Begin
  result := false;
  // Das Fenster kann beliebig lange offen sein, so lange kann die Datei auch wo anders (z.B. in Lazarus) geändert worden sein
  If FileExists(fAbsoluteFilename) And (ReadSource() <> fSource) Then Begin
    If Application.MessageBox(pchar('"' + frelativeFilename + '" was changed by another program, do you want to overwrite these changes?'), 'Question', MB_ICONQUESTION Or MB_YESNO) <> ID_YES Then exit;
  End;
  // SynEdit1.Lines.SaveToFile würde die Zeilenumbrüche der Datei auf die des Betriebsystems ändern
  s := fBOM;
  For i := 0 To SynEdit1.Lines.Count - 1 Do Begin
    s := s + SynEdit1.Lines[i];
    If fLastLineBreak Or (i <> SynEdit1.Lines.Count - 1) Then s := s + fLineBreak;
  End;
  m := TMemoryStream.Create;
  Try
    If s <> '' Then m.Write(s[1], length(s));
    SaveStreamToFile(m, fAbsoluteFilename);
  Finally
    m.free;
  End;
  fSource := s;
  // Beim Editieren sind die Markierungen gewandert -> die Kommentare müssen mit
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    (ScrollBox1.Components[i] As TCommentFrame).Line := (ScrollBox1.Components[i] As TCommentFrame).Mark.Line;
    (ScrollBox1.Components[i] As TCommentFrame).UpdateCaption;
  End;
  SynEdit1.Modified := false;
  UpdateTitle;
  If assigned(OnSaved) Then OnSaved(self);
  result := true;
End;

Procedure TForm13.UpdateTitle;
Begin
  If SynEdit1.Modified Then Begin
    caption := 'Code: ' + frelativeFilename + '*';
  End
  Else Begin
    caption := 'Code: ' + frelativeFilename;
  End;
  Button2.Enabled := SynEdit1.Modified;
End;

Procedure TForm13.GotoLine(aLine: Integer);

  // Die Methoden kennen nur die Zeile des "Begin", sichtbar soll aber auch der Kopf der Methode sein
  Function FirstVisibleLine: Integer;
  Var
    s: String;
    i: Integer;
  Begin
    result := max(1, aLine - 3);
    If (aLine < 1) Or (aLine > SynEdit1.Lines.Count) Then exit;
    s := LowerCase(trim(SynEdit1.Lines[aLine - 1]));
    If (pos('begin', s) <> 1) And (pos('asm', s) <> 1) Then exit;
    For i := aLine Downto max(1, aLine - 15) Do Begin
      s := LowerCase(SynEdit1.Lines[i - 1]);
      If (pos('procedure ', s) = 1) Or (pos('function ', s) = 1) Or (pos('constructor ', s) = 1) Or
        (pos('destructor ', s) = 1) Or (pos('operator ', s) = 1) Or (pos('class ', s) = 1) Then Begin
        exit(i);
      End;
    End;
  End;

Begin
  If aLine = -1 Then Begin
    SynEdit1.TopLine := 1;
    SynEdit1.CaretY := 1;
  End
  Else Begin
    SynEdit1.TopLine := SynEdit1.Lines.Count - 1;
    SynEdit1.Invalidate;
    SynEdit1.CaretY := aLine;
    SynEdit1.TopLine := FirstVisibleLine();
  End;
End;

Procedure TForm13.StoreComments;
Var
  i, j: Integer;
  f: TCommentFrame;
  c: TLineComments;
  found: Boolean;
  s: String;
Begin
  If Not Visible Then exit;
  // Kommentare deren Zeile sich verschoben hat, oder die leer sind löschen
  c := fProject.GetLineComments();
  For i := 0 To high(c) Do Begin
    If c[i].Filename = frelativeFilename Then Begin
      found := false;
      For j := 0 To ScrollBox1.ComponentCount - 1 Do Begin
        f := ScrollBox1.Components[j] As TCommentFrame;
        If (f.Line = c[i].Line) And (trim(f.Memo1.Text) <> '') Then found := true;
      End;
      If Not found Then fProject.RemoveLineComment(frelativeFilename, c[i].Line);
    End;
  End;
  // Speichern aller Unit Kommentare
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    // Wurden Zeilen gelöscht oder eingefügt, können mehrere Kommentare die gleiche Zeile haben -> die gehören dann zusammen
    s := '';
    found := false;
    For j := 0 To ScrollBox1.ComponentCount - 1 Do Begin
      f := ScrollBox1.Components[j] As TCommentFrame;
      If f.Line <> (ScrollBox1.Components[i] As TCommentFrame).Line Then Continue;
      If j < i Then found := true; // Schon gespeichert
      If trim(f.Memo1.Text) = '' Then Continue;
      If s <> '' Then s := s + LineEnding;
      s := s + f.Memo1.Text;
    End;
    If (s <> '') And (Not found) Then fProject.SetLineComment(frelativeFilename, (ScrollBox1.Components[i] As TCommentFrame).Line, s);
  End;
End;

Function TForm13.StoreFile(): Boolean;
Begin
  result := true;
  If SynEdit1.Modified Then Begin
    Case Application.MessageBox(pchar('Do you want to save the changes in "' + frelativeFilename + '"?'), 'Question', MB_ICONQUESTION Or MB_YESNOCANCEL) Of
      ID_YES: If Not SaveSource() Then exit(false);
      ID_NO: SynEdit1.Modified := false;
    Else Begin
        exit(false);
      End;
    End;
  End;
  StoreComments;
End;

Function TForm13.CloseFile(): Boolean;
Begin
  If Visible Then Close;
  result := Not Visible;
End;

Procedure TForm13.FormCreate(Sender: TObject);
Begin
  OnSaved := Nil;
  ScrollBox1.Align := alRight;
  Splitter1.Align := alRight;
  SynEdit1.Align := alClient;
  fFrameNameCounter := 0;
  fformShowOnce := true;
End;

Procedure TForm13.FormShow(Sender: TObject);
Begin
  If fformShowOnce Then Begin
    fformShowOnce := false;
    SynEdit1.SetFocus;
  End;
End;

Procedure TForm13.MenuItem1Click(Sender: TObject);
Begin
  SaveSource;
End;

Procedure TForm13.MenuItem2Click(Sender: TObject);
Var
  c: TLineComments;
  i: Integer;
Begin
  // Export Comments
  StoreComments;
  If ScrollBox1.ComponentCount = 0 Then Begin
    showmessage('Error, nothing to export.');
    exit;
  End;
  c := Nil;
  setlength(c, ScrollBox1.ComponentCount);
  For i := 0 To high(c) Do Begin
    c[i].Line := (ScrollBox1.Components[i] As TCommentFrame).Line;
    c[i].Filename := frelativeFilename;
    c[i].Comment := (ScrollBox1.Components[i] As TCommentFrame).Memo1.Text;
  End;
  If SaveDialog3.Execute Then Begin
    ExportCommentsAsCSV(c, SaveDialog3.FileName);
  End;
End;

Procedure TForm13.MenuItem3Click(Sender: TObject);
Begin
  // Add comment
  AddLineMark(SynEdit1.CaretY);
End;

Procedure TForm13.ScrollBox1Resize(Sender: TObject);
Var
  i: Integer;
Begin
  // Ändert sich die Breite der Scrollbox muss das noch mal "Händisch" Korrigiert werden
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    (ScrollBox1.Components[i] As TCommentFrame).Width := ScrollBox1.ClientWidth;
  End;
End;

Procedure TForm13.SynEdit1Change(Sender: TObject);
Begin
  UpdateTitle;
End;

Procedure TForm13.SynEdit1GutterClick(Sender: TObject; X, Y, Line: integer;
  mark: TSynEditMark);
Begin
  AddLineMark(Line);
End;

Procedure TForm13.FocusComment(Data: PtrInt);
Var
  i: Integer;
Begin
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    If (ScrollBox1.Components[i] = TComponent(Data)) And visible Then Begin
      (ScrollBox1.Components[i] As TCommentFrame).Memo1.SetFocus;
      exit;
    End;
  End;
End;

Procedure TForm13.SelectComment(Const aFrame: TCommentFrame);
Begin
  // Scrollt die Scrollbox so hin, das das Element ausgewählt wird
  // Und setzt den Fokus ins Memo
  ScrollBox1.ScrollInView(aFrame);
  // Nicht direkt, da das SynEdit nach dem Klick auf den Gutter den Fokus wieder zu sich holt
  If visible Then Application.QueueAsyncCall(@FocusComment, PtrInt(aFrame));
  // Scrollt das Synedit falls dieses die Zeile nicht anzeigt
  If (aFrame.Mark.Line < SynEdit1.TopLine) Or (aFrame.Mark.Line >= SynEdit1.TopLine + SynEdit1.Height Div SynEdit1.LineHeight) Then Begin
    SynEdit1.TopLine := SynEdit1.Lines.Count - 1;
    SynEdit1.TopLine := aFrame.Mark.Line;
  End;
End;

Procedure TForm13.RepositionAllComments;
Var
  a: Array Of TCommentFrame; // Scrollbox1.Components läst kein reorder zu :( also muss über diesen Zwischenschritt sortiert werden

  Procedure Quick(li, re: integer);
  Var
    l, r, p: Integer;
    h: TCommentFrame;
  Begin
    If Li < Re Then Begin
      p := a[Trunc((li + re) / 2)].Line; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While a[l].Line < p Do
          inc(l);
        While a[r].Line > p Do
          dec(r);
        If L <= R Then Begin
          h := a[l];
          a[l] := a[r];
          a[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

Var
  i: Integer;
Begin
  // 1. Sortieren der Components nach Line Aufsteigend
  setlength(a, ScrollBox1.ComponentCount);
  For i := 0 To high(a) Do Begin
    a[i] := ScrollBox1.Components[i] As TCommentFrame;
  End;
  Quick(0, ScrollBox1.ComponentCount - 1);
  For i := 0 To high(a) Do Begin
    a[i].Order := i;
  End;
  // 2. Top eigenschaften anpassen
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    (ScrollBox1.Components[i] As TCommentFrame).Top := (ScrollBox1.Components[0] As TCommentFrame).Height * (ScrollBox1.Components[i] As TCommentFrame).Order;
  End;
  label1.Visible := ScrollBox1.ComponentCount = 0;
End;

Function TForm13.AddLineMark(Line: Integer): TCommentFrame;
Var
  m: TSynEditMark;
  f: TCommentFrame;
  i: Integer;
Begin
  // 1. Suchen ob es die Markierung bereits gibt
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    result := ScrollBox1.Components[i] As TCommentFrame;
    If result.Mark.Line = Line Then Begin
      // Wenn Ja wählen wir sie Seitlich an ...
      SelectComment(result);
      exit;
    End;
  End;
  // Wenn Nein wird sie erstellt ;)
  m := TSynEditMark.Create(SynEdit1);
  m.BookmarkNumber := 0;
  m.Line := Line;
  m.ImageList := ImageList1;
  m.ImageIndex := 0;
  m.Visible := true;
  SynEdit1.Marks.Add(m);
  f := TCommentFrame.Create(ScrollBox1);
  fFrameNameCounter := fFrameNameCounter + 1;
  f.name := 'Comment' + inttostr(fFrameNameCounter);
  f.Parent := ScrollBox1;
  f.Line := Line;
  f.Mark := m;
  f.UpdateCaption;
  f.Width := ScrollBox1.ClientWidth;
  f.Anchors := [akLeft, akTop]; // akRight funktioniert hier nicht, deswegen wird das im OnResize korrigiert
  f.Button1.OnClick := @OnRemoveCommentClick;
  f.Memo1.OnClick := @OnSelectLineComment;
  f.PopupMenu := PopupMenu2;
  f.Memo1.PopupMenu := PopupMenu2;
  RepositionAllComments;
  SelectComment(f);
  result := f;
End;

Procedure TForm13.RemoveComment(Data: PtrInt);
Var
  i: Integer;
  f: TCommentFrame;
Begin
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    If ScrollBox1.Components[i] = TComponent(Data) Then Begin
      f := ScrollBox1.Components[i] As TCommentFrame;
      fProject.RemoveLineComment(frelativeFilename, f.Line);
      f.Mark.Free;
      f.Free;
      RepositionAllComments;
      exit;
    End;
  End;
End;

Procedure TForm13.OnRemoveCommentClick(Sender: TObject);
Var
  f: TCommentFrame;
Begin
  f := (sender As TButton).Parent As TCommentFrame;
  If trim(f.Memo1.Text) <> '' Then Begin
    If Application.MessageBox(pchar(format('Do you want to remove the comment of line %d?', [f.Mark.Line])), 'Question', MB_ICONQUESTION Or MB_YESNO) <> ID_YES Then exit;
  End;
  // Nicht direkt, sonst würde der Button in seinem eigenen OnClick frei gegeben
  Application.QueueAsyncCall(@RemoveComment, PtrInt(f));
End;

Procedure TForm13.OnSelectLineComment(Sender: TObject);
Begin
  SelectComment((sender As TMemo).Parent As TCommentFrame);
End;

Procedure TForm13.LoadComments;
Var
  i: Integer;
  c: TLineComments;
  f: TCommentFrame;
Begin
  For i := SynEdit1.Marks.Count - 1 Downto 0 Do Begin
    SynEdit1.Marks[i].free;
  End;
  For i := ScrollBox1.ComponentCount - 1 Downto 0 Do Begin
    ScrollBox1.Components[i].free;
  End;
  label1.Visible := true;
  c := fProject.GetLineComments();
  For i := 0 To high(c) Do Begin
    If c[i].Filename = frelativeFilename Then Begin
      f := AddLineMark(c[i].Line);
      f.Memo1.Text := c[i].Comment;
    End;
  End;
End;

Procedure TForm13.OpenFile(Project: TProject; Const Filename: String;
  aLine: integer);
Var
  aFile: String;
Begin
  aFile := ConcatRelativePath(Project.Rootfolder, Filename);
  If Not FileExists(aFile) Then Begin
    showmessage('Error, unable to find: ' + aFile);
    exit;
  End;
  If Visible And (aFile = fAbsoluteFilename) And (SynEdit1.Modified Or (ReadSource() = fSource)) Then Begin
    // Die Datei ist schon offen und hat ggf. Änderungen -> nur hin springen
    If aLine <> -1 Then GotoLine(aLine);
  End
  Else Begin
    If Visible Then Begin
      If Not StoreFile() Then exit;
    End;
    fProject := Project;
    frelativeFilename := Filename;
    fAbsoluteFilename := aFile;
    LoadSource;
    LoadComments;
    GotoLine(aLine);
    UpdateTitle;
  End;
  fformShowOnce := true; // Synedit1.setfocus triggern
  If Visible Then FormShow(Nil);
  ShowToolWindow(self);
End;

End.

