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
    ImageList1: TImageList;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    PopupMenu2: TPopupMenu;
    SaveDialog3: TSaveDialog;
    ScrollBox1: TScrollBox;
    Splitter1: TSplitter;
    SynEdit1: TSynEdit;
    SynPasSyn1: TSynPasSyn;
    Procedure Button2Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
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
    Procedure LoadSource;
    Procedure SaveSource;
    Procedure StoreComments;
    Function StoreFile(): Boolean; // Speichern der Kommentare und ggf. der Datei, False wenn der User abgebrochen hat
    Procedure FocusComment(Data: PtrInt);
    Procedure SelectComment(Const aFrame: TCommentFrame);
    Procedure RepositionAllComments;
    Function AddLineMark(Line: Integer): TCommentFrame;
    Procedure RemoveComment(aFrame: TCommentFrame);
    Procedure OnRemoveCommentClick(Sender: TObject);
    Procedure OnSelectLineComment(Sender: TObject);
  public
    Procedure OpenFile(Project: TProject; Const Filename: String; aLine: integer = -1);
  End;

Var
  Form13: TForm13;

Implementation

{$R *.lfm}

Uses LCLType;

{ TForm13 }

Procedure TForm13.Button2Click(Sender: TObject);
Begin
  showmessage('Todo.');
End;

Procedure TForm13.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If Not StoreFile() Then CanClose := false;
End;

Procedure TForm13.LoadSource;
Var
  m: TMemoryStream;
  s: String;
Begin
  m := TMemoryStream.Create;
  Try
    m.LoadFromFile(fAbsoluteFilename);
    s := '';
    setlength(s, m.Size);
    If s <> '' Then m.Read(s[1], length(s));
  Finally
    m.free;
  End;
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

Procedure TForm13.SaveSource;
Var
  m: TMemoryStream;
  s: String;
  i: Integer;
Begin
  // SynEdit1.Lines.SaveToFile würde die Zeilenumbrüche der Datei auf die des Betriebsystems ändern
  s := fBOM;
  For i := 0 To SynEdit1.Lines.Count - 1 Do Begin
    s := s + SynEdit1.Lines[i];
    If fLastLineBreak Or (i <> SynEdit1.Lines.Count - 1) Then s := s + fLineBreak;
  End;
  m := TMemoryStream.Create;
  Try
    If s <> '' Then m.Write(s[1], length(s));
    m.SaveToFile(fAbsoluteFilename);
  Finally
    m.free;
  End;
  // Beim Editieren sind die Markierungen gewandert -> die Kommentare müssen mit
  For i := 0 To ScrollBox1.ComponentCount - 1 Do Begin
    (ScrollBox1.Components[i] As TCommentFrame).Line := (ScrollBox1.Components[i] As TCommentFrame).Mark.Line;
  End;
  SynEdit1.Modified := false;
  caption := 'File preview: ' + ExtractFileName(frelativeFilename);
End;

Procedure TForm13.StoreComments;
Var
  i, j: Integer;
  f: TCommentFrame;
  c: TLineComments;
  found: Boolean;
Begin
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
    f := ScrollBox1.Components[i] As TCommentFrame;
    If trim(f.Memo1.Text) <> '' Then fProject.SetLineComment(frelativeFilename, f.Line, f.Memo1.Text);
  End;
End;

Function TForm13.StoreFile(): Boolean;
Begin
  result := true;
  If SynEdit1.Modified Then Begin
    Case Application.MessageBox(pchar('Do you want to save the changes in "' + frelativeFilename + '"?'), 'Question', MB_ICONQUESTION Or MB_YESNOCANCEL) Of
      ID_YES: SaveSource;
      ID_NO: SynEdit1.Modified := false;
    Else Begin
        exit(false);
      End;
    End;
  End;
  StoreComments;
End;

Procedure TForm13.FormCreate(Sender: TObject);
Begin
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
Var
  s: String;
Begin
  s := caption;
  If (s <> '') And (s[length(s)] <> '*') Then Begin
    caption := caption + '*';
  End;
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

Procedure TForm13.RemoveComment(aFrame: TCommentFrame);
Begin
  fProject.RemoveLineComment(frelativeFilename, aFrame.Line);
  aFrame.Mark.Free;
  aFrame.Free;
  RepositionAllComments;
End;

Procedure TForm13.OnRemoveCommentClick(Sender: TObject);
Begin
  RemoveComment((sender As TButton).Parent As TCommentFrame);
End;

Procedure TForm13.OnSelectLineComment(Sender: TObject);
Begin
  SelectComment((sender As TMemo).Parent As TCommentFrame);
End;

Procedure TForm13.OpenFile(Project: TProject; Const Filename: String;
  aLine: integer);
Var
  i: Integer;
  c: TLineComments;
  f: TCommentFrame;
Begin
  fProject := Project;
  frelativeFilename := Filename;
  fAbsoluteFilename := ConcatRelativePath(fProject.Rootfolder, Filename);

  If FileExists(fAbsoluteFilename) Then Begin
    LoadSource;
    For i := SynEdit1.Marks.Count - 1 Downto 0 Do Begin
      SynEdit1.Marks[i].free;
    End;
    For i := ScrollBox1.ComponentCount - 1 Downto 0 Do Begin
      ScrollBox1.Components[i].free;
    End;
    c := fProject.GetLineComments();
    For i := 0 To high(c) Do Begin
      If c[i].Filename = frelativeFilename Then Begin
        f := AddLineMark(c[i].Line);
        f.Memo1.Text := c[i].Comment;
      End;
    End;
    SynEdit1.TopLine := 0;
    If aLine <> -1 Then Begin
      SynEdit1.TopLine := SynEdit1.Lines.Count - 1;
      SynEdit1.Invalidate;
      SynEdit1.TopLine := aLine;
      SynEdit1.CaretY := aLine;
      fformShowOnce := true; // Synedit1.setfocus triggern
    End;
    caption := 'File preview: ' + ExtractFileName(frelativeFilename);
    ShowModal;
  End
  Else Begin
    showmessage('Error, unable to find: ' + fAbsoluteFilename);
  End;
End;

End.

