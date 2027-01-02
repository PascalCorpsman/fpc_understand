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
Unit Unit14;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  ExtCtrls, uprojectscan;

Type

  { TForm14 }

  TForm14 = Class(TForm)
    Button1: TButton;
    Label1: TLabel;
    ProgressBar1: TProgressBar;
    Timer1: TTimer;
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    fTask: TBackgroundTask;
    Procedure UpdateProgress;
  public
    (*
     * Startet aTask und wartet bis diese fertig ist, dauert es länger wird der Fortschritt angezeigt.
     * False, wenn der User abgebrochen hat
     *)
    Function Run(aTask: TBackgroundTask): Boolean;
  End;

Var
  Form14: TForm14;

Implementation

{$R *.lfm}

Const
  ShowDelay = 300; // So lange (in ms) wird ohne Fenster gewartet, bei kleinen Projekten würde es sonst nur aufblitzen

  { TForm14 }

Procedure TForm14.FormCreate(Sender: TObject);
Begin
  caption := 'FPC Understand';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  Constraints.MaxHeight := Height;
End;

Procedure TForm14.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If Not assigned(fTask) Then exit;
  CanClose := fTask.Finished();
  If CanClose Then exit;
  // Die gerade angefangenen Dateien werden noch fertig gelesen, so lange bleibt das Fenster offen
  fTask.Cancel();
  UpdateProgress;
End;

Procedure TForm14.Timer1Timer(Sender: TObject);
Begin
  UpdateProgress;
  If fTask.Finished Then ModalResult := mrOK;
End;

Procedure TForm14.UpdateProgress;
Begin
  Button1.Enabled := Not fTask.Canceled;
  If fTask.Canceled Then Begin
    Label1.Caption := 'Canceling ...';
  End
  Else Begin
    Label1.Caption := fTask.StatusText();
  End;
  If fTask.Maximum() > 0 Then Begin
    ProgressBar1.Style := pbstNormal;
    ProgressBar1.Max := fTask.Maximum();
    ProgressBar1.Position := fTask.Position();
  End
  Else Begin
    ProgressBar1.Style := pbstMarquee;
  End;
End;

Function TForm14.Run(aTask: TBackgroundTask): Boolean;
Var
  t: QWord;
  OldCursor: TCursor;
Begin
  OldCursor := Screen.Cursor;
  Screen.Cursor := crHourGlass;
  Try
    aTask.Start();
    t := GetTickCount64;
    While (Not aTask.Finished()) And ((GetTickCount64 - t < ShowDelay) Or Not Application.ShowMainForm) Do sleep(1); // Ohne Hauptfenster (Kommandozeile) gibt es auch keinen Fortschritt
    If Not aTask.Finished() Then Begin
      Screen.Cursor := crDefault;
      fTask := aTask;
      UpdateProgress;
      Timer1.Enabled := true;
      Try
        ShowModal; // Abgebrochen wird in FormCloseQuery
      Finally
        Timer1.Enabled := false;
        fTask := Nil;
      End;
      Screen.Cursor := crHourGlass;
    End;
    aTask.WaitFor();
  Finally
    Screen.Cursor := OldCursor;
  End;
  result := Not aTask.Canceled;
End;

End.
