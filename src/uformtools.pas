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
Unit uformtools;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms;

(*
 * Merkt sich die Größe eines Fensters in der Konfigurationsdatei des Programms
 *)
Procedure RestoreWindowSize(Const aForm: TCustomForm);
Procedure StoreWindowSize(Const aForm: TCustomForm);

(*
 * Zeigt ein Fenster neben dem Hauptfenster an ohne dieses zu blockieren, es liegt dabei immer über dem Hauptfenster.
 *)
Procedure ShowToolWindow(Const aForm: TForm);

Implementation

Uses IniFiles, Controls, Math;

Procedure RestoreWindowSize(Const aForm: TCustomForm);
Var
  ini: TIniFile;
  w, h: Integer;
Begin
  ini := TIniFile.Create(GetAppConfigFile(false));
  w := ini.ReadInteger(aForm.Name, 'Width', aForm.Width);
  h := ini.ReadInteger(aForm.Name, 'Height', aForm.Height);
  aForm.Width := EnsureRange(w, 100, max(100, Screen.WorkAreaWidth)); // Ggf. war der Bildschirm letztes mal größer
  aForm.Height := EnsureRange(h, 100, max(100, Screen.WorkAreaHeight));
  If ini.ReadBool(aForm.Name, 'Maximized', false) Then aForm.WindowState := wsMaximized;
  ini.free;
End;

Procedure StoreWindowSize(Const aForm: TCustomForm);
Var
  ini: TIniFile;
Begin
  ini := TIniFile.Create(GetAppConfigFile(false));
  ini.CacheUpdates := true;
  Try
    ini.WriteBool(aForm.Name, 'Maximized', aForm.WindowState = wsMaximized);
    If aForm.WindowState = wsNormal Then Begin
      ini.WriteInteger(aForm.Name, 'Width', aForm.Width);
      ini.WriteInteger(aForm.Name, 'Height', aForm.Height);
    End;
    ini.UpdateFile;
  Except
    // Ohne Schreibrechte merken wir uns die Größe eben nicht
  End;
  ini.free;
End;

Procedure ShowToolWindow(Const aForm: TForm);
Begin
  If Not aForm.Visible Then Begin
    aForm.PopupMode := pmExplicit;
    aForm.PopupParent := Application.MainForm;
  End;
  If aForm.WindowState = wsMinimized Then aForm.WindowState := wsNormal;
  aForm.Show;
  aForm.BringToFront;
End;

End.
