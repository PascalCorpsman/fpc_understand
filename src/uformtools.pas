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
  Classes, SysUtils, Forms, Grids, ExtCtrls, ufpc_understand;

(*
 * Merkt sich die Größe eines Fensters in der Konfigurationsdatei des Programms
 *)
Procedure RestoreWindowSize(Const aForm: TCustomForm);
Procedure StoreWindowSize(Const aForm: TCustomForm);

(*
 * Höhe von Titelzeile, Rahmen und Menü, die zählen in der LCL nicht zur Höhe eines Fensters
 *)
Function FrameHeight(Const aForm: TCustomForm): Integer;

(*
 * Zeigt ein Fenster neben dem Hauptfenster an ohne dieses zu blockieren, es liegt dabei immer über dem Hauptfenster.
 *)
Procedure ShowToolWindow(Const aForm: TForm);

(*
 * Sortiert ein Grid (mit ColumnClickSorts) nach aColumn und zeigt das auch in der Überschrift an.
 *)
Procedure SortGrid(Const aGrid: TStringGrid; aColumn: Integer; aOrder: TSortOrder);

(*
 * True, wenn sich die Maus über einer Daten Zeile befindet (also z.B. nicht über der Überschrift)
 *)
Function MouseOverRow(Const aGrid: TStringGrid): Boolean;

(*
 * Zeichnet die Legende zu den Farben der Cyclomatic Complexity
 *)
Procedure PaintCCLegend(Const aPaintBox: TPaintBox; Const aColors: TCCColors);

Implementation

Uses IniFiles, Controls, Graphics, Math, LCLIntf, LCLType, ugraphview;

Type
  TGridAccess = Class(TStringGrid); // Zugriff auf HeaderClick, nur darüber lässt sich die SortColumn setzen

Function FrameHeight(Const aForm: TCustomForm): Integer;
Begin
  result := max(0, GetSystemMetrics(SM_CYCAPTION)) + 2 * max(0, GetSystemMetrics(SM_CYSIZEFRAME));
  If assigned(aForm.Menu) Then result := result + max(0, GetSystemMetrics(SM_CYMENU));
End;

Procedure RestoreWindowSize(Const aForm: TCustomForm);
Var
  ini: TIniFile;
  w, h: Integer;
Begin
  ini := TIniFile.Create(GetAppConfigFile(false));
  w := ini.ReadInteger(aForm.Name, 'Width', aForm.Width);
  h := ini.ReadInteger(aForm.Name, 'Height', aForm.Height);
  aForm.Width := EnsureRange(w, 100, max(100, Screen.WorkAreaWidth)); // Ggf. war der Bildschirm letztes mal größer
  aForm.Height := EnsureRange(h, 100, max(100, Screen.WorkAreaHeight - FrameHeight(aForm)));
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
Var
  i, cnt, h: Integer;
Begin
  If Not aForm.Visible Then Begin
    aForm.PopupMode := pmExplicit;
    aForm.PopupParent := Application.MainForm;
    If aForm.Position <> poDesigned Then Begin // Beim ersten mal versetzt anzeigen, sonst liegen alle Fenster genau übereinander
      cnt := 0;
      For i := 0 To Screen.CustomFormCount - 1 Do Begin
        If Screen.CustomForms[i].Visible And (Screen.CustomForms[i] <> Application.MainForm) Then inc(cnt);
      End;
      aForm.Position := poDesigned;
      aForm.Left := Screen.WorkAreaLeft + max(0, min((Screen.WorkAreaWidth - aForm.Width) Div 2 + cnt * 32, Screen.WorkAreaWidth - aForm.Width));
      h := aForm.Height + FrameHeight(aForm);
      aForm.Top := Screen.WorkAreaTop + max(0, min((Screen.WorkAreaHeight - h) Div 2 + cnt * 32, Screen.WorkAreaHeight - h));
    End;
  End;
  If aForm.WindowState = wsMinimized Then aForm.WindowState := wsNormal;
  aForm.Show;
  aForm.BringToFront;
End;

Procedure SortGrid(Const aGrid: TStringGrid; aColumn: Integer;
  aOrder: TSortOrder);
Begin
  If aGrid.SortColumn <> aColumn Then TGridAccess(aGrid).HeaderClick(true, aColumn);
  aGrid.SortOrder := aOrder;
  aGrid.SortColRow(true, aColumn);
End;

Function MouseOverRow(Const aGrid: TStringGrid): Boolean;
Begin
  result := aGrid.MouseToCell(aGrid.ScreenToClient(Mouse.CursorPos)).y >= aGrid.FixedRows;
End;

Procedure PaintCCLegend(Const aPaintBox: TPaintBox; Const aColors: TCCColors);
Var
  i, x, y, w, h: Integer;
  s: String;
Begin
  h := aPaintBox.Canvas.TextHeight('Ag') + 4;
  x := 0;
  y := 0;
  // Passt nicht alles in eine Zeile, dann eben in 2
  w := 0;
  For i := 0 To 3 Do w := w + aPaintBox.Canvas.TextWidth(CCLevelToString(aColors, i)) + 20;
  If w <= aPaintBox.Width Then y := max(0, (aPaintBox.Height - h) Div 2);
  For i := 0 To 3 Do Begin
    s := CCLevelToString(aColors, i);
    w := aPaintBox.Canvas.TextWidth(s) + 12;
    If (x > 0) And (x + w > aPaintBox.Width) Then Begin
      x := 0;
      y := y + h + 2;
    End;
    aPaintBox.Canvas.Brush.Style := bsSolid;
    aPaintBox.Canvas.Brush.Color := CCLevelToColor(aColors, i);
    aPaintBox.Canvas.FillRect(x, y, x + w, y + h);
    aPaintBox.Canvas.Font.Color := ReadableTextColor(aPaintBox.Canvas.Brush.Color);
    aPaintBox.Canvas.TextOut(x + 6, y + 2, s);
    x := x + w + 8;
  End;
End;

End.
