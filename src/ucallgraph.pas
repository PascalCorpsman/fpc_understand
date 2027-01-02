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
Unit ucallgraph;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Types, ufpc_understand;

Type

  TMethodDeclaration = Record
    Name: String;
    lName: String; // =Lowercase(Name);
    FileName: String;
    ClassName: String;
    RelativeFileName: String; // Relativ zum Projektverzeichnis
    UnitName: String; // Im Projekt eindeutig
    Line: Integer;
    FilesInfo: TPoint; // FFiles[x].Methods[y]
  End;

  TMethodDeclarations = Array Of TMethodDeclaration;

  TCall = Record
    Caller: Integer; // Der Aufrufende
    Calle: Integer; // Der Aufgerufene
  End;

  TCalls = Array Of TCall;

  (*
   * Sucht alle Aufrufe zwischen den Methoden, das ist nur eine Abschätzung (gleiche Namen, Funktionszeiger ..)
   * Methods ist nach dem Namen sortiert, Calls nach dem Aufrufer.
   *)
Procedure CalcCalls(Const FFiles: TProjectFilesInfo; Out Methods: TMethodDeclarations; Out Calls: TCalls);

Implementation

Procedure CalcCalls(Const FFiles: TProjectFilesInfo; Out
  Methods: TMethodDeclarations; Out Calls: TCalls);

  Procedure Quick(li, re: integer);
  Var
    l, r: Integer;
    h: TMethodDeclaration;
    p: String;
  Begin
    If Li < Re Then Begin
      p := Methods[Trunc((li + re) / 2)].lName; // Auslesen des Pivo Elementes
      l := Li;
      r := re;
      While l < r Do Begin
        While CompareStr(Methods[l].lName, p) < 0 Do
          inc(l);
        While CompareStr(Methods[r].lName, p) > 0 Do
          dec(r);
        If L <= R Then Begin
          h := Methods[l];
          Methods[l] := Methods[r];
          Methods[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      quick(li, r);
      quick(l, re);
    End;
  End;

  Function getMethodIndex(Value: String): integer;
  Var
    l, r, m: Integer;
  Begin
    // Methods ist nach lName sortiert -> Binäre Suche, bei mehrfach gleichen Einträgen wird der 1. zurück gegeben
    result := -1;
    value := LowerCase(Value);
    l := 0;
    r := high(Methods);
    While l <= r Do Begin
      m := (l + r) Div 2;
      If CompareStr(Methods[m].lName, Value) < 0 Then Begin
        l := m + 1;
      End
      Else Begin
        r := m - 1;
      End;
    End;
    If (l <= high(Methods)) And (Methods[l].lName = Value) Then result := l;
  End;

Var
  CallsCnt, MethodsCnt, i, j, l, index, k: integer;
  found: Boolean;
  unitfile: String;
Begin
  Methods := Nil;
  Calls := Nil;
  // 1. Erstellen einer Liste aller Verfügbarer Funktionen aus Allen Dateien
  setlength(Methods, 1024);
  MethodsCnt := 0;
  For i := 0 To high(FFiles) Do Begin
    For j := 0 To high(FFiles[i].Methods) Do Begin
      Methods[MethodsCnt].ClassName := FFiles[i].Methods[j].ClassName;
      Methods[MethodsCnt].Name := FFiles[i].Methods[j].Name;
      Methods[MethodsCnt].lName := lowercase(FFiles[i].Methods[j].Name);
      Methods[MethodsCnt].FileName := FFiles[i].Methods[j].Filename;
      Methods[MethodsCnt].RelativeFileName := FFiles[i].Filename;
      Methods[MethodsCnt].UnitName := FFiles[i].UnitName;
      Methods[MethodsCnt].Line := FFiles[i].Methods[j].BeginLineInFile;
      Methods[MethodsCnt].FilesInfo := point(i, j);
      inc(MethodsCnt);
      If MethodsCnt > high(Methods) Then Begin
        setlength(Methods, high(Methods) + 1025);
      End;
    End;
  End;
  // 2. Sortieren der Liste (damit getMethodIndex functioniert)
  setlength(Methods, MethodsCnt);
  Quick(0, MethodsCnt - 1);
  // 3. Durchgehen aller Identifiers aller Funktionen und schaun ob diese in der Liste aller Funktionen enthalten ist
  //    \-> ja, dann haben wir ne Kante für den Graphen ;)
  callsCnt := 0;
  setlength(Calls, 1024);

  For i := 0 To high(Methods) Do Begin
    For k := 0 To FFiles[Methods[i].FilesInfo.X].Methods[Methods[i].FilesInfo.Y].IdentifierListCnt - 1 Do Begin
      l := getMethodIndex(FFiles[Methods[i].FilesInfo.X].Methods[Methods[i].FilesInfo.Y].IdentifierList[k]);
      If l >= 0 Then Begin
        // Theoretisch will der nun i auf l verlinken
        index := l;
        // Aber nicht nur l auch alle nachfolger die den Selben namen haben !
        While (index <= high(Methods)) And (Methods[l].lName = Methods[index].lName) Do Begin
          (*
           Das Problem ist, dass wir hier viel zu viele finden, weil wir ja keine echt Code analyse haben
           Ruft eine Funktion TXY.Create z.b. inherited create auf -> Dann findet die viel zu viele
           das muss nun eingeschränkt werden
           1. Durch die Uses (ist die ziel funktion in einer anderen unit geht das gar nicht -> Raus
           2. (Zukunft) über die Anzahl der Parameter, denn auch die muss stimmen ;)
              \-> Die Anzahl der Parameter der Funktionen ist noch einfach zu bestimmen, aber ob ein Identifier eine Nachfolgende Parameterliste hast nicht mehr ganz so einfach ...
              \=> Beides muss der ufpsparser bereit stellen, sonst geht gar nichts !
           *)
          // 1. Prüfen der Uses
          unitfile := lowercase(Methods[index].UnitName);
          found := Methods[index].FilesInfo.X = Methods[i].FilesInfo.X; // Alle "eigenen" Funktionen werden ja auf jeden Fall gefunden
          If Not found Then Begin
            For j := 0 To high(FFiles[Methods[i].FilesInfo.X].UsesNames) Do Begin
              If lowercase(FFiles[Methods[i].FilesInfo.X].UsesNames[j]) = unitfile Then Begin
                found := true;
                break;
              End;
            End;
          End;
          If Not found Then Begin
            For j := 0 To high(FFiles[Methods[i].FilesInfo.X].ImplementationUsesNames) Do Begin
              If lowercase(FFiles[Methods[i].FilesInfo.X].ImplementationUsesNames[j]) = unitfile Then Begin
                found := true;
                break;
              End;
            End;
          End;
          If found Then Begin
            calls[CallsCnt].Caller := i;
            calls[CallsCnt].Calle := index;
            inc(CallsCnt);
            If CallsCnt > high(Calls) Then Begin
              setlength(Calls, high(Calls) + 1025);
            End;
          End;
          inc(index);
        End;
      End;
    End;
  End;
  setlength(Calls, CallsCnt);
End;

End.
