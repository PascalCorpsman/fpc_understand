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
Unit uprojectrisks;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Types, ufpc_understand;

Type

  (*
   * Die Beziehungen zwischen den Units eines Projektes (Units die nicht zum Projekt gehören, kommen nicht vor).
   * Alle Indizes sind Indizes in die Dateiliste.
   *)
  TUnitRelations = Record
    UsesList: Array Of TIntegerDynArray; // Welche Units benutzt die Unit
    UsedByList: Array Of TIntegerDynArray; // Von welchen Units wird die Unit benutzt
    Cycles: Array Of TIntegerDynArray; // Units die sich (ggf. über andere) gegenseitig benutzen
    CycleOf: TIntegerDynArray; // Index in Cycles, -1 = Unit ist in keinem Zyklus
  End;

  TRiskLevel = (rlModerate, rlHigh, rlVeryHigh);

  TRiskKind = (rkMethod, rkUnit, rkCycle);

  TRisk = Record
    Kind: TRiskKind;
    Level: TRiskLevel;
    Id: String; // Eindeutig im Projekt und unabhängig von der Zeile, damit das Akzeptieren auch spätere Änderungen überlebt
    UnitName: String;
    Name: String; // Was dem User angezeigt wird
    Filename: String; // Relativ zum Projektordner
    Line: Integer; // -1 = die ganze Datei
    Reasons: TStringArray; // Mindestens einer
    Advice: String;
    UsedBy: Integer; // Anzahl der Units die es betrifft
    Accepted: Boolean;
    AcceptReason: String;
  End;

  TRisks = Array Of TRisk;

  TRiskCounts = Array[TRiskLevel] Of Integer;

Function CalcRelations(Const Files: TProjectFilesInfo): TUnitRelations;

(*
 * Sucht alles was die Wartung des Projektes erschwert, das schlimmste steht vorne.
 *
 * AllFiles: Alle Dateien des Projektes, nur damit stimmen die Beziehungen
 * Files   : Die Dateien die den User interessieren (Teilmenge von AllFiles)
 *)
Function FindRisks(Const AllFiles, Files: TProjectFilesInfo; Const Project: TProject): TRisks;

Function CountRisks(Const Risks: TRisks; aAccepted: Boolean): TRiskCounts;

Function RiskLevelToString(aLevel: TRiskLevel): String;
Function RiskLevelToCCLevel(aLevel: TRiskLevel): Integer; // Die Stufe aus CCToLevel mit der selben Bedeutung (und Farbe)

Function MethodFullName(Const aFile: TProjectFileInfo; aMethod: Integer): String; // TClass.Method
Function MethodLines(Const aFile: TProjectFileInfo; aMethod: Integer): Integer;
Function MaxCC(Const aFile: TProjectFileInfo): Integer; // 0, wenn es keine Methoden gibt
Function AverageCC(Const aFile: TProjectFileInfo): Double;
Function CommentPercent(Const aFile: TProjectFileInfo): Integer;

Implementation

Uses Math;

Procedure Add(Var aList: TIntegerDynArray; aValue: Integer);
Begin
  setlength(aList, length(aList) + 1);
  aList[high(aList)] := aValue;
End;

Function MethodFullName(Const aFile: TProjectFileInfo; aMethod: Integer
  ): String;
Begin
  result := aFile.Methods[aMethod].Name;
  If aFile.Methods[aMethod].ClassName <> '' Then result := aFile.Methods[aMethod].ClassName + '.' + result;
End;

Function MethodLines(Const aFile: TProjectFileInfo; aMethod: Integer): Integer;
Begin
  result := max(1, aFile.Methods[aMethod].EndLineInFile - aFile.Methods[aMethod].BeginLineInFile + 1);
End;

Function MaxCC(Const aFile: TProjectFileInfo): Integer;
Var
  i: Integer;
Begin
  result := 0;
  For i := 0 To high(aFile.Methods) Do result := max(result, aFile.Methods[i].CC);
End;

Function AverageCC(Const aFile: TProjectFileInfo): Double;
Var
  i: Integer;
Begin
  result := 0;
  For i := 0 To high(aFile.Methods) Do result := result + aFile.Methods[i].CC;
  result := result / max(1, length(aFile.Methods));
End;

Function CommentPercent(Const aFile: TProjectFileInfo): Integer;
Begin
  result := round(100 * aFile.FileInfo.NumberofCommentLines / max(1, aFile.FileInfo.NumberOfTotalLines));
End;

Function RiskLevelToString(aLevel: TRiskLevel): String;
Const
  Names: Array[TRiskLevel] Of String = ('moderate', 'high', 'very high');
Begin
  result := Names[aLevel];
End;

Function RiskLevelToCCLevel(aLevel: TRiskLevel): Integer;
Begin
  result := ord(aLevel) + 1; // 0 = gut, das ist nie ein Risiko
End;

Function CountRisks(Const Risks: TRisks; aAccepted: Boolean): TRiskCounts;
Var
  i: Integer;
  l: TRiskLevel;
Begin
  For l In TRiskLevel Do result[l] := 0;
  For i := 0 To high(Risks) Do Begin
    If Risks[i].Accepted = aAccepted Then inc(result[Risks[i].Level]);
  End;
End;

Function CalcRelations(Const Files: TProjectFilesInfo): TUnitRelations;
Var
  Index, LowLink, Stack: TIntegerDynArray;
  OnStack: Array Of Boolean;
  Counter, StackCount: Integer;
  Relations: TUnitRelations;

  (*
   * Tarjan: Zwei Units sind genau dann im selben Zyklus, wenn sie sich gegenseitig erreichen können
   *)
  Procedure Visit(aNode: Integer);
  Var
    k, n: Integer;
    Cycle: TIntegerDynArray;
  Begin
    Index[aNode] := Counter;
    LowLink[aNode] := Counter;
    inc(Counter);
    Stack[StackCount] := aNode;
    inc(StackCount);
    OnStack[aNode] := true;
    For k := 0 To high(Relations.UsesList[aNode]) Do Begin
      n := Relations.UsesList[aNode][k];
      If Index[n] = -1 Then Begin
        Visit(n);
        LowLink[aNode] := min(LowLink[aNode], LowLink[n]);
      End
      Else If OnStack[n] Then Begin
        LowLink[aNode] := min(LowLink[aNode], Index[n]);
      End;
    End;
    If LowLink[aNode] <> Index[aNode] Then exit;
    Cycle := Nil;
    Repeat
      dec(StackCount);
      n := Stack[StackCount];
      OnStack[n] := false;
      Add(Cycle, n);
    Until n = aNode;
    If length(Cycle) < 2 Then exit;
    For k := 0 To high(Cycle) Do Relations.CycleOf[Cycle[k]] := length(Relations.Cycles);
    setlength(Relations.Cycles, length(Relations.Cycles) + 1);
    Relations.Cycles[high(Relations.Cycles)] := Cycle;
  End;

Var
  Names: TStringList;

  Procedure Connect(aFrom: Integer; Const aNames: TStringArray);
  Var
    k, n: Integer;
  Begin
    For k := 0 To high(aNames) Do Begin
      n := Names.IndexOf(lowercase(aNames[k]));
      If n = -1 Then Continue;
      n := PtrInt(Names.Objects[n]);
      If (n = aFrom) Or OnStack[n] Then Continue; // OnStack = hier schon eingetragen
      OnStack[n] := true;
      Add(Relations.UsesList[aFrom], n);
      Add(Relations.UsedByList[n], aFrom);
    End;
  End;

Var
  i, j: Integer;
Begin
  Relations := Default(TUnitRelations);
  Index := Nil;
  LowLink := Nil;
  Stack := Nil;
  OnStack := Nil;
  setlength(Relations.UsesList, length(Files));
  setlength(Relations.UsedByList, length(Files));
  setlength(Relations.CycleOf, length(Files));
  setlength(Index, length(Files));
  setlength(LowLink, length(Files));
  setlength(Stack, length(Files));
  setlength(OnStack, length(Files));
  Names := TStringList.Create;
  Try
    Names.CaseSensitive := true;
    Names.UseLocale := false;
    Names.Sorted := true;
    For i := 0 To high(Files) Do Begin
      Names.AddObject(lowercase(Files[i].UnitName), TObject(PtrInt(i)));
      Index[i] := -1;
      Relations.CycleOf[i] := -1;
      OnStack[i] := false;
    End;
    For i := 0 To high(Files) Do Begin
      Connect(i, Files[i].UsesNames);
      Connect(i, Files[i].ImplementationUsesNames);
      For j := 0 To high(Relations.UsesList[i]) Do OnStack[Relations.UsesList[i][j]] := false;
    End;
  Finally
    Names.Free;
  End;
  Counter := 0;
  StackCount := 0;
  For i := 0 To high(Files) Do Begin
    If Index[i] = -1 Then Visit(i);
  End;
  result := Relations;
End;

Procedure AddReason(Var aRisk: TRisk; aLevel: TRiskLevel; Const aReason,
  aAdvice: String);
Begin
  If length(aRisk.Reasons) = 0 Then aRisk.Level := aLevel;
  If aLevel > aRisk.Level Then aRisk.Level := aLevel;
  setlength(aRisk.Reasons, length(aRisk.Reasons) + 1);
  aRisk.Reasons[high(aRisk.Reasons)] := aReason;
  If (aAdvice <> '') And (pos(aAdvice, aRisk.Advice) = 0) Then Begin
    If aRisk.Advice <> '' Then aRisk.Advice := aRisk.Advice + ' ';
    aRisk.Advice := aRisk.Advice + aAdvice;
  End;
End;

Function CheckMethod(Const aFile: TProjectFileInfo; aMethod: Integer;
  Const Project: TProject): TRisk;
Var
  CC, CaseCC, Lines, CCLevel: Integer;
  Level: TRiskLevel;
Begin
  result := Default(TRisk);
  result.Kind := rkMethod;
  CC := aFile.Methods[aMethod].CC;
  CaseCC := aFile.Methods[aMethod].CaseCC;
  CCLevel := CCToLevel(Project.CCColors, CC);
  If CCLevel >= 2 Then Begin
    Level := rlHigh;
    If CCLevel >= 3 Then Level := rlVeryHigh;
    If CCToLevel(Project.CCColors, CC - CaseCC) < 2 Then Begin
      // Viele Zweige in einem Case sind meist gut lesbar -> eine Stufe weniger schlimm
      AddReason(result, pred(Level), format('complexity %d, %d of it are branches of "case"', [CC, CaseCC]),
        'Check if the branches of the "case" can be moved into own methods.');
    End
    Else Begin
      AddReason(result, Level, format('complexity %d', [CC]), 'Split into smaller methods and add tests before changing it.');
    End;
  End;
  Lines := MethodLines(aFile, aMethod);
  If Lines > Project.RiskSettings.MethodLines Then Begin
    Level := rlModerate;
    If Lines > 3 * Project.RiskSettings.MethodLines Then Level := rlHigh;
    AddReason(result, Level, format('%d lines', [Lines]), 'Move independent parts into own methods.');
  End;
End;

Function CheckUnit(Const aFile: TProjectFileInfo; aUsedBy, aComments: Integer;
  Const Project: TProject): TRisk;
Var
  Lines, CC, Comment: Integer;
  Level: TRiskLevel;
Begin
  result := Default(TRisk);
  result.Kind := rkUnit;
  Lines := aFile.FileInfo.NumberOfTotalLines;
  CC := MaxCC(aFile);
  If Lines > Project.RiskSettings.UnitLines Then Begin
    Level := rlModerate;
    If Lines > 2 * Project.RiskSettings.UnitLines Then Level := rlHigh;
    AddReason(result, Level, format('%d lines', [Lines]), 'Split the unit by topics.');
  End;
  If length(aFile.Methods) > Project.RiskSettings.UnitMethods Then Begin
    AddReason(result, rlModerate, format('%d methods', [length(aFile.Methods)]), 'Split the unit by topics.');
  End;
  If (aUsedBy >= Project.RiskSettings.UsedBy) And (CCToLevel(Project.CCColors, CC) >= 2) Then Begin
    AddReason(result, rlHigh, format('used by %d units and contains complex code (complexity up to %d)', [aUsedBy, CC]),
      'Changes affect many units: secure it with tests and simplify its complex methods first.');
  End;
  Comment := CommentPercent(aFile);
  If (Comment < Project.RiskSettings.CommentPercent) And (CCToLevel(Project.CCColors, CC) >= 2) Then Begin
    AddReason(result, rlModerate, format('complex code with only %d%% comment lines', [Comment]), 'Document the complex parts.');
  End;
  If aComments > 0 Then Begin
    AddReason(result, rlModerate, format('%d review comments', [aComments]), 'Work through the review comments.');
  End;
End;

Function FindRisks(Const AllFiles, Files: TProjectFilesInfo;
  Const Project: TProject): TRisks;
Var
  Count: Integer;

  Procedure Append(Const aRisk: TRisk);
  Begin
    If Count > high(result) Then setlength(result, max(64, 2 * Count));
    result[Count] := aRisk;
    inc(Count);
  End;

  (*
   * < 0 = a ist schlimmer
   *)
  Function Compare(Const a, b: TRisk): Integer;
  Begin
    result := ord(a.Accepted) - ord(b.Accepted);
    If result = 0 Then result := ord(b.Level) - ord(a.Level);
    If result = 0 Then result := length(b.Reasons) - length(a.Reasons);
    If result = 0 Then result := b.UsedBy - a.UsedBy;
    If result = 0 Then result := CompareStr(a.Id, b.Id);
  End;

  Procedure Sort(li, re: Integer);
  Var
    l, r: Integer;
    p, h: TRisk;
  Begin
    While li < re Do Begin
      p := result[(li + re) Div 2];
      l := li;
      r := re;
      While l <= r Do Begin
        While Compare(result[l], p) < 0 Do inc(l);
        While Compare(result[r], p) > 0 Do dec(r);
        If l <= r Then Begin
          h := result[l];
          result[l] := result[r];
          result[r] := h;
          inc(l);
          dec(r);
        End;
      End;
      If r - li < re - l Then Begin // Die kleinere Hälfte rekursiv, das hält den Stack klein
        Sort(li, r);
        li := l;
      End
      Else Begin
        Sort(l, re);
        re := r;
      End;
    End;
  End;

Var
  Relations: TUnitRelations;
  Comments: TLineComments;
  Wanted, Ids, CycleNames: TStringList;
  Risk: TRisk;
  Key: String;
  i, j, k, n: Integer;
  InScope: Array Of Boolean;
  Accepted: TAcceptedRisks;
Begin
  result := Nil;
  Count := 0;
  Relations := CalcRelations(AllFiles);
  Comments := Project.GetLineComments();
  Accepted := Project.AcceptedRisks;
  InScope := Nil;
  setlength(InScope, length(AllFiles));
  Wanted := TStringList.Create;
  Ids := TStringList.Create;
  CycleNames := TStringList.Create;
  Try
    Wanted.CaseSensitive := true;
    Wanted.UseLocale := false;
    Wanted.Sorted := true;
    For i := 0 To high(Files) Do Wanted.Add(Files[i].Filename);
    Ids.CaseSensitive := true;
    Ids.UseLocale := false;
    Ids.Sorted := true;
    CycleNames.UseLocale := false; // Die Id muss auf jedem OS die selbe sein
    CycleNames.Sorted := true;
    For i := 0 To high(AllFiles) Do Begin
      InScope[i] := Wanted.IndexOf(AllFiles[i].Filename) <> -1;
      If Not InScope[i] Then Continue;
      Key := StringReplace(AllFiles[i].Filename, '\', '/', [rfReplaceAll]); // Das Projekt kann auch auf einem anderen OS geöffnet werden
      // 1. Die Methoden
      Ids.Clear;
      For j := 0 To high(AllFiles[i].Methods) Do Begin
        // Überladene Methoden haben den selben Namen und werden durchgezählt (der Parser kennt die Parameter nicht)
        Risk := CheckMethod(AllFiles[i], j, Project);
        Risk.Id := 'method|' + Key + '|' + lowercase(MethodFullName(AllFiles[i], j));
        k := Ids.IndexOf(Risk.Id);
        If k = -1 Then Begin
          Ids.AddObject(Risk.Id, TObject(PtrInt(1)));
        End
        Else Begin
          n := PtrInt(Ids.Objects[k]) + 1;
          Ids.Objects[k] := TObject(PtrInt(n));
          Risk.Id := Risk.Id + '|' + inttostr(n);
        End;
        If length(Risk.Reasons) = 0 Then Continue;
        Risk.Name := MethodFullName(AllFiles[i], j);
        Risk.UnitName := AllFiles[i].UnitName;
        Risk.Filename := AllFiles[i].Filename;
        Risk.Line := AllFiles[i].Methods[j].BeginLineInFile;
        Risk.UsedBy := length(Relations.UsedByList[i]);
        Append(Risk);
      End;
      // 2. Die Unit
      n := 0;
      For j := 0 To high(Comments) Do Begin
        If Comments[j].Filename = AllFiles[i].Filename Then inc(n);
      End;
      Risk := CheckUnit(AllFiles[i], length(Relations.UsedByList[i]), n, Project);
      If length(Risk.Reasons) = 0 Then Continue;
      Risk.Id := 'unit|' + Key;
      Risk.Name := 'Unit ' + AllFiles[i].UnitName;
      Risk.UnitName := AllFiles[i].UnitName;
      Risk.Filename := AllFiles[i].Filename;
      Risk.Line := -1;
      Risk.UsedBy := length(Relations.UsedByList[i]);
      Append(Risk);
    End;
    // 3. Die Zyklen, diese gehören zu keiner einzelnen Unit
    For i := 0 To high(Relations.Cycles) Do Begin
      n := -1;
      CycleNames.Clear;
      For j := 0 To high(Relations.Cycles[i]) Do Begin
        k := Relations.Cycles[i][j];
        CycleNames.Add(AllFiles[k].UnitName);
        // Der User landet beim Öffnen in der am meisten benutzten Unit
        If InScope[k] And ((n = -1) Or (length(Relations.UsedByList[k]) > length(Relations.UsedByList[n]))) Then n := k;
      End;
      If n = -1 Then Continue;
      CycleNames.StrictDelimiter := true;
      CycleNames.Delimiter := ',';
      CycleNames.QuoteChar := #0;
      Risk := Default(TRisk);
      Risk.Kind := rkCycle;
      Risk.Id := 'cycle|' + lowercase(CycleNames.DelimitedText);
      Risk.UnitName := AllFiles[n].UnitName;
      Risk.Filename := AllFiles[n].Filename;
      Risk.Line := -1;
      Risk.Name := 'Cycle: ';
      For j := 0 To min(CycleNames.Count, 6) - 1 Do Begin
        If j > 0 Then Risk.Name := Risk.Name + ', ';
        Risk.Name := Risk.Name + CycleNames[j];
      End;
      If CycleNames.Count > 6 Then Risk.Name := Risk.Name + ', ...';
      Risk.UsedBy := CycleNames.Count;
      Key := format('%d units use each other', [CycleNames.Count]);
      If CycleNames.Count > 5 Then Begin
        AddReason(Risk, rlHigh, Key, 'Move shared code into a unit that uses none of the others.');
      End
      Else Begin
        AddReason(Risk, rlModerate, Key, 'Move shared code into a unit that uses none of the others.');
      End;
      Append(Risk);
    End;
  Finally
    Wanted.Free;
    Ids.Free;
    CycleNames.Free;
  End;
  setlength(result, Count);
  For i := 0 To high(Accepted) Do Begin
    For j := 0 To high(result) Do Begin
      If (result[j].Id = Accepted[i].Id) And (ord(result[j].Level) <= Accepted[i].Level) Then Begin
        result[j].Accepted := true;
        result[j].AcceptReason := Accepted[i].Reason;
      End;
    End;
  End;
  Sort(0, high(result));
End;

End.
