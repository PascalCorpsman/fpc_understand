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
Unit ufpcparser;

{$MODE ObjFPC}{$H+}

Interface

Uses
  classes, SysUtils, upascallexer;

Const
  LookbackCnt = 32; // Speichert die Historie der letzten "X" geparsten Tokens, 32 ist dabei ein empirisch ermittelter Wert.

Type

  TProcInfo = Record
    Method: String; // Procedure / Function / Constructor / Destructor
    ClassName: String; // Kann auch gerne "leer" sein, wenn die Function / Procedur in keiner Klasse enthalten ist
    Name: String; // Der Eigentliche Name der Methode
    CC: integer; // Die Zyklomatische Komplexität der jeweiligen Function / Procedur
    CaseCC: integer; // Die Zyklomatische Komplexität der jeweiligen Function / Procedur nur durch "Switch" Cases
    LineInFile: Integer; // Die Zeile in der das Schlüsselwort "Procedure" / "Funktion" Steht
    BeginLineInFile: Integer; // Die Zeile in der der Quellcode tatsächlich begint
    EndLineInFile: integer; // Die Zeile in der das schließende End der Funktion Steht.
    Filename: String; // Die Quelldatei in der die Funktion steht
    // Da könnte man auch noch verwursten, welche anderen Methoden diese Methode so aufruft..
    IdentifierList: Array Of String;
    IdentifierListCnt: integer;
  End;

  TProcInfos = Array Of TProcInfo;

  TClassInfo = Record
    Name: String; // Name der Klasse
    Parents: Array Of String; // Von Wem wird die Klasse abgeleitet ? (das sind mehrere da es ja auch Interfaces gibt) = Nil -> TObject
    LineInFile: integer; // Die 1. Implementierung, das ist dann ggf auch eine Forwärtsdeklaration, wenn man das anders will kann man das in  AddClassToClassList machen und der Doppelte überschreibt dann die Line
    isInterface: Boolean; // Wenn True, dann ist es keine Klasse sondern ein Interface!
  End;

  TFileInfo = Record
    NumberofCommentLines: integer;
    NumberOfCodeLines: Integer;
    NumberOfEmptyLines: integer;
    NumberOfTotalLines: integer;
    aClasses: Array Of TClassInfo; // Alle Klassen in dieser Datei
    aUses: Array Of String; // Alle Uses oberhalb von Implementation
    aImplementationUses: Array Of String; // Alle "Uses" unterhalb von Implementation
    // Noch Mehr
  End;

  TState = (
    sIdle // Top Level Ebene hier kann "alles" gefunden werden
    , sInClassStart // Wir haben "= class" gefunden -> Entscheiden ob wir das interface einer Klasse einlesen oder nur ne Forwärtsdeclaration
    , sInInterfaceStart // Wir haben "= interface" gefunden -> Entscheiden ob wir das interface einer Klasse einlesen oder nur ne Forwärtsdeclaration
    , sInParams // Wir werten "Parameter" einer Funktion / Klasse irgendwas aus -> wir ignorieren alles bis zum Passenden ) und gehen in den Vorherigen State zurück
    , sInClassParents // Scan der Parents Kommaliste einer Klasse (Normalerweise nur 1 + ggf interfaces)
    , sInInterfaceParents // Scan der Parents Kommaliste einer Klasse (Normalerweise nur interfaces)
    , sInInterfaceGUID // Liest die GUID des Interfaces "weg"
    , sInClassInterface // Wir Parsen ein "echtes" Klassen Interface -> Skip bis "end;"
    , sInInterfaceInterface // Wir Parsen ein "echtes" Klassen Interface -> Skip bis "end;"
    , sParseFunProcName // Einlesen der Aktuellen Funktion
    , sInFunProc // Das eigentliche Messen der CC in der gefundenen Methode (inklusive der CC aller genesteten Methoden)
    , sScanIfComplexity // Scant den Teil zwischen "if" und "Then"
    , sScanUses // Liest einen Uses Teil ein.
    , sInRecord // Wir Parsen einen Record / Object auf Top Level Ebene -> Skip bis zum passenden "end" (deren Methoden Deklarationen sind keine Implementierungen)
    );


  TLookBack = Record // Rückblick auf die "Letzten" gesehenen Tokens
    // LookbackStr: String; // Debug
    LookbackPtr: integer;
    Lookback: Array[0..LookbackCnt - 1] Of TToken;
  End;

  TCheckCanceledEvent = Function(): Boolean Of Object;

  { TFPCParser }

  TFPCParser = Class
  private
    UsesMerge: Boolean; // True, wenn eine Uses der Form "blub.Blab" ist
    aClassindex: integer; // Der Index der Klasse die gerade geparst wird in fFileInfo.aClasses
    LoockBack: TLookBack;
    fFileInfo: TFileInfo;
    Infos: TProcInfos;
    aProcInfo: TProcInfo;
    Counter: integer;
    PrevState: TState;
    State: TState;
    lastCodeLine, lastCommentLine: integer;
    BelowImplementation: Boolean;
    InClassDefinition: Boolean;
    Filename: String;
    ParseInternal: Integer; // Zähler der innerhalb einer Funktion / Procedure mitzählt ob wir eine genestete Funktion und oder einen Datentyp haben
    InCaseCounter: integer;
    ParseFunctionBody: Boolean; // True, wenn wir in einer Funktion "Parsen", genestete funktionen werden übersprungen
    InFunctionHeader: Boolean; // True, von "Procedure" bis zum ersten Var, Const, Begin, ... nur dort sind "external" und "forward" keine normalen Bezeichner
    InAsm: Boolean; // True, wenn wir innerhalb eines asm Blocks sind
    IsProgram: Boolean; // True, wenn die Datei keine Unit ist -> es gibt kein "Implementation"
    FirstToken: Boolean; // True, bis das 1. "echte" Token gesehen wurde
    NestedClassStart: Boolean; // True, direkt nach "= class" innerhalb eines Klassen Interfaces
    ParenDepth: Integer; // Anzahl der gerade offenen runden Klammern
    NameDepth: Integer; // Anzahl der gerade offenen spitzen Klammern in einem Methodennamen (TFoo<T>.Bar)
    RecordCounter: integer; // Verschachtelungstiefe von Records innerhalb von Funktionen
    SkipDepth: integer; // <> 0, wenn der Teil zwischen {$ELSE} und {$ENDIF} übersprungen wird
    fLastError: String;
    fSearchpaths: TStringlist; // Temporäre Liste die Während ParseFile zum auflösen von Dateipfaden genutzt wird
    fIncludeCache: TStringList; // "Name=Datei" der bereits in den Suchpfaden gesuchten Include Dateien, auch der nicht gefundenen
    fIncludeCachePaths: String; // Die Suchpfade zu denen fIncludeCache gehört
    Procedure OnHandleToken(Sender: TObject; Const Token: TToken);
    Procedure AddClassToClassList(Const aToken: TToken);
    Procedure AddInterfaceToClassList(Const aToken: TToken);
    Procedure AddParent(Const Token: TToken); // Fügt der Klasse aClassindex einen Vorfahren / ein Interface hinzu

    Procedure InitLookback();
    Procedure PushLookback(Value: TToken);
    Function Last(Index: Integer): TToken; // 0 = der Letzte, 1 = der Vorletzte ...
    Function LastDeclaredName(): TToken; // Der Bezeichner links vom letzten "=", auch wenn dieser Generisch ist

    Function OnResolveFileRequest(Sender: TObject; aFilename: String): String;
  public
    OnCheckCanceled: TCheckCanceledEvent; // Optional, bei True wird die Suche nach Include Dateien abgebrochen (das Ergebnis ist dann unbrauchbar)

    Property ProcInfos: TProcInfos read Infos;
    Property FileInfo: TFileInfo read fFileInfo;
    Property LastError: String read fLastError; // Die Fehlermeldung, wenn ParseFile False zurück gibt
    Constructor Create(); virtual;
    Destructor Destroy(); override;
    Function ParseFile(aFilename: String; Searchpaths: TStringlist): Boolean;
  End;

Implementation

Uses FileUtil, LazFileUtils, math;

Procedure Nop(); // Nur zum Debuggen
Begin

End;

Constructor TFPCParser.Create();
Begin
  Inherited Create();
  fIncludeCache := TStringList.Create;
  fIncludeCache.CaseSensitive := true;
  fIncludeCache.UseLocale := false;
  fIncludeCache.Sorted := true;
End;

Destructor TFPCParser.Destroy();
Begin
  fIncludeCache.Free;
  Inherited Destroy;
End;

Procedure TFPCParser.OnHandleToken(Sender: TObject; Const Token: TToken);
Var
  i: Integer;
  s: String;
Begin
  If (lastCodeLine <> Token.ParsedLine) And (Token.Kind <> tkComment) Then Begin
    lastCodeLine := Token.ParsedLine;
    inc(fFileInfo.NumberOfCodeLines);
  End;
  If (lastCommentLine <> token.ParsedLine) And (token.Kind = tkComment) Then Begin
    lastCommentLine := token.ParsedLine;
    For i := 1 To length(token.Value) Do Begin
      If token.value[i] = #10 Then inc(fFileInfo.NumberofCommentLines);
    End;
    inc(fFileInfo.NumberofCommentLines);
  End;
  (* filter everything irrelevant out ;) *)
  s := lowercase(Token.Value);
  If (Token.Kind = tkCompilerDirective) Then Begin
    (*
     * {$IFDEF bla} .. {$ELSE} .. {$ENDIF} mitten in einer Funktion oder Klasse:
     * Würden beide Teile ausgewertet, dann passt z.b. die Anzahl der Begin nicht mehr zur Anzahl der End -> es zählt nur der 1. Teil
     *)
    If (pos('{$endif', s) = 1) Or (pos('{$ifend', s) = 1) Then Begin
      SkipDepth := max(0, SkipDepth - 1);
    End
    Else If (pos('{$if', s) = 1) Then Begin
      If SkipDepth > 0 Then inc(SkipDepth);
    End
    Else If (pos('{$else', s) = 1) Then Begin
      If (SkipDepth = 0) And (Not (State In [sIdle, sScanUses])) Then SkipDepth := 1;
    End;
  End;
  If (Token.Kind = tkComment) Or ((Token.Kind = tkString) And (state <> sInInterfaceGUID)) Or (Token.Kind = tkCompilerDirective) Then Exit;
  If (token.Kind = tkIdentifier) And (ParseFunctionBody) Then Begin
    aProcInfo.IdentifierList[aProcInfo.IdentifierListCnt] := Token.Value;
    inc(aProcInfo.IdentifierListCnt);
    If aProcInfo.IdentifierListCnt > high(aProcInfo.IdentifierList) Then Begin
      setlength(aProcInfo.IdentifierList, 2 * length(aProcInfo.IdentifierList));
    End;
  End;
  If SkipDepth > 0 Then exit;
  If FirstToken Then Begin
    FirstToken := false;
    IsProgram := s <> 'unit'; // Program, Library oder eine Datei ohne Kopf
  End;
  (*
   * Strategie:
   * 1. Suchen nach Schlüsselwort "Procedur" / "Funktion", dabei wissen ob wir gerade in einer Klassendeklaration sind und über oder unter "implementation"
   *
   *)
  If (token.Kind = tkKeyWord) And (s = 'implementation') Then Begin
    BelowImplementation := true;
    State := sIdle; // Egal was davor schief gelaufen ist, ab hier geht es sauber weiter.
  End;
  Case State Of
    sIdle: Begin
        (*
         * Wir suchen nach einem Text der Art
         * "= class"
         * -> Das ist dann die Deklaration einer Klasse
         * es gillt 2 Fälle zu unterscheiden
         * 1. Eine Klassen Forwärts deklaration -> Gleich wieder "Raus"
         * 2. Eine echte Klassen Deklaration -> Alles überlesen bis zum passenden "End;"
         *)
        If (Last(0).Value = '=') And (s = 'class') Then Begin
          State := sInClassStart;
          Counter := 0;
          AddClassToClassList(LastDeclaredName());
        End;
        If (Last(0).Value = '=') And ((s = 'interface') Or (s = 'dispinterface')) Then Begin
          State := sInInterfaceStart;
          AddInterfaceToClassList(LastDeclaredName());
        End;
        If (s = 'record') Or ((s = 'object') And ((Last(0).Value = '=') Or (lowercase(Last(0).Value) = 'packed'))) Then Begin
          State := sInRecord;
          Counter := 1;
        End;
        If BelowImplementation Or IsProgram Then Begin
          If ((s = 'procedure') Or (s = 'function') Or (s = 'constructor') Or (s = 'destructor') Or (s = 'operator'))
            And (Last(0).Value <> '=') And (Last(0).Value <> ':') And (lowercase(Last(0).Value) <> 'to') Then Begin // Procedure Typen und Variablen sind keine Methoden
            // We actually found a real Declaration of a Procedure / Function ;)
            state := sParseFunProcName;
            aProcInfo.LineInFile := Token.Line;
            aProcInfo.CC := 1;
            aProcInfo.CaseCC := 0;
            aProcInfo.ClassName := '';
            aProcInfo.Name := '';
            aProcInfo.Filename := Filename;
            aProcInfo.Method := Token.Value;
            aProcInfo.IdentifierListCnt := 0;
            aProcInfo.IdentifierList := Nil; // Die alte Liste gehört der letzten Methode
            setlength(aProcInfo.IdentifierList, 16);
            InCaseCounter := 0;
            NameDepth := 0;
          End;
        End;
        If s = 'uses' Then Begin
          UsesMerge := false;
          state := sScanUses;
        End;
      End;
    sScanUses: Begin
        Case lowercase(token.value) Of
          ';': State := sIdle;
          ',', 'in': Begin
              // Ignorieren wir, wir sind ja kein Syntaxchecker ;)
            End;
          '.': Begin // Es gibt so dinger wie Uses blub.blab;
              UsesMerge := true;
            End
        Else Begin
            If (token.Kind = tkKeyWord) Or (token.Kind = tkCompilerDirective) Or (token.Kind = tkOperator) Then Begin
              State := sIdle;
            End
            Else Begin
              If token.Kind <> tkString Then Begin // Der Dateiname zum "in" teil von "uses foo in 'Bar.pas';
                If BelowImplementation Then Begin
                  i := high(fFileInfo.aImplementationUses);
                  If UsesMerge Then Begin
                    fFileInfo.aImplementationUses[i] := fFileInfo.aImplementationUses[i] + '.';
                  End
                  Else Begin
                    setlength(fFileInfo.aImplementationUses, high(fFileInfo.aImplementationUses) + 2);
                    i := high(fFileInfo.aImplementationUses);
                    fFileInfo.aImplementationUses[i] := '';
                  End;
                  fFileInfo.aImplementationUses[i] := fFileInfo.aImplementationUses[i] + Token.Value;
                  UsesMerge := false;
                End
                Else Begin
                  i := high(fFileInfo.aUses);
                  If UsesMerge Then Begin
                    fFileInfo.aUses[i] := fFileInfo.aUses[i] + '.';
                  End
                  Else Begin
                    setlength(fFileInfo.aUses, high(fFileInfo.aUses) + 2);
                    i := high(fFileInfo.aUses);
                    fFileInfo.aUses[i] := '';
                  End;
                  fFileInfo.aUses[i] := fFileInfo.aUses[i] + Token.Value;
                  UsesMerge := false;
                End;
              End;
            End;
          End;
        End;
      End;
    sInClassStart: Begin
        If (Token.Value = '(') Then Begin // ggf. überlesen von "Parent"
          PrevState := State;
          State := sInClassParents;
          NameDepth := 0;
        End;
        If (token.Value = ';') Then State := sIdle; // War nur ne Classen Forwärts Deklaration
        If (s = 'of') Or (s = 'end') Then State := sIdle; // War nur ne Klassen Forwärts Deklaration, oder eine leere Klasse
        // class sealed, class abstract, class helper (siehe: https://www.freepascal.org/docs-html/ref/refse65.html#x125-14900010.2) -> da kommt ggf. noch der Parent
        If ((token.Kind = tkKeyWord) Or (token.Kind = tkIdentifier)) And (State = sInClassStart)
          And (s <> 'sealed') And (s <> 'abstract') And (s <> 'helper') Then Begin
          State := sInClassInterface;
          NestedClassStart := false;
          Counter := 1;
        End;
      End;
    sInInterfaceStart: Begin
        If (Token.Value = '(') Then Begin // ggf. überlesen von "Parent"
          PrevState := State;
          State := sInInterfaceParents;
          NameDepth := 0;
        End;
        If (Token.Value = '[') Then Begin // ggf. überlesen von "Parent"
          PrevState := State;
          State := sInInterfaceGUID;
        End;
        If (token.Value = ';') Or (s = 'end') Then Begin // War nur ne Interface Forwärts Deklaration, oder ein leeres Interface
          State := sIdle;
        End
        Else If ((token.Kind = tkKeyWord) Or (token.Kind = tkIdentifier)) Then Begin
          State := sInInterfaceInterface;
          NestedClassStart := false;
          Counter := 1;
        End;
      End;
    sInClassParents: Begin
        If (Token.Kind = tkOperator) And (Token.Value = ')') Then Begin
          State := PrevState;
        End;
        AddParent(Token);
      End;
    sInInterfaceParents: Begin
        If (Token.Kind = tkOperator) And (Token.Value = ')') Then Begin
          State := sInInterfaceStart;
        End;
        AddParent(Token);
      End;
    sInInterfaceGUID: Begin
        If (Token.Kind = tkOperator) And (Token.Value = ']') Then Begin
          State := sInInterfaceStart;
        End;
        If (Token.Kind = tkString) Then Begin
          // Todo: Theoretisch könnte man hier den String der die GUID ist auch irgendwie verarbeiten ..
        End;
      End;
    sInParams: Begin // Alles ignorieren bis zum passenden ")" und dann wieder zurück zu dem was wir waren.
        If Token.Value = '(' Then inc(ParenDepth);
        If (Token.Kind = tkOperator) And (Token.Value = ')') Then Begin
          dec(ParenDepth);
          If ParenDepth = 0 Then State := PrevState;
        End;
      End;
    sInRecord,
      sInInterfaceInterface,
      sInClassInterface: Begin
        If NestedClassStart Then Begin // Das Token nach dem "= class" einer genesteten Klasse
          If (Token.Value = '(') And (lowercase(Last(0).Value) = 'class') Then Begin
            PrevState := State;
            State := sInClassParents;
            NameDepth := 0;
          End
          Else Begin
            If (Token.Value = ';') Or (s = 'of') Then dec(Counter); // Nur eine Forwärts Deklaration, "class of" oder "class(Parent);" -> kein eigenes End
            NestedClassStart := false;
          End;
        End;
        If (s = 'record') Then Begin // Eine Record Definition innerhalb des Klassen Interfaces ..
          inc(Counter);
        End;
        If (Last(0).Value = '=') And (s = 'object') Then Begin // Eine Object Definition innerhalb eines Klassen Interfaces
          inc(Counter);
        End;
        If (Last(0).Value = '=') And (s = 'class') Then Begin // Eine weitere Klassen Definition innerhalb eines Klassen Interfaces
          AddClassToClassList(LastDeclaredName());
          inc(Counter);
          NestedClassStart := true;
        End;
        If (s = 'end') Then Begin
          dec(Counter);
          If Counter <= 0 Then Begin
            State := sIdle;
          End;
        End;
      End;
    sParseFunProcName: Begin
        (*
         * Nach dem Schlüsselwort Function / Procedure kann es wie folgt aussehen
           Procedure Blub;
           Procedure TForm.Blub;
           Procedure Blub();
           function Blub:<identifier>;
           Procedure TForm<T>.Blub;
           Operator + (a, b: TBlub) c: TBlub;
         *)
        If (Token.Value = '.') And (NameDepth = 0) Then Begin
          aProcInfo.ClassName := aProcInfo.Name;
        End
        Else If (aProcInfo.Name = '') Or (Last(0).Value = '.') Then Begin
          aProcInfo.Name := Token.Value;
          If Token.Value = ':' Then State := sIdle; // Eine Variable die "operator" heist
        End
        Else Begin
          Case Token.Value Of
            '<': inc(NameDepth);
            '>': dec(NameDepth);
            '(': Begin
                PrevState := sParseFunProcName;
                State := sInParams;
                ParenDepth := 1;
              End;
            ':', ';': If NameDepth <= 0 Then Begin
                State := sInFunProc;
                Counter := 0;
                ParseInternal := 0;
                ParenDepth := 0;
                RecordCounter := 0;
                InAsm := false;
                InFunctionHeader := true;
              End;
          End;
        End;
      End;
    sInFunProc: Begin
        (*
         * alles was sein eigenes "End" hat muss den Counter natürlich erhöhen ;)
         *)
        If RecordCounter > 0 Then Begin // Alles innerhalb eines Records ignorieren
          If s = 'record' Then inc(RecordCounter);
          If s = 'end' Then dec(RecordCounter);
          PushLookback(Token);
          exit;
        End;
        If InAsm Then Begin // In Assembler Blöcken gibt es nur das "End", aber kein @end
          If (s <> 'end') Or (Last(0).Value = '@') Then Begin
            PushLookback(Token);
            exit;
          End;
          InAsm := false;
        End;
        If InFunctionHeader And ((s = 'external') Or (s = 'forward')
          Or ((s = '(') And (lowercase(Last(0).Value) = 'inline'))) Then Begin // Nur eine Deklaration oder inline($..) Maschinencode, es kommt kein Begin .. End
          If ParseInternal = 0 Then Begin
            State := sIdle;
          End
          Else Begin
            dec(ParseInternal);
            dec(aProcInfo.CC);
          End;
          InFunctionHeader := false;
        End;
        If (ParenDepth = 0) And ((s = 'var') Or (s = 'const') Or (s = 'type') Or (s = 'label')) Then InFunctionHeader := false; // In Klammern sind es Parameter
        If (Counter = 0) And (s = 'record') Then Begin
          RecordCounter := 1;
        End;
        If ((s = 'procedure') Or (s = 'function'))
          And (Last(0).Value <> '=') And (Last(0).Value <> ':') And (lowercase(Last(0).Value) <> 'to') Then Begin // Procedure Typen und Variablen sind keine Methoden
          If Counter = 0 Then Begin // sonst eine Anonyme Methode, deren Begin .. End ist ein ganz normaler Block
            inc(ParseInternal);
            InFunctionHeader := true;
          End;
          inc(aProcInfo.CC); // Eine Genestete Methode erhöht auch !
        End;
        If (s = 'begin') Or (s = 'asm') Then Begin
          If (counter = 0) And (ParseInternal = 0) Then Begin
            ParseFunctionBody := true;
            aProcInfo.BeginLineInFile := Token.Line;
          End;
          InFunctionHeader := false;
          InAsm := s = 'asm';
          inc(Counter);
          If InCaseCounter > 0 Then inc(InCaseCounter);
        End;
        If s = 'try' Then Begin
          inc(Counter);
          If InCaseCounter > 0 Then inc(InCaseCounter);
        End;
        If s = 'case' Then Begin
          inc(InCaseCounter);
          inc(Counter);
        End;
        If s = '(' Then inc(ParenDepth);
        If s = ')' Then dec(ParenDepth);

        If (s = 'if') Then Begin
          inc(aProcInfo.CC);
          state := sScanIfComplexity;
        End;
        If (s = 'case') Then inc(aProcInfo.CC);
        (*
         * Wir dürfen nur die : zählen die zwischen Begin und End Stehen,
         * Da Counter mit dem 1, Begin steigt passt das dann. Und um die Genesteten auch korrekt zu
         * Berücksichtigen muss es ParseInternal sein.!
         * Innerhalb von Klammern ist es eine Formatangabe, z.b. Writeln(x: 3: 2)
         *)
        If (s = ':') And (InCaseCounter > 0) And (ParenDepth <= 0) Then Begin
          inc(aProcInfo.CaseCC);
          inc(aProcInfo.CC);
        End;
        If (s = 'while') Then inc(aProcInfo.CC);
        If (s = 'repeat') Then inc(aProcInfo.CC);
        If (s = 'for') Then inc(aProcInfo.CC);
        If (s = 'end') Then Begin
          If InCaseCounter > 0 Then dec(InCaseCounter);
          dec(Counter);
          If (Counter < 0) Then Begin // Ein "End" ohne "Begin" -> das war keine Methode
            State := sIdle;
          End;
          If (Counter = 0) Then Begin
            If (ParseInternal = 0) Then Begin
              // Geschafft speichern der Ergebnisse ;)
              aProcInfo.EndLineInFile := Token.Line;
              setlength(Infos, high(Infos) + 2);
              Infos[high(Infos)] := aProcInfo;
              State := sIdle;
              ParseFunctionBody := false;
            End;
            dec(ParseInternal);
          End;
        End;
      End;
    sScanIfComplexity: Begin
        If (s = 'then') Then State := sInFunProc;
        If (s = 'and') Then inc(aProcInfo.CC);
        If (s = 'or') Then inc(aProcInfo.CC);
      End;
  End;
  PushLookback(Token);
End;

Procedure TFPCParser.AddClassToClassList(Const aToken: TToken);
Var
  Name: String;
  i: Integer;
Begin
  name := LowerCase(aToken.Value);
  For i := 0 To high(fFileInfo.aClasses) Do Begin
    If lowercase(fFileInfo.aclasses[i].Name) = name Then Begin
      aClassindex := i;
      exit;
    End;
  End;
  setlength(fFileInfo.aClasses, high(fFileInfo.aClasses) + 2);
  fFileInfo.aClasses[high(fFileInfo.aClasses)].Name := aToken.Value;
  fFileInfo.aClasses[high(fFileInfo.aClasses)].LineInFile := aToken.Line;
  fFileInfo.aClasses[high(fFileInfo.aClasses)].Parents := Nil;
  fFileInfo.aClasses[high(fFileInfo.aClasses)].isInterface := false;
  aClassindex := high(fFileInfo.aClasses);
End;

Procedure TFPCParser.AddParent(Const Token: TToken);
Begin
  If Token.Value = '<' Then inc(NameDepth); // class(TList<TFoo>), TFoo ist kein Parent
  If Token.Value = '>' Then dec(NameDepth);
  If (token.Kind = tkOperator) Or (token.Kind = tkKeyWord) Or (NameDepth > 0) Then exit; // Keyword = "specialize"
  If (Last(0).Value <> '.') Or (Not assigned(fFileInfo.aClasses[aClassindex].Parents)) Then Begin // class(Forms.TForm), nur TForm ist das Parent
    setlength(fFileInfo.aClasses[aClassindex].Parents, high(fFileInfo.aClasses[aClassindex].Parents) + 2);
  End;
  fFileInfo.aClasses[aClassindex].Parents[high(fFileInfo.aClasses[aClassindex].Parents)] := Token.Value;
End;

Procedure TFPCParser.AddInterfaceToClassList(Const aToken: TToken);
Begin
  AddClassToClassList(aToken);
  fFileInfo.aClasses[aClassindex].isInterface := true;
End;

Procedure TFPCParser.InitLookback;
Var
  i: integer;
Begin
  LoockBack.LookbackPtr := 0;
  //  LoockBack.LookbackStr := ''; // Debug
  For i := 0 To high(LoockBack.Lookback) Do Begin
    LoockBack.Lookback[i].Value := '';
    LoockBack.Lookback[i].Line := 0;
    LoockBack.Lookback[i].Kind := tkComment;
  End;
End;

Procedure TFPCParser.PushLookback(Value: TToken);
//Var
//  i: Integer;
Begin
  LoockBack.Lookback[LoockBack.LookbackPtr] := Value;
  LoockBack.LookbackPtr := (LoockBack.LookbackPtr + 1) Mod LookbackCnt;
  //  LoockBack.LookbackStr := ''; // Debug
  //  For i := 1 To LookbackCnt Do Begin // Debug
  //    LoockBack.LookbackStr := LoockBack.Lookback[(LoockBack.LookbackPtr - i + LookbackCnt) Mod LookbackCnt].Value + ' ' + LoockBack.LookbackStr; // Debug
  //  End; // Debug
End;

Function TFPCParser.Last(Index: Integer): TToken;
Begin
  result := LoockBack.Lookback[(LoockBack.LookbackPtr - Index - 1 + 2 * LookbackCnt) Mod LookbackCnt];
End;

Function TFPCParser.LastDeclaredName(): TToken;
Var
  i: Integer;
Begin
  result := Last(1);
  If result.Value <> '>' Then exit;
  // generic TFoo<T> = class, oder im Delphi Mode TFoo<T> = class
  For i := 2 To LookbackCnt - 2 Do Begin
    If Last(i).Value = '<' Then Begin
      result := Last(i + 1);
      exit;
    End;
  End;
End;

Function TFPCParser.OnResolveFileRequest(Sender: TObject; aFilename: String
  ): String;

  Function FindIn(Const Path: String): String;
  Const
    DefaultExtensions: Array[0..3] Of String = ('', '.inc', '.pp', '.pas'); // {$I bla} ohne Endung
  Var
    i: Integer;
  Begin
    result := '';
    For i := 0 To high(DefaultExtensions) Do Begin
      If (i > 0) And (ExtractFileExt(aFilename) <> '') Then exit;
      result := FindDiskFileCaseInsensitive(ResolveDots(IncludeTrailingPathDelimiter(Path) + aFilename + DefaultExtensions[i]));
      If (result <> '') And FileExists(result) Then exit;
      result := '';
    End;
  End;

Var
  i: Integer;
  key: String;
Begin
  aFilename := GetForcedPathDelims(aFilename);
  // Der Compiler sucht auch zuerst im Verzeichnis der Datei die das {$I ..} beinhaltet
  result := FindIn(ExtractFilePath(Filename));
  If (result <> '') Or (Not assigned(fSearchpaths)) Then exit;
  // Die Suche in den Suchpfaden hängt nur vom Namen ab, bei vielen Ordnern würde sie sonst länger dauern als das Parsen
  key := aFilename + '=';
  fIncludeCache.Find(key, i);
  If (i < fIncludeCache.Count) And (copy(fIncludeCache[i], 1, length(key)) = key) Then Begin
    result := copy(fIncludeCache[i], length(key) + 1, length(fIncludeCache[i]));
    exit;
  End;
  For i := 0 To fSearchpaths.Count - 1 Do Begin
    // Bei vielen Suchpfaden auf einem langsamen Laufwerk dauert das mehrere Sekunden
    If assigned(OnCheckCanceled) And OnCheckCanceled() Then exit;
    result := FindIn(fSearchpaths[i]);
    If result <> '' Then break;
  End;
  fIncludeCache.Add(key + result);
End;

Function TFPCParser.ParseFile(aFilename: String; Searchpaths: TStringlist
  ): Boolean;
Var
  Lexer: TpascalLexer;
Begin
  result := false;
  Infos := Nil;
  fFileInfo.NumberofCommentLines := 0;
  fFileInfo.NumberOfCodeLines := 0;
  fFileInfo.NumberOfEmptyLines := 0;
  fFileInfo.NumberOfTotalLines := 0;
  fFileInfo.aClasses := Nil;
  fFileInfo.aUses := Nil;
  fFileInfo.aImplementationUses := Nil;
  fSearchpaths := Searchpaths;
  If assigned(Searchpaths) And (Searchpaths.Text <> fIncludeCachePaths) Then Begin
    fIncludeCache.Clear;
    fIncludeCachePaths := Searchpaths.Text;
  End;
  fLastError := '';
  ParseFunctionBody := false;
  UsesMerge := false;
  FirstToken := true;
  IsProgram := false;
  NestedClassStart := false;
  Counter := 0;
  InCaseCounter := 0;
  ParseInternal := 0;
  SkipDepth := 0;
  lexer := TpascalLexer.Create();
  Try
    lexer.OnHandleToken := @OnHandleToken;
    lexer.OnResolveFileRequest := @OnResolveFileRequest;
    BelowImplementation := false;
    InClassDefinition := false;
    State := sIdle;
    Filename := aFilename;
    InitLookback();
    lastCodeLine := -1;
    lastCommentLine := -1;
    lexer.LexFile(aFilename);
    fFileInfo.NumberOfTotalLines := max(0, lexer.TotalParsedLineCount - 1);
    fFileInfo.NumberOfEmptyLines := lexer.EmptyLineCount;
    result := true;
  Except
    On e: Exception Do Begin
      fLastError := e.Message;
    End;
  End;
  lexer.free;
  fSearchpaths := Nil;
End;

End.

