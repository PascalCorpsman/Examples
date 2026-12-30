(*
  Modified by Corpsman, to Support Lazarus Linux. 01.09.2009
*)
Unit delforinterf;

{$IFDEF FPC}
{$MODE Delphi}
{$ENDIF}

Interface

Uses Classes, delfortypes;

Procedure Formatter_Destroy;
Procedure Formatter_Create;
Procedure Formatter_LoadFromFile(AFileName: PChar; ASettings: PSettings;
  SizeOfSettings: Integer);
Procedure Formatter_LoadFromList(AList: TStringList; ASettings: PSettings;
  SizeOfSettings: Integer);
Function Formatter_Parse(ASettings: PSettings; SizeOfSettings: Integer): Boolean;
Procedure Formatter_Clear;
Procedure Formatter_WriteToFile(AFileName: PChar);
Function Formatter_GetTextStr: PChar;
Procedure Formatter_SetTextStr(AText: PChar);
Procedure Formatter_SetOnProgress(AOnProgress: TProgressEvent);
Procedure Formatter_LoadCapFile(ACapFile: PChar);
Procedure Formatter_SaveCapFile(ACapFile: PChar);
Function Formatter_Version: Integer;

(*
 * Checks if two sourcecodes only differ in spaces, line breaks and upper / lower case
 * Result = 0, if so, otherwise the line in AOldText with the first difference.
 *)
Function Formatter_Compare(AOldText, ANewText: PChar): Integer;

Implementation

Uses SysUtils, delforengine;

Procedure Formatter_Destroy;
Begin
  DelforParser.Free;
  DelforParser := Nil;
End;

Procedure Formatter_Create;
Begin
  If assigned(DelforParser) Then DelforParser.free;
  DelforParser := TDelforParser.Create;
End;

Procedure CopySettings(ASettings: PSettings; SizeOfSettings: Integer);
Var
  TheSettings: TSettings;
Begin
  {Some measures to improve future compatibility}
  If SizeOfSettings < SizeOf(TSettings) Then Begin
    FillChar(TheSettings, sizeof(TheSettings), 0);
    Move(ASettings^, TheSettings, SizeOfSettings);
    DelforParser.Settings := TheSettings;
  End
  Else
    DelforParser.Settings := ASettings^;
End;

Procedure Formatter_LoadFromFile(AFileName: PChar; ASettings: PSettings;
  SizeOfSettings: Integer);
Begin
  CopySettings(ASettings, SizeOFSettings);
  DelforParser.LoadFromFile(AFileName);
End;

Procedure Formatter_LoadFromList(AList: TStringList; ASettings: PSettings;
  SizeOfSettings: Integer);
Begin
  CopySettings(ASettings, SizeOFSettings);
  DelforParser.LoadFromList(AList);
End;

Function Formatter_Parse(ASettings: PSettings; SizeOfSettings: Integer): Boolean;
Begin
  CopySettings(ASettings, SizeOFSettings);
  Result := DelforParser.Parse;
End;

Procedure Formatter_Clear;
Begin
  DelforParser.Clear;
End;

Procedure Formatter_WriteToFile(AFileName: PChar);
Begin
  DelforParser.WriteToFile(AFileName);
End;

Function Formatter_GetTextStr: PChar;
Begin
  Result := DelforParser.Text;
End;

Procedure Formatter_SetTextStr(AText: PChar);
Begin
  DelforParser.Text := AText;
End;

Procedure Formatter_SetOnProgress(AOnProgress: TProgressEvent);
Begin
  DelforParser.OnProgress := AOnProgress;
End;

Procedure Formatter_LoadCapFile(ACapFile: PChar);
Begin
  DelforParser.LoadCapFile(ACapFile)
End;

Procedure Formatter_SaveCapFile(ACapFile: PChar);
Begin
  DelforParser.SaveCapFile(ACapFile)
End;

Function Formatter_Version: Integer;
Begin
  Result := CurrentDllVersion;
  {Change this version number only if the new version
  is not backwards compatible}
End;

Type
  TScanner = Record
    P: PChar; // Actual position
    Line: Integer; // Line of P
    Token: String; // Last read token, '' = end of text
    TokenLine: Integer;
  End;

(*
 * Comments = False : reads the next token of the code (inclusive compiler directives)
 *            True  : reads the next comment
 * The comments are compared separately, because the formatter is allowed to move a "// comment"
 * behind the following "begin" and to convert it to "{// comment}"
 *)
Procedure NextToken(Var Scanner: TScanner; Comments: Boolean);
Const
  WordChars = ['0'..'9', 'A'..'Z', 'a'..'z', '_', '#', '$', '%', '&', #128..#255];
Var
  Start: PChar;
  IsComment, IsDirective: Boolean;
  i, j: Integer;
Begin
  With Scanner Do
    Repeat
      While P^ In [#1..' '] Do Begin
        If P^ = #10 Then inc(Line);
        inc(P);
      End;
      Start := P;
      TokenLine := Line;
      IsComment := False;
      IsDirective := False;
      If P^ = '{' Then Begin
        IsDirective := P[1] = '$';
        IsComment := Not IsDirective;
        While Not (P^ In [#0, '}']) Do
          inc(P);
        If P^ <> #0 Then inc(P);
      End
      Else If (P^ = '(') And (P[1] = '*') Then Begin
        IsComment := True;
        inc(P, 2);
        While (P^ <> #0) And Not ((P^ = '*') And (P[1] = ')')) Do
          inc(P);
        If P^ <> #0 Then inc(P, 2);
      End
      Else If (P^ = '/') And (P[1] = '/') Then Begin
        IsComment := True;
        While Not (P^ In [#0, #10, #13]) Do
          inc(P);
      End
      Else If P^ = '''' Then Begin
        inc(P);
        While Not (P^ In [#0, #10, #13, '''']) Do
          inc(P);
        If P^ = '''' Then inc(P);
      End
      Else If P^ In WordChars Then Begin
        While P^ In WordChars Do
          inc(P);
      End
      Else If ((P[1] = '=') And (P^ In [':', '<', '>', '+', '-', '*', '/'])) Or
        ((P^ = '<') And (P[1] In ['<', '>'])) Or ((P^ = '>') And (P[1] = '<')) Or
        ((P^ = '.') And (P[1] = '.')) Or ((P^ = '*') And (P[1] = '*')) Then
        inc(P, 2)
      Else If P^ <> #0 Then
        inc(P);
      SetString(Token, Start, P - Start);
      If IsComment Or IsDirective Then Begin
        // spaces, line breaks and the kind of the brackets do not matter
        j := 0;
        For i := 1 To Length(Token) Do Begin
          If Token[i] = #10 Then inc(Line);
          If Not (Token[i] In [#1..' ', '{', '}', '(', ')', '*', '/']) Then Begin
            inc(j);
            Token[j] := Token[i];
          End;
        End;
        SetLength(Token, j);
        If IsDirective Then Token := LowerCase(Token);
      End
      Else If (Token <> '') And (Token[1] <> '''') Then
        Token := LowerCase(Token);
    Until (P = Start) Or ((IsComment = Comments) And (Token <> ''));
End;

Function Formatter_Compare(AOldText, ANewText: PChar): Integer;
Var
  OldScanner, NewScanner: TScanner;
  Comments: Boolean;
Begin
  Result := 0;
  For Comments := False To True Do Begin
    OldScanner.P := AOldText;
    OldScanner.Line := 1;
    NewScanner.P := ANewText;
    NewScanner.Line := 1;
    Repeat
      NextToken(OldScanner, Comments);
      NextToken(NewScanner, Comments);
      If OldScanner.Token <> NewScanner.Token Then Begin
        Result := OldScanner.TokenLine;
        Exit;
      End;
    Until OldScanner.Token = '';
  End;
End;

End.

