(*
This Package is oriented to the PrettyFormat Package.

But Imports the delforex library aviable for Delphi 5 - X

Import Written by : Corpsman
Support : www.Corpsman.de
*)

Unit delforsource;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, LCLtype, delfortypes;

Procedure PrettyPrintFile(Sender: TObject);
Function DefaultSettings: TSettings;

Procedure Register;

Implementation

Uses LazIDEIntf, menuintf, idecommands, srceditorintf, synedit, delforinterf, dialogs // Ausgabe der Fehlermeldung
  , Fileutil, LazFileUtils, lazutf8
  ;

{$IF Declared(TSourceEditorFormatter)}
Type
  TDelforSourceFormatter = Class(TSourceEditorFormatter)
  Public
    Function HandlesEditor(aSrcEdit: TSourceEditorInterface): Boolean; Override;
    Procedure FormatSource(aSrcEdit: TSourceEditorInterface; aSelectionOnly: Boolean); Override;
  End;
{$ENDIF}

Const
  SCmdPFFile = 'PrettyFormatFile';
  SCatFormatting = 'Formatting';

Resourcestring
  SDescrPFFile = 'Pretty-Format File';
  SDescrFormatting = 'Formatting commands';
  SFormatError = 'Delfor could not format the source file.';
  SFormatChangedCode = 'Delfor would change the code in line %d, the source file is left unchanged.';

Procedure Register;
Var
  Key: TIDEShortCut;
  CmdFormatFile: TIDECommand;
  Cat: TIDECommandCategory;
Begin
  Cat := IDECommandList.CreateCategory(Nil,
    SCatFormatting,
    SDescrFormatting,
    IDECmdScopeSrcEditOnly);
  {$IF Declared(TSourceEditorFormatter)}
  Key := IDEShortCut(VK_UNKNOWN, []);
  SourceEditorManagerIntf.RegisterFormatter(
    TDelforSourceFormatter.Create(SourceEditorManagerIntf));
  {$ELSE}
  Key := IDEShortCut(VK_D, [SSctrl], VK_UNKNOWN, []);
  {$ENDIF}
  CmdFormatFile := RegisterIDECommand(Cat,
    SCmdPFFile,
    SDescrPFFile,
    Key, Nil, @PrettyPrintFile);
  RegisterIDEMenuCommand(SrcEditSubMenuRefactor,
    SCmdPFFile,
    SDescrPFFile,
    Nil, Nil, CmdFormatFile);
  RegisterIDEMenuCommand(itmSourceBlockActions,
    SCmdPFFile,
    SDescrPFFile,
    Nil, Nil, CmdFormatFile);
End;

Procedure LoadSettins(Const Settings: PSettings);
Var
  s: String;
  F: Tfilestream;
Begin
  s := IncludeTrailingPathDelimiter(LazarusIDE.GetPrimaryConfigPath) + 'delforlaz.cfg';
  If FileExistsutf8(s) Then Begin
    f := TFilestream.create(utf8tosys(s), fmopenread);
    f.read(Settings^, sizeof(TSettings));
    f.free;
  End
  Else Begin
    showmessage('You are using delforlaz for the first time.'#13 +
      'The component loads default values and will save them to :'#13#13 +
      s + #13#13 +
      'Please use the setup dialog to create your own config file.');
    Settings^ := DefaultSettings;
    f := TFilestream.create(utf8tosys(s), fmOpenWrite Or fmCreate);
    f.Write(Settings^, sizeof(TSettings));
    f.free;
  End;
End;

Procedure FormatFile(E: TSourceEditorInterface);
Var
  cursors: Array Of Record // Da Fenster auch Geklont werden können, speichern wir alle Cursorpos und Topline
    Cursorpos: TPoint;
    TopLine: Integer;
  End;
  i: Integer;
  Settings: TSettings;
  Text, NewText: String;
  ErrorLine: Integer;
  Formatted: Boolean;
Begin
  If (E = Nil) Or E.ReadOnly Then Exit;
  Text := E.Lines.Text;
  If Text = '' Then Exit;
  UniqueString(Text); // Delfor temporarily writes into its input buffer.
  // Speichern des Aktuellen Cursors
  i := SourceEditorManagerIntf.SourceEditorCount;
  setlength(cursors, i);
  For i := 0 To High(cursors) Do Begin
    cursors[i].Cursorpos := SourceEditorManagerIntf.SourceEditors[i].CursorTextXY;
    cursors[i].TopLine := SourceEditorManagerIntf.SourceEditors[i].TopLine;
  End;
  Settings := DefaultSettings;
  LoadSettins(@Settings);
  Formatter_Create;
  Try
    Try
      Formatter_SetTextStr(PChar(Text));
      Formatted := Formatter_Parse(@Settings, SizeOf(Settings));
    Except
      On EFormatException Do // e.g. a line is too long
        Formatted := False;
    End;
    If Not Formatted Then Begin
      MessageDlg(SFormatError, mtError, [mbOK], 0);
      Exit;
    End;
    NewText := String(Formatter_GetTextStr);
    ErrorLine := Formatter_Compare(PChar(E.Lines.Text), PChar(NewText));
    If ErrorLine <> 0 Then Begin
      MessageDlg(Format(SFormatChangedCode, [ErrorLine]), mtError, [mbOK], 0);
      Exit;
    End;
    E.ReplaceLines(0, E.LineCount, NewText, True);
  Finally
    Formatter_Destroy;
  End;
  // Setzen der Cursor Pos
  For i := 0 To High(cursors) Do Begin
    SourceEditorManagerIntf.SourceEditors[i].CursorTextXY := cursors[i].Cursorpos;
    SourceEditorManagerIntf.SourceEditors[i].TopLine := cursors[i].TopLine;
  End;
End;

Procedure PrettyPrintFile(Sender: TObject);
Begin
  If SourceEditorManagerIntf <> Nil Then
    FormatFile(SourceEditorManagerIntf.ActiveEditor);
End;

{$IF Declared(TSourceEditorFormatter)}
Function TDelforSourceFormatter.HandlesEditor(aSrcEdit: TSourceEditorInterface): Boolean;
Var
  Ext: String;
Begin
  Ext := LowerCase(ExtractFileExt(aSrcEdit.FileName));
  Result := (Ext = '.pas') Or (Ext = '.pp') Or (Ext = '.p')
    Or (Ext = '.lpr') Or (Ext = '.inc') Or (Ext = '.dpr');
End;

Procedure TDelforSourceFormatter.FormatSource(aSrcEdit: TSourceEditorInterface;
  aSelectionOnly: Boolean);
Begin
  // Delfor needs the surrounding Pascal syntax and always formats the whole file.
  FormatFile(aSrcEdit);
End;
{$ENDIF}

Function DefaultSettings: TSettings;
Begin
  With result Do Begin
    ShortCut := 0;
    WrapLines := False;
    WrapPosition := 81;
    AlignCommentPos := 40;
    AlignComments := False;
    AlignVarPos := 20;
    AlignVar := False;
    SpaceEqualOper := spBoth;
    SpaceOperators := spBoth;
    SpaceColon := spAfter;
    SpaceComma := spAfter;
    SpaceSemiColon := spAfter;
    SpaceLeftBr := spNone;
    SpaceRightBr := spNone;
    SpaceLeftHook := spNone;
    SpaceRightHook := spNone;
    ReservedCase := rfLowerCase;
    StandDirectivesCase := rfLowerCase;
    ChangeIndent := True;
    indentBegin := False;
    IndentComments := False;
    IndentCompDirectives := False;
    IndentTryElse := False;
    IndentCaseElse := False;
    FeedAfterThen := False;
    ExceptSingle := False;
    FeedElseIf := False;
    FeedEachUnit := False;
    NoFeedBeforeThen := False;
    NoIndentElseIf := False;
    FeedAfterVar := False;
    FeedBeforeEnd := False;
    FeedRoundBegin := UnChanged;
    FeedAfterSemiColon := False;
    FillNewWords := fmUnchanged;
    IndentTry := False;
    UpperCompDirectives := True;
    UpperNumbers := True;
    SpacePerIndent := 2;
    BlankProc := True;
    RemoveDoubleBlank := False;
    BlankSubProc := False;
    SupportCOperands := False;
    IdentifierCaseing := idUnchanged;
    StrCopy(StartCommentOut, '{(*}');
    StrCopy(EndCommentOut, '{*)}');
  End;
End;

End.

