(******************************************************************************)
(* Animation Editor                                                ??.??.???? *)
(*                                                                            *)
(* Version     : 0.12                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Graphikal frontend to create and use TAnimation              *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: none                                                         *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - Unterstützen FrameOffset                              *)
(*                      Kleinere Optische Korrekturen                         *)
(*               0.03 - Optische Preview der Winkel                           *)
(*                      FIX AV on Close                                       *)
(*               0.04 - Anzeigen Preview Image                                *)
(*               0.05 - Automatisches vorschlagen Renderwidth / Height        *)
(*                      Automatisches übernehmen von Abgeleiteten Graphik-    *)
(*                      daten                                                 *)
(*               0.06 - FIX: Name der Sprites wurde bei Änderung nicht        *)
(*                           gespeichert                                      *)
(*                      FIX: Rendering unter Linux kaputt                     *)
(*                      FIX: div by 0 Error                                   *)
(*               0.07 - FIX: off by 1 error by defining Framecount via mouse  *)
(*                      Remove unused subimages                               *)
(*               0.08 - ADD: drop .ani files on app                           *)
(*               0.09 - FIX: Preview image was not correct                    *)
(*               0.10 - ADD: swap to shader mode                              *)
(*               0.11 - ADD: enable MCP support                               *)
(*               0.12 - FIX: select frame by mouse if the subrectangle does   *)
(*                           not start at 0,0                                 *)
(*                      FIX: refresh preview after remove unused subimages    *)
(*                      FIX: ask for saving if only the angle offset changed  *)
(*                                                                            *)
(******************************************************************************)

Unit Unit1;

{$MODE objfpc}{$H+}
{$DEFINE DebuggMode}

Interface

Uses
  Classes, SysUtils, FPImage, FileUtil, LResources, Forms, Controls, Graphics,
  Dialogs, ExtCtrls, StdCtrls, Menus, ExtDlgs, OpenGlcontext, lNetComponents,
  (*
   * Kommt ein Linkerfehler wegen OpenGL dann: sudo apt-get install freeglut3-dev
   *)
  dglOpenGL // see https://github.com/PascalCorpsman/Examples#dependencies
  , uopengl_graphikengine // see https://github.com/PascalCorpsman/Examples/tree/master/OpenGL
  , uopengl_animation // see https://github.com/PascalCorpsman/Examples/tree/master/OpenGL
  , umcp_server
  ;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Button6: TButton;
    Button7: TButton;
    Button8: TButton;
    Button9: TButton;
    CheckBox1: TCheckBox;
    CheckBox2: TCheckBox;
    ColorDialog1: TColorDialog;
    Edit1: TEdit;
    Edit10: TEdit;
    Edit11: TEdit;
    Edit12: TEdit;
    Edit13: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Edit5: TEdit;
    Edit6: TEdit;
    Edit7: TEdit;
    Edit8: TEdit;
    Edit9: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    Image1: TImage;
    Label1: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    Label13: TLabel;
    Label14: TLabel;
    Label15: TLabel;
    Label16: TLabel;
    Label17: TLabel;
    Label18: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    ListBox1: TListBox;
    LTCPComponent1: TLTCPComponent;
    MainMenu1: TMainMenu;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    OpenDialog1: TOpenDialog;
    OpenGLControl1: TOpenGLControl;
    OpenPictureDialog1: TOpenPictureDialog;
    PaintBox1: TPaintBox;
    SaveDialog1: TSaveDialog;
    SaveDialog2: TSaveDialog;
    ScrollBar1: TScrollBar;
    ScrollBar2: TScrollBar;
    Shape1: TShape;
    Timer1: TTimer;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure Button8Click(Sender: TObject);
    Procedure Button9Click(Sender: TObject);
    Procedure CheckBox1Click(Sender: TObject);
    Procedure CheckBox2Click(Sender: TObject);
    Procedure Edit10Change(Sender: TObject);
    Procedure Edit11Change(Sender: TObject);
    Procedure Edit12Change(Sender: TObject);
    Procedure Edit13Change(Sender: TObject);
    Procedure Edit1Change(Sender: TObject);
    Procedure Edit5KeyPress(Sender: TObject; Var Key: char);
    Procedure Edit7Change(Sender: TObject);
    Procedure Edit8Change(Sender: TObject);
    Procedure Edit9Change(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Procedure Image1MouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure ListBox1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure MenuItem6Click(Sender: TObject);
    Procedure OpenGLControl1MakeCurrent(Sender: TObject; Var Allow: boolean);
    Procedure OpenGLControl1Paint(Sender: TObject);
    Procedure OpenGLControl1Resize(Sender: TObject);
    Procedure PaintBox1Paint(Sender: TObject);
    Procedure ScrollBar1Change(Sender: TObject);
    Procedure ScrollBar2Change(Sender: TObject);
    Procedure Shape1MouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
    Procedure Timer1Timer(Sender: TObject);
  private
    { private declarations }
    Ani: TOpenGL_Animation;
    fFilename: String;
    FSavedAngleOffset: Single;
    FRefreshingSprite: Boolean;
    FMCPServer: TAnimationEditorMCPServer;
    Function GetEditorAnimation: TOpenGL_Animation;
    Function AnimationChanged: Boolean;
    Function NewAnimation(DiscardChanges: Boolean; Out Error: String): Boolean;
    Function ImportPNG(Index: Integer; Data: TStream; Out Error: String): Boolean;
    Function LoadSheet(Index: Integer; Data: TStream; Const Extension: String;
      AllowDependents: Boolean; Out Error: String): Boolean;
    Procedure SetSheetRect(Var Sprite: TAniSprite; Const Area: TRect);
    Function ConfigureRange(Index, FrameOffset, FrameCount, FramesPerRow, FramesPerCol: Integer;
      Out Error: String): Boolean;
    Function AppendDerivedRange(FrameOffset: Integer; Out Error: String): Boolean;
    Function BuildPreview(Index: Integer; Out Error: String): Boolean;
    Function SetAngleOffset(Degrees: Single; Out Error: String): Boolean;
    Function ValidateFrameWindow(Const Sprite: TAniSprite; Sheet: TBitmap; Out Error: String): Boolean;
    Procedure InheritRangeSettings(Var Sprite: TAniSprite; Const Source: TAniSprite);
    Procedure RefreshPreviewAngle;
    Procedure RequestPreviewUpdate;
{$IFDEF LCLGTK3}
    Function PreviewIsAnimated: Boolean;
{$ENDIF}
    Procedure AniToLCL(SelectedIndex: Integer = -1);
    Procedure GuessZoom;
    Procedure LoadAniFile(Const Filename: String);
  End;

Var
  defcaption: String;
  Form1ShowOnce: Boolean = true;
  Form1: TForm1;
  Initialized: Boolean = false; // Wenn True dann ist OpenGL initialisiert

Implementation

{$R *.lfm}

Uses math, Types, LCLType, IntfGraphics, GraphType
  , Unit2 // Preview
  , uopengl_spriteengine
  , ugraphics
  , uvectormath
{$IFNDEF LEGACYMODE}
  , uopengl_legacychecker
  , uopengl_shaderprimitives
{$ENDIF}
  ;

{ TForm1 }

Var
  allowcnt: Integer = 0;

{$IFNDEF LEGACYMODE}

Procedure OnOpenGLLegacyCall(Severity: GLuint; aMessage: String);
Begin
  showmessage(
    format('Error, unallowed OpenGL legacy call: %d = %s', [Severity, aMessage])
    );
  halt;
End;
{$ENDIF}

Procedure TForm1.OpenGLControl1MakeCurrent(Sender: TObject; Var Allow: boolean);
Var
  Error: String;
Begin
  If allowcnt > 2 Then Begin
    exit;
  End;
  inc(allowcnt);
  // Sollen Dialoge beim Starten ausgeführt werden ist hier der Richtige Zeitpunkt
  If allowcnt = 1 Then Begin
    // Init dglOpenGL.pas , Teil 2
    ReadExtensions; // Anstatt der Extentions kann auch nur der Core geladen werden. ReadOpenGLCore;
    ReadImplementationProperties;
{$IFNDEF LEGACYMODE}
    RegisterLegacyCheckerCallback(@OnOpenGLLegacyCall);
{$ENDIF}
  End;
  If allowcnt = 2 Then Begin // Dieses If Sorgt mit dem obigen dafür, dass der Code nur 1 mal ausgeführt wird.
    (*
    Man bedenke, jedesmal wenn der Renderingcontext neu erstellt wird, müssen sämtliche Graphiken neu Geladen werden.
    Bei Nutzung der TOpenGLGraphikengine, bedeutet dies, das hier ein clear durchgeführt werden mus !!
    *)

    OpenGL_GraphikEngine.clear;
{$IFDEF LEGACYMODE}
    glenable(GL_TEXTURE_2D); // Texturen
{$ENDIF}
    glDepthFunc(gl_less);
{$IFNDEF LEGACYMODE}
    If Not Assigned(glCreateShader) Then Begin
      // On Windows it seems that you need to "reload" the core functions for proper function
      ReadExtensions;
      ReadImplementationProperties;
      RegisterLegacyCheckerCallback(@OnOpenGLLegacyCall);
      // if still not available, then halt
      If Not Assigned(glCreateShader) Then Begin
        showmessage('glCreateShader not available, use legacy mode..');
        halt;
      End;
    End;
    OpenGL_GraphikEngine_InitializeShaderSystem;
    OpenGL_ShaderPrimitives_InitializeShaderSystem;
{$ENDIF}
    // Der Anwendung erlauben zu Rendern.
    Initialized := True;
{$IFNDEF LEGACYMODE}
    ReActivateKHRDebug; // Reenable KHRDebug
{$ENDIF}
    OpenGLControl1Resize(Nil);
    If Not NewAnimation(False, Error) Then
      MessageDlg('Animation Editor', Error, mtError, [mbOK], 0);

    If Form1ShowOnce Then Begin
      Form1ShowOnce := false;
      If ParamCount = 1 Then Begin
        If FileExists(ParamStr(1)) Then Begin
          LoadAniFile(ParamStr(1));
        End;
      End;
    End;
  End;
  Form1.Invalidate;
End;

Procedure TForm1.OpenGLControl1Paint(Sender: TObject);
Var
  c: TRGB;
  s: Single;
{$IFNDEF LEGACYMODE}
  m: TMatrix4x4;
{$ENDIF}
Begin
  If Not Initialized Then Exit;
  // Render Szene
  c := ColorToRGB(Shape1.Brush.Color);
  glClearColor(c.r / 255, c.g / 255, c.b / 255, 0.0);
  glClear(GL_COLOR_BUFFER_BIT Or GL_DEPTH_BUFFER_BIT);
{$IFDEF LEGACYMODE}
  glLoadIdentity();
{$ENDIF}
  go2d(OpenGLControl1.Width, OpenGLControl1.Height);
  s := ScrollBar2.Position / 10;
{$IFDEF LEGACYMODE}
  glPushMatrix();
  glScalef(s, s, 1);
  glTranslatef(10 / s, 10 / s, 0);
{$ELSE}
  m := IdentityMatrix4x4;
  m := ScaleMatrix4x4(m, s, s, 1);
  m := TranslateMatrix4x4(m, 10 / s, 10 / s, 0);
  // Zoom und Verzerrung rausrechnen
  SetShaderTransform(m); // Anfahren der Linken Oberen Ecke
{$ENDIF}
  Ani.Render({$IFNDEF LEGACYMODE}0, 0, 0, {$ENDIF}ScrollBar1.Position);
  //If CheckBox3.Checked Then Begin
  //  If Ani.Sprite[0].SpriteIndex <> -1 Then Begin
  //    RenderAlphaQuad(point(32, 32), 64, -64, 0,
  //      OpenGL_SpriteEngine.Sprite[Ani.Sprite[0].SpriteIndex].Image
  //      );
  //  End;
  //End;
{$IFDEF LEGACYMODE}
  glPopMatrix();
{$ELSE}
  ResetShaderTransform;
{$ENDIF}
  exit2d;
  // GTK3 flushes after OnPaint; SwapBuffers would queue another render.
{$IFNDEF LCLGTK3}
  OpenGLControl1.SwapBuffers;
{$ENDIF}
End;

Procedure TForm1.OpenGLControl1Resize(Sender: TObject);
Begin
  If Initialized Then Begin
{$IFDEF LEGACYMODE}
    glMatrixMode(GL_PROJECTION);
    glLoadIdentity();
    glViewport(0, 0, OpenGLControl1.Width, OpenGLControl1.Height);
    gluPerspective(45.0, OpenGLControl1.Width / OpenGLControl1.Height, 0.1, 100.0);
    glMatrixMode(GL_MODELVIEW);
{$ELSE}
    If OpenGLControl1.MakeCurrent Then
      glViewport(0, 0, OpenGLControl1.Width, OpenGLControl1.Height);
    OpenGLControl1.Invalidate;
{$ENDIF} End;
End;

Procedure TForm1.PaintBox1Paint(Sender: TObject);
Var
  ep: TPoint;
  c, s: extended;
Begin
  PaintBox1.Canvas.Brush.Color := clWhite;
  PaintBox1.Canvas.Brush.Style := bsSolid;
  PaintBox1.Canvas.Rectangle(-1, -1, 33, 33);
  PaintBox1.Canvas.Pen.Color := clRed;
  sincos(degtorad(-ScrollBar1.Position {- strtofloatdef(edit2.text, 0.0)}), s, c);
  ep.x := round(16 + 16 * c);
  ep.Y := round(16 + 16 * s);
  RenderArrow(PaintBox1.Canvas, point(16, 16), ep);
End;

Procedure TForm1.ScrollBar1Change(Sender: TObject);
Var
  Angle: Single;
Begin
  If (Sender = Edit2) And Assigned(Ani) And TryStrToFloat(Edit2.Text, Angle) And
    Not IsNan(Angle) And Not IsInfinite(Angle) Then Ani.AngleOffset := Angle;
  RefreshPreviewAngle;
End;

Function TForm1.SetAngleOffset(Degrees: Single; Out Error: String): Boolean;
Begin
  Result := Assigned(GetEditorAnimation());
  If Not Result Then Begin
    Error := 'The Animation Editor is not ready.';
    Exit;
  End;
  Ani.AngleOffset := Degrees;
  Edit2.Text := FloatToStr(Degrees);
  RefreshPreviewAngle;
  Error := '';
End;

Procedure TForm1.RefreshPreviewAngle;
Var
  Angle: Single;
Begin
  Angle := ScrollBar1.Position;
  If Assigned(Ani) Then Angle := Angle + Ani.AngleOffset;
  Angle := Frac(Angle / 360.0) * 360.0;
  If Angle < 0 Then Angle := Angle + 360;
  Label3.Caption := Format('= %d -> %0.1f = ', [ScrollBar1.Position, Angle]);
  PaintBox1.Invalidate;
  RequestPreviewUpdate;
End;

Procedure TForm1.ScrollBar2Change(Sender: TObject);
Begin
  label16.caption := format('= %0.1f', [ScrollBar2.Position / 10]);
  RequestPreviewUpdate;
End;

Procedure TForm1.Shape1MouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Begin
  If button = mbleft Then Begin
    If ColorDialog1.Execute Then Begin
      Shape1.Brush.Color := ColorDialog1.Color;
      RequestPreviewUpdate;
    End;
  End;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Var
  I, DigitIndex, Port: Integer;
  StartMCP: Boolean;
  PortText, aVersion, MCPError: String;
Begin
  aVersion := '0.12';
  defcaption := 'Animation Editor ver. ' + aVersion + ' by Corpsman';
  caption := defcaption;
  Application.Title := Caption;
  edit2.text := format('%0.1f', [0.0]);
  Ani := Nil;
  ScrollBar1Change(Nil); // Init Label Angle
  ScrollBar2Change(Nil); // Init Label Scale
  // Init dglOpenGL.pas , Teil 1
  If Not InitOpenGl Then Begin
    showmessage('Error, could not init dglOpenGL.pas');
    Halt;
  End;
  (*
  60 - FPS entsprechen
  0.01666666 ms
  Ist Interval auf 16 hängt das gesamte system, bei 17 nicht.
  Generell sollte die Interval Zahl also dynamisch zum Rechenaufwand, mindestens aber immer 17 sein.
  *)
{$IFNDEF LEGACYMODE}
  OpenGLControl1.AutoResizeViewport := True; // This is crucial for GTK3, don't know why, but without it the demo does not work
{$ENDIF}
  Timer1.Interval := 17;
{$IFDEF LCLGTK3}
  height := height + Scale96ToForm(25);
{$ENDIF}
  Constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
  Constraints.MaxHeight := Height;
  Constraints.MaxWidth := Width;


  StartMCP := False;
  Port := AnimationEditorDefaultMCPPort;
  I := 1;
  While I <= ParamCount Do Begin
    If ParamStr(I) = '-mcp' Then
      StartMCP := True
    Else If ParamStr(I) = '-port' Then Begin
      Inc(I);
      PortText := ParamStr(I);
      DigitIndex := 1;
      While (DigitIndex <= Length(PortText)) And (PortText[DigitIndex] In ['0'..'9']) Do
        Inc(DigitIndex);
      If (PortText = '') Or (DigitIndex <= Length(PortText)) Or
        Not TryStrToInt(PortText, Port) Or (Port < 1) Or (Port > High(Word)) Then Begin
        MessageDlg('Invalid command-line option', '-port requires a decimal port number from 1 to 65535.',
          mtError, [mbOK], 0);
        Exit;
      End;
    End;
    Inc(I);
  End;
  If StartMCP Then Begin
    FMCPServer := TAnimationEditorMCPServer.Create(LTCPComponent1, @GetEditorAnimation,
      @AnimationChanged, @NewAnimation, @ImportPNG, @ConfigureRange, @AppendDerivedRange,
      @BuildPreview, @SetAngleOffset);
    If Not FMCPServer.Start(aVersion, Port, MCPError) Then Begin
      FreeAndNil(FMCPServer);
      MessageDlg('MCP server not started', MCPError, mtError, [mbOK], 0);
    End;
  End;
End;

Function TForm1.GetEditorAnimation: TOpenGL_Animation;
Begin
  Result := Nil;
  If Initialized Then Result := Ani;
End;

Function TForm1.AnimationChanged: Boolean;
Begin
  Result := Assigned(Ani) And (Ani.Changed Or (Ani.AngleOffset <> FSavedAngleOffset));
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  FreeAndNil(FMCPServer);
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Var
  i: Integer;
Begin
  For i := 0 To high(FileNames) Do Begin
    If lowercase(ExtractFileExt(FileNames[i])) = '.ani' Then Begin
      If AnimationChanged Then Begin
        If ID_YES = Application.MessageBox('Animation was changed, but not saved, do you want to save now ?', 'Warning', MB_YESNO Or MB_ICONQUESTION) Then Begin
          MenuItem3Click(Nil);
        End;
      End;
      LoadAniFile(FileNames[i]);
    End;
  End;
End;

Procedure TForm1.Image1MouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
Var
  s: TAniSprite;
  index, w, h: integer;
  xs, ys: integer;
  scaleinv, scale: Extended;
Begin
  (*
   * Beim Click auf das Bild wird der entsprechende FrameOffset Berechnet und ins passende Edit Feld geschrieben
   *)
  If ListBox1.ItemIndex = -1 Then exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  (*
   * Umrechnen in Sprite Koordinaten
   *
   * das ist ein bisschen auffwendiger, da das Bild ja Propertional gestretched wurde ;)
   *)
  w := (s.Rect.Right - s.Rect.Left);
  h := (s.Rect.Bottom - s.Rect.Top);
  If (h = 0) Or (w = 0) Then exit;
  If w / h > Image1.Width / Image1.Height Then Begin
    // Waagrecht gestretched
    scale := Image1.Width / w;
    scaleinv := w / Image1.Width;
    xs := round(ConvertDimension(0, Image1.Width, x, 0, w));
    ys := round((y - (image1.Height - round(h * scale)) Div 2) * scaleinv);
  End
  Else Begin
    // Senkrecht Gestretched
    scale := Image1.Height / h;
    scaleinv := h / Image1.Height;
    xs := round((x - (image1.Width - round(w * scale)) Div 2) * scaleinv);
    ys := round(ConvertDimension(0, Image1.Height, y, 0, h));
  End;
  // Umrechnen der X,Y-Koordinaten in den passenden Image Index
  w := (s.Rect.Right - s.Rect.Left) Div strtoint(edit11.text);
  h := (s.Rect.Bottom - s.Rect.Top) Div strtoint(edit10.text);
  If (h = 0) Or (w = 0) Then exit;
  index := xs Div w + (ys Div h) * strtoint(edit11.text);
  If ssleft In shift Then Begin
    edit13.text := inttostr(index);
  End
  Else Begin
    edit9.text := inttostr(index - strtointdef(edit13.text, 0) + 1); // +1 weil das ja ein Count ist und kein Index !
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  // Wird die Anwendung Geschlossen, bevor der Rendering Context erstellt werden kann Knallts hier sonst..
  Initialized := false;
{$IFNDEF LEGACYMODE}
  OpenGL_GraphikEngine_FinalizeShaderSystem;
  OpenGL_ShaderPrimitives_FinalizeShaderSystem;
{$ENDIF}
  If assigned(ani) Then Begin
    ani.free;
    ani := Nil;
  End;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  If Ani.SpriteCount >= 360 Then Begin
    ShowMessage('A maximum of 360 angle ranges is supported.');
    Exit;
  End;
  Ani.AddRange();
  AniToLCL(Ani.SpriteCount - 1);
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Remove Range
  If Ani.SpriteCount = 1 Then Begin
    showmessage('Last Range, can not be deleted.');
    exit;
  End;
  If ListBox1.ItemIndex <> -1 Then Begin
    Ani.DeleteSprite(ListBox1.ItemIndex);
    ListBox1.ItemIndex := min(ListBox1.Items.Count - 2, ListBox1.ItemIndex);
    AniToLCL();
  End;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Var
  Data: TFileStream;
  Index, I: Integer;
  OldRect, NewRect: TRect;
  Sprite: TAniSprite;
  Error: String;
Begin
  Index := ListBox1.ItemIndex;
  If (Index < 0) Or Not OpenPictureDialog1.Execute Then Exit;
  OldRect := Ani.Sprite[Index].Rect;
  Try
    Data := TFileStream.Create(OpenPictureDialog1.FileName, fmOpenRead Or fmShareDenyWrite);
    Try
      If Not LoadSheet(Index, Data, LowerCase(ExtractFileExt(OpenPictureDialog1.FileName)), True, Error) Then Begin
        MessageDlg('Could not load image', Error, mtError, [mbOK], 0);
        Exit;
      End;
    Finally
      Data.Free;
    End;
  Except
    On E: EFOpenError Do Begin
      MessageDlg('Could not load image', E.Message, mtError, [mbOK], 0);
      Exit;
    End;
  End;
  NewRect := Ani.Sprite[Index].Rect;
  If ((OldRect.Right <> NewRect.Right) Or (OldRect.Bottom <> NewRect.Bottom)) And
    (Index + 1 < Ani.SpriteCount) And Ani.Sprite[Index + 1].Derived And
    (ID_YES = Application.MessageBox('The image dimension changed, would you like to apply this dimension to all its derivatives?', 'Question', MB_YESNO Or MB_ICONQUESTION)) Then Begin
    For I := Index + 1 To Ani.SpriteCount - 1 Do Begin
      Sprite := Ani.Sprite[I];
      If Not Sprite.Derived Then Break;
      SetSheetRect(Sprite, NewRect);
      Ani.Sprite[I] := Sprite;
    End;
  End;
End;

Function TForm1.ImportPNG(Index: Integer; Data: TStream; Out Error: String): Boolean;
Begin
  Result := LoadSheet(Index, Data, '.png', False, Error);
End;

Procedure TForm1.SetSheetRect(Var Sprite: TAniSprite; Const Area: TRect);
Begin
  Sprite.Rect := Area;
  Sprite.Width := (Area.Right - Area.Left) Div Max(1, Sprite.FramesPerRow);
  Sprite.Height := (Area.Bottom - Area.Top) Div Max(1, Sprite.FramesPerCol);
End;

Function TForm1.ValidateFrameWindow(Const Sprite: TAniSprite; Sheet: TBitmap;
  Out Error: String): Boolean;
Var
  Capacity: Int64;
Begin
  Result := False;
  Error := 'Load a source image before configuring or building this range.';
  If Not Assigned(Sheet) Then Exit;
  Error := 'The subrectangle must be nonempty and within the source image.';
  With Sprite.Rect Do
    If (Left < 0) Or (Top < 0) Or (Right > Sheet.Width) Or (Bottom > Sheet.Height) Or
      (Right <= Left) Or (Bottom <= Top) Then Exit;
  Error := 'Frame grid and render dimensions must be positive, and the grid must fit the subrectangle.';
  If (Sprite.FramesPerRow < 1) Or (Sprite.FramesPerCol < 1) Or
    (Sprite.FramesPerRow > Sprite.Rect.Right - Sprite.Rect.Left) Or
    (Sprite.FramesPerCol > Sprite.Rect.Bottom - Sprite.Rect.Top) Or
    (Sprite.Width < 1) Or (Sprite.Height < 1) Then Exit;
  Capacity := Int64(Sprite.FramesPerRow) * Sprite.FramesPerCol;
  Error := 'The frame offset and count must select frames within the grid.';
  If (Sprite.FrameOffset < 0) Or (Sprite.FrameCount < 1) Or
    (Int64(Sprite.FrameOffset) + Sprite.FrameCount > Capacity) Then Exit;
  Error := 'Frame duration must be positive.';
  If Sprite.TimePerFrame < 1 Then Exit;
  Error := '';
  Result := True;
End;

Function TForm1.ConfigureRange(Index, FrameOffset, FrameCount, FramesPerRow,
  FramesPerCol: Integer; Out Error: String): Boolean;
Var
  Sprite, Dependent: TAniSprite;
  Sheet: TBitmap;
  I, Last: Integer;
Begin
  Result := False;
  Error := 'The Animation Editor is not ready.';
  If Not Assigned(GetEditorAnimation()) Then Exit;
  Error := 'Range index is out of bounds.';
  If (Index < 0) Or (Index >= Ani.SpriteCount) Then Exit;
  Sprite := Ani.Sprite[Index];
  If FramesPerRow <> 0 Then Begin
    Error := 'Set the frame grid on the source range, not a derived range.';
    If Sprite.Derived Then Exit;
    Sprite.FramesPerRow := FramesPerRow;
    Sprite.FramesPerCol := FramesPerCol;
    SetSheetRect(Sprite, Sprite.Rect);
  End;
  Sprite.FrameOffset := FrameOffset;
  Sprite.FrameCount := FrameCount;
  Sheet := Ani.GetBitmapOf(Index);
  If Not ValidateFrameWindow(Sprite, Sheet, Error) Then Exit;
  Last := Index;
  While Not Sprite.Derived And (Last + 1 < Ani.SpriteCount) And Ani.Sprite[Last + 1].Derived Do Begin
    Inc(Last);
    If FramesPerRow <> 0 Then Begin
      Dependent := Ani.Sprite[Last];
      InheritRangeSettings(Dependent, Sprite);
      If Not ValidateFrameWindow(Dependent, Sheet, Error) Then Begin
        Error := Format('Range %d: %s', [Last, Error]);
        Exit;
      End;
    End;
  End;
  For I := Index To Last Do
    If Ani.Sprite[I].SpriteIndex <> SpriteIndexInvalid Then Begin
      Error := 'The OpenGL context is not available to invalidate the previous preview.';
      If Not OpenGLControl1.MakeCurrent Then Exit;
      Break;
    End;
  For I := Last Downto Index Do
    Ani.RemoveOpenGLData(I, I = Index);
  Sprite.SpriteIndex := SpriteIndexInvalid;
  Ani.Sprite[Index] := Sprite;
  If FramesPerRow <> 0 Then
    For I := Index + 1 To Last Do Begin
      Dependent := Ani.Sprite[I];
      InheritRangeSettings(Dependent, Sprite);
      Ani.Sprite[I] := Dependent;
    End;
  AniToLCL;
  Error := '';
  Result := True;
End;

Procedure TForm1.InheritRangeSettings(Var Sprite: TAniSprite; Const Source: TAniSprite);
Begin
  Sprite.AlphaImage := Source.AlphaImage;
  Sprite.Width := Source.Width;
  Sprite.Height := Source.Height;
  Sprite.FramesPerRow := Source.FramesPerRow;
  Sprite.FramesPerCol := Source.FramesPerCol;
  Sprite.TimePerFrame := Source.TimePerFrame;
End;

Function TForm1.AppendDerivedRange(FrameOffset: Integer; Out Error: String): Boolean;
Var
  Sprite, Source: TAniSprite;
  Index: Integer;
Begin
  Result := False;
  Error := 'The Animation Editor is not ready.';
  If Not Assigned(GetEditorAnimation()) Then Exit;
  Index := Ani.SpriteCount;
  Error := 'A maximum of 360 angle ranges is supported.';
  If Index >= 360 Then Exit;
  Source := Ani.Sprite[Ani.GetDerivedIndexOf(Index - 1)];
  Sprite := Source;
  Sprite.FrameOffset := FrameOffset;
  If Not ValidateFrameWindow(Sprite, Source.Bitmap, Error) Then Exit;
  Ani.AddRange;
  Sprite := Ani.Sprite[Index];
  InheritRangeSettings(Sprite, Source);
  Sprite.Derived := True;
  Sprite.Rect := Source.Rect;
  Sprite.FrameCount := Source.FrameCount;
  Sprite.FrameOffset := FrameOffset;
  Ani.Sprite[Index] := Sprite;
  AniToLCL(Index);
  Result := True;
End;

Function TForm1.LoadSheet(Index: Integer; Data: TStream; Const Extension: String;
  AllowDependents: Boolean; Out Error: String): Boolean;
Var
  PNG: TPortableNetworkGraphic;
  Bitmap, Mask, OldBitmap, OldMask: TBitmap;
  Source, Dest: TLazIntfImage;
  Sprite: TAniSprite;
  X, Y, I, Last: Integer;
  Pixel, MaskColor: TFPColor;
Begin
  Result := False;
  Error := 'The Animation Editor is not ready.';
  If Not Assigned(GetEditorAnimation()) Then Exit;
  Error := 'Range index is out of bounds.';
  If (Index < 0) Or (Index >= Ani.SpriteCount) Then Exit;
  Error := 'Load the sheet into the source range, not a derived range.';
  If Ani.Sprite[Index].Derived Then Exit;
  Last := Index;
  While (Last + 1 < Ani.SpriteCount) And Ani.Sprite[Last + 1].Derived Do
    Inc(Last);
  Error := 'Replacing this sheet through MCP would affect derived ranges.';
  If (Last > Index) And Not AllowDependents Then Exit;
  Error := 'Only PNG and BMP images are supported.';
  If (Extension <> '.png') And (Extension <> '.bmp') Then Exit;

  Bitmap := TBitmap.Create;
  Mask := Nil;
  PNG := Nil;
  Source := Nil;
  Dest := Nil;
  Try
    Try
      If Extension = '.png' Then Begin
        PNG := TPortableNetworkGraphic.Create;
        PNG.LoadFromStream(Data);
        Source := PNG.CreateIntfImage;
        Dest := TLazIntfImage.Create(0, 0, [riqfRGB]);
        Dest.SetSize(Source.Width, Source.Height);
        For Y := 0 To Source.Height - 1 Do
          For X := 0 To Source.Width - 1 Do Begin
            Pixel := Source.Colors[X, Y];
            MaskColor.Red := (255 - (Pixel.Alpha Shr 8)) Shl 8;
            MaskColor.Green := MaskColor.Red;
            MaskColor.Blue := MaskColor.Red;
            MaskColor.Alpha := $FFFF;
            Dest.Colors[X, Y] := MaskColor;
            Pixel.Alpha := $FFFF;
            Source.Colors[X, Y] := Pixel;
          End;
        Bitmap.LoadFromIntfImage(Source);
        Mask := TBitmap.Create;
        Mask.LoadFromIntfImage(Dest);
      End
      Else
        Bitmap.LoadFromStream(Data);
    Except
      On E: EInvalidGraphic Do Begin
        Error := E.Message;
        Exit;
      End;
      On E: FPImageException Do Begin
        Error := E.Message;
        Exit;
      End;
      On E: EStreamError Do Begin
        Error := E.Message;
        Exit;
      End;
    End;
    Error := 'Image has no pixels.';
    If (Bitmap.Width = 0) Or (Bitmap.Height = 0) Then Exit;
    If Ani.Sprite[Index].SpriteIndex <> SpriteIndexInvalid Then Begin
      Error := 'The OpenGL context is not available to invalidate the previous preview.';
      If Not OpenGLControl1.MakeCurrent Then Exit;
    End;
    For I := Last Downto Index Do
      Ani.RemoveOpenGLData(I, I = Index);
    Sprite := Ani.Sprite[Index];
    OldBitmap := Sprite.Bitmap;
    OldMask := Sprite.AlphaMask;
    Sprite.Bitmap := Bitmap;
    Sprite.AlphaMask := Mask;
    If Assigned(Mask) Then Sprite.AlphaImage := True;
    SetSheetRect(Sprite, Rect(0, 0, Bitmap.Width, Bitmap.Height));
    Ani.Sprite[Index] := Sprite;
    Bitmap := Nil;
    Mask := Nil;
    OldBitmap.Free;
    OldMask.Free;
    ListBox1.ItemIndex := Index;
    AniToLCL;
    Error := '';
    Result := True;
  Finally
    Dest.Free;
    Source.Free;
    PNG.Free;
    Mask.Free;
    Bitmap.Free;
  End;
End;

Procedure TForm1.Button4Click(Sender: TObject);
Var
  s: TAniSprite;
  b: TBitmap;
Begin
  // Set Rect
  If ListBox1.ItemIndex <> -1 Then Begin
    s := ani.Sprite[ListBox1.ItemIndex];
    b := ani.GetBitmapOf(ListBox1.ItemIndex);
    If Not assigned(b) Then exit;
    s.Rect.Left := strtointdef(edit6.text, 0);
    s.Rect.Top := strtointdef(edit3.text, 0);
    s.Rect.Right := strtointdef(edit4.text, b.Width);
    s.Rect.Bottom := strtointdef(edit5.text, b.Height);
    If s.FramesPerCol <> 0 Then Begin
      s.Height := (s.Rect.Bottom - s.Rect.Top) Div s.FramesPerCol;
    End
    Else Begin
      s.Height := (s.Rect.Bottom - s.Rect.Top);
    End;
    If s.FramesPerRow <> 0 Then Begin
      s.Width := (s.Rect.Right - s.Rect.Left) Div s.FramesPerRow;
    End
    Else Begin
      s.Width := (s.Rect.Right - s.Rect.Left);
    End;
    ani.Sprite[ListBox1.ItemIndex] := s;
    AniToLCL();
  End;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Var
  Error: String;
Begin
  If Not BuildPreview(ListBox1.ItemIndex, Error) Then
    ShowMessage('Error could not create OpenGL preview:' + LineEnding + Error);
End;

Function TForm1.BuildPreview(Index: Integer; Out Error: String): Boolean;
Var
  SourceIndex, I: Integer;
  Sprite, Dependent: TAniSprite;
  Sheet: TBitmap;
Begin
  Result := False;
  Error := 'The Animation Editor is not ready.';
  If Not Assigned(GetEditorAnimation()) Then Exit;
  Error := 'Range index is out of bounds.';
  If (Index < 0) Or (Index >= Ani.SpriteCount) Then Exit;
  Sprite := Ani.Sprite[Index];
  SourceIndex := Ani.GetDerivedIndexOf(Index);
  Sheet := Ani.Sprite[SourceIndex].Bitmap;
  If Not ValidateFrameWindow(Sprite, Sheet, Error) Then Exit;
  Error := 'Build the source range preview before building a derived range.';
  If Sprite.Derived And (Ani.Sprite[SourceIndex].SpriteIndex = SpriteIndexInvalid) Then Exit;
  If Not Sprite.Derived Then Begin
    For I := Index + 1 To Ani.SpriteCount - 1 Do Begin
      Dependent := Ani.Sprite[I];
      If Not Dependent.Derived Then Break;
      If Dependent.SpriteIndex = SpriteIndexInvalid Then Continue;
      InheritRangeSettings(Dependent, Sprite);
      If Not ValidateFrameWindow(Dependent, Sheet, Error) Then Begin
        Error := Format('Range %d: %s', [I, Error]);
        Exit;
      End;
    End;
  End;
  Error := 'The OpenGL context is not available.';
  If Not OpenGLControl1.MakeCurrent Then Exit;
  Ani.RemoveOpenGLData(Index, True);
  If Not Ani.CreateOpenGLData(Index) Then Begin
    Error := Format('Range %d: %s', [Index, Ani.LastError]);
    RequestPreviewUpdate;
    Exit;
  End;
  AniToLCL;
  If ListBox1.ItemIndex = Index Then GuessZoom;
  RequestPreviewUpdate;
  Error := '';
  Result := True;
End;

Procedure TForm1.Button6Click(Sender: TObject);
Begin
  ScrollBar2.Position := 10;
End;

Procedure TForm1.Button7Click(Sender: TObject);
Var
  a, b, d: TBitmap;
  p: TPortableNetworkGraphic;
  Source, Alpha, Dest: TLazIntfImage;
  SColor, AColor: TFPColor;
  i, j: Integer;
Begin
  // Export
  i := ani.GetDerivedIndexOf(ListBox1.ItemIndex);
  If assigned(ani.Sprite[i].Bitmap) Then Begin
    If assigned(ani.Sprite[i].AlphaMask) Then Begin
      // -> Ziel ist ein PNG, es werden Alpha und Bitmap gemerged und als PNG gespeichert.
      b := TBitmap.Create;
      b.Assign(ani.Sprite[i].Bitmap); // Das Quellbild ohne Alpha
      a := TBitmap.Create;
      a.Assign(ani.Sprite[i].AlphaMask); // Der Alphakanal des Quellbildes
      If (a.Width <> b.Width) Or (a.Height <> b.Height) Then Begin
        ShowMessage('Error alphamask and normal image differ in size.');
        a.free;
        b.Free;
        exit;
      End;
      d := TBitmap.Create;
      d.Width := a.Width;
      d.Height := a.Height;

      source := TLazIntfImage.Create(0, 0);
      Source.LoadFromBitmap(b.Handle, b.MaskHandle);

      Alpha := TLazIntfImage.Create(0, 0);
      Alpha.LoadFromBitmap(a.Handle, a.MaskHandle);

      Dest := TLazIntfImage.Create(0, 0, [riqfRGB, riqfAlpha]);
      Dest.SetSize(a.Width, a.Height);

      For i := 0 To a.Width - 1 Do Begin
        For j := 0 To a.Height - 1 Do Begin
          SColor := Source.Colors[i, j];
          AColor := Alpha.Colors[i, j];
          SColor.alpha := (255 - AColor.red Shr 8) Shl 8; // Egal ist ja eh Graustufen
          Dest.Colors[i, j] := SColor;
        End;
      End;
      d.LoadFromIntfImage(Dest);
      p := TPortableNetworkGraphic.Create;
      p.Assign(d);
      SaveDialog2.Filter := 'Portable Network File|*.png|All Files|*.*';
      SaveDialog2.DefaultExt := '.png';
      SaveDialog2.FileName := '';
      If SaveDialog2.Execute Then Begin
        p.SaveToFile(SaveDialog2.FileName);
      End;
      p.free;
      d.free;
      a.Free;
      b.Free;
      source.free;
      Alpha.free;
      Dest.free;
    End
    Else Begin
      // -> Ziel ist ein BMP
      SaveDialog2.Filter := 'Bitmap File|*.bmp|All Files|*.*';
      SaveDialog2.DefaultExt := '.bmp';
      SaveDialog2.FileName := '';
      If SaveDialog2.Execute Then Begin
        ani.Sprite[i].Bitmap.SaveToFile(SaveDialog2.FileName);
      End;
    End;
  End
  Else Begin
    showmessage('Error no image to export found.');
  End;
End;

Procedure TForm1.Button8Click(Sender: TObject);
Var
  b: TBitmap;
Begin
  // Show Preview image
  b := Ani.GetFirstBitmap();
  form2.LoadPreview(b);
  b.free;
  form2.ShowModal;
End;

Procedure TForm1.Button9Click(Sender: TObject);
Var
  i: Integer;
  Error: String;
Begin
  // Remove unused subimages
  If ID_YES = application.MessageBox('Removing unused subimages will delete content of all images, this can not be undone. Do this only at the very end of the creating process and have a bakup of the images in case you want to extend your animation at a later point. Are you shure you want to continue ?', 'Warning', MB_YESNO Or MB_ICONEXCLAMATION) Then Begin
    If Ani.RemoveUnusedSubImagex() Then Begin
      // Die Vorschau zeigt sonst noch die alten Bilder (die Abgeleiteten werden dabei mit aktualisiert)
      For i := 0 To Ani.SpriteCount - 1 Do Begin
        If (Not Ani.Sprite[i].Derived) And (Ani.Sprite[i].SpriteIndex <> SpriteIndexInvalid) Then Begin
          If Not BuildPreview(i, Error) Then ShowMessage('Error could not create OpenGL preview:' + LineEnding + Error);
        End;
      End;
      AniToLCL();
      ListBox1.ItemIndex := 0;
      ListBox1Click(Nil);
      GuessZoom();
    End;
  End;
End;

Procedure TForm1.CheckBox1Click(Sender: TObject);
Var
  s: TAniSprite;
  b: TBitmap;
  di: integer;
Begin
  If FRefreshingSprite Then Exit;
  If ListBox1.ItemIndex > 0 Then Begin
    s := ani.Sprite[ListBox1.ItemIndex];
    If CheckBox1.Checked Then Begin
      // Wenn Abgeleitet wird, dann Geben wir ein evtl geladenes Bild wieder frei
      If assigned(s.Bitmap) Then s.bitmap.free;
      If assigned(s.AlphaMask) Then s.AlphaMask.free;
      s.Bitmap := Nil;
      s.AlphaMask := Nil;
      If Not s.Derived Then Begin
        // Das Bild war bisher noch nicht "Abgeleitet" -> Rect neu Initialisieren
        s.Derived := CheckBox1.Checked;
        ani.Sprite[ListBox1.ItemIndex] := s;
        b := ani.GetBitmapOf(ListBox1.ItemIndex);
        If assigned(b) Then Begin
          s.Rect := Rect(0, 0, b.Width, b.Height);
          di := ani.GetDerivedIndexOf(ListBox1.ItemIndex);
          InheritRangeSettings(s, Ani.Sprite[di]);
          s.FrameCount := ani.Sprite[di].FrameCount;
        End
        Else Begin
          s.rect := rect(0, 0, 0, 0);
        End;
      End;
    End;
    // Übernehmen des "Derived" damit es beim GetBitmap Of schon zur Verfügung steht
    s.Derived := CheckBox1.Checked;
    ani.Sprite[ListBox1.ItemIndex] := s;
  End;
  AniToLCL();
End;

Procedure TForm1.CheckBox2Click(Sender: TObject);
Var
  sa: TAniSprite;
Begin
  // Set Alpha Image
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  sa := ani.Sprite[ListBox1.ItemIndex];
  If sa.AlphaImage <> CheckBox2.Checked Then Begin
    sa.AlphaImage := CheckBox2.Checked;
    ani.Sprite[ListBox1.ItemIndex] := sa;
  End;
End;

Procedure TForm1.Edit10Change(Sender: TObject);
Var
  s: TAniSprite;
  st: String;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.FramesPerCol := strtointdef(Tedit(Sender).Text, s.FramesPerCol);
  Ani.Sprite[ListBox1.ItemIndex] := s;
  If s.FramesPerCol <> 0 Then Begin
    st := inttostr((s.Rect.Bottom - s.Rect.Top) Div s.FramesPerCol);
    If st <> '0' Then
      edit8.text := st;
  End;
End;

Procedure TForm1.Edit11Change(Sender: TObject);
Var
  s: TAniSprite;
  st: String;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.FramesPerRow := strtointdef(Tedit(Sender).Text, s.FramesPerRow);
  Ani.Sprite[ListBox1.ItemIndex] := s;
  If s.FramesPerRow <> 0 Then Begin
    st := inttostr((s.Rect.Right - s.Rect.Left) Div s.FramesPerRow);
    If st <> '0' Then
      edit7.text := st;
  End;
End;

Procedure TForm1.Edit12Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.TimePerFrame := strtointdef(Tedit(Sender).Text, s.TimePerFrame);
  Ani.Sprite[ListBox1.ItemIndex] := s;
End;

Procedure TForm1.Edit13Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.FrameOffset := strtointdef(Tedit(Sender).Text, s.FrameOffset);
  Ani.Sprite[ListBox1.ItemIndex] := s;
End;

Procedure TForm1.Edit1Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.Name := Edit1.text;
  Ani.Sprite[ListBox1.ItemIndex] := s;
  ListBox1.Items[ListBox1.ItemIndex] := edit1.text;
End;

Procedure TForm1.Edit5KeyPress(Sender: TObject; Var Key: char);
Begin
  If key = #13 Then button4.Click;
End;

Procedure TForm1.Edit7Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.Width := strtointdef(Tedit(Sender).Text, s.Width);
  Ani.Sprite[ListBox1.ItemIndex] := s;
End;

Procedure TForm1.Edit8Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.Height := strtointdef(Tedit(Sender).Text, s.Height);
  Ani.Sprite[ListBox1.ItemIndex] := s;
End;

Procedure TForm1.Edit9Change(Sender: TObject);
Var
  s: TAniSprite;
Begin
  If FRefreshingSprite Or (ListBox1.ItemIndex = -1) Then Exit;
  s := Ani.Sprite[ListBox1.ItemIndex];
  s.FrameCount := strtointdef(Tedit(Sender).Text, s.FrameCount);
  Ani.Sprite[ListBox1.ItemIndex] := s;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Var
  DiscardChanges: Boolean;
  Error: String;
Begin
  DiscardChanges := AnimationChanged;
  If DiscardChanges And
    (MessageDlg('New animation', 'Discard the unsaved changes?', mtConfirmation, [mbYes, mbNo], 0) <> mrYes) Then Exit;
  If Not NewAnimation(DiscardChanges, Error) Then
    MessageDlg('Could not start a new animation', Error, mtError, [mbOK], 0);
End;

Function TForm1.NewAnimation(DiscardChanges: Boolean; Out Error: String): Boolean;
Var
  I: Integer;
Begin
  Result := False;
  Error := 'The Animation Editor is not ready.';
  If Not Initialized Then Exit;
  Error := 'The animation has unsaved changes. Confirm discarding them before starting a new animation.';
  If AnimationChanged And Not DiscardChanges Then Exit;
  If Assigned(Ani) Then Begin
    For I := 0 To Ani.SpriteCount - 1 Do
      If Ani.Sprite[I].SpriteIndex <> SpriteIndexInvalid Then Begin
        Error := 'The OpenGL context is not available to reset the preview.';
        If Not OpenGLControl1.MakeCurrent Then Exit;
        Break;
      End;
    For I := Ani.SpriteCount - 1 Downto 0 Do
      Ani.RemoveOpenGLData(I, True);
  End;
  FreeAndNil(Ani);
  Ani := TOpenGL_Animation.Create;
  FSavedAngleOffset := Ani.AngleOffset;
  fFilename := '';
  Caption := defcaption;
  AniToLCL;
  Error := '';
  Result := True;
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Begin
  // Save
  If fFilename = '' Then Begin
    MenuItem4Click(Nil);
    exit;
  End;
  If Not Ani.SaveToFile(fFileName) Then Begin
    ShowMessage('Error, could not store: ' + fFileName);
  End
  Else
    FSavedAngleOffset := Ani.AngleOffset;
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Begin
  // Save As
  If SaveDialog1.Execute Then Begin
    If Ani.SaveToFile(SaveDialog1.FileName) Then Begin
      fFilename := SaveDialog1.FileName;
      FSavedAngleOffset := Ani.AngleOffset;
      caption := defcaption + ': ' + ExtractFileName(fFilename);
    End
    Else Begin
      ShowMessage('Error, could not store: ' + SaveDialog1.FileName);
    End;
  End;
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  // Load
  If AnimationChanged Then Begin
    If ID_YES = Application.MessageBox('Animation was changed, but not saved, do you want to save now ?', 'Warning', MB_YESNO Or MB_ICONQUESTION) Then Begin
      MenuItem3Click(Nil);
    End;
  End;
  If OpenDialog1.Execute Then Begin
    LoadAniFile(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.MenuItem6Click(Sender: TObject);
Begin
  // Quit
  Close;
End;

Procedure TForm1.RequestPreviewUpdate;
Begin
{$IFDEF LCLGTK3}
  If Initialized Then Timer1.Enabled := true;
{$ENDIF}
End;

{$IFDEF LCLGTK3}

Function TForm1.PreviewIsAnimated: Boolean;
Var
  Angle, i: Integer;
  Sprite: TAniSprite;
Begin
  // Match the first angle range used by Ani.Render, not the selected list item.
  Angle := Round(ScrollBar1.Position + Ani.AngleOffset) Mod 360;
  If Angle < 0 Then Inc(Angle, 360);
  For i := 0 To Ani.SpriteCount - 1 Do Begin
    Sprite := Ani.Sprite[i];
    If (Angle >= Sprite.StartAngle) And (Angle <= Sprite.EndAngle) Then Begin
      If Sprite.SpriteIndex = SpriteIndexInvalid Then Exit(false);
      Exit(OpenGL_SpriteEngine.Sprite[Sprite.SpriteIndex].FrameCount > 1);
    End;
  End;
  Result := false;
End;
{$ENDIF}

Procedure TForm1.Timer1Timer(Sender: TObject);
{$IFDEF DebuggMode}
Var
  i: Cardinal;
  p: Pchar;
{$ENDIF}
Begin
  If Initialized Then Begin
{$IFDEF Windows}
    OpenGLControl1.Invalidate;
{$ELSE}
{$IFDEF LCLGTK3}
    OpenGLControl1.Invalidate;
    If Not PreviewIsAnimated Then Timer1.Enabled := false;
{$ELSE}
    // Why the heck does invalidate Not work under Linux ?
    OpenGLControl1.DoOnPaint;
{$ENDIF}
{$ENDIF}
{$IFDEF DebuggMode}
    i := glGetError();
    If i <> 0 Then Begin
      Timer1.Enabled := false;
      p := gluErrorString(i);
      showmessage('OpenGL Error (' + inttostr(i) + ') occured.' + LineEnding + LineEnding +
        'OpenGL Message : "' + p + '"' + LineEnding + LineEnding +
        'Applikation will be terminated.');
      close;
    End;
{$ENDIF}
  End;
End;

Procedure TForm1.AniToLCL(SelectedIndex: Integer);
Var
  I: Integer;
Begin
  If SelectedIndex < 0 Then SelectedIndex := ListBox1.ItemIndex;
  ListBox1.Items.Clear;
  For i := 0 To ani.SpriteCount - 1 Do Begin
    ListBox1.Items.add(ani.Sprite[i].Name);
  End;
  If (SelectedIndex >= 0) And (SelectedIndex < ListBox1.Items.Count) Then Begin
    ListBox1.ItemIndex := SelectedIndex;
  End
  Else Begin
    ListBox1.ItemIndex := 0;
  End;
  ListBox1.Click; // Refresh des angezeigten Sprites
  Edit2.Text := FloatToStr(Ani.AngleOffset);
  RefreshPreviewAngle;
End;

Procedure TForm1.GuessZoom;
Var
  f: Single;
  h: integer;
  s: TAniSprite;
Begin
  // Versuch den Srollbar so zu skallieren, dass "alles" Sichtbar ist.
  s := ani.Sprite[ListBox1.ItemIndex];
  h := s.Height;
  f := ((OpenGLControl1.Height - 10) * 10) / h;
  ScrollBar2.Position := round(f);
End;

Procedure TForm1.LoadAniFile(Const Filename: String);
Begin
  If ani.LoadFromFile(FileName) Then Begin
    fFilename := FileName;
    FSavedAngleOffset := Ani.AngleOffset;
    caption := defcaption + ': ' + ExtractFileName(fFilename);
    AniToLCL();
    ListBox1.ItemIndex := 0;
    ListBox1Click(Nil);
    GuessZoom();
  End
  Else Begin
    RequestPreviewUpdate;
    showmessage('Error could not open file: ' + FileName + LineEnding + ani.LastError);
  End;
End;

Procedure TForm1.ListBox1Click(Sender: TObject);
Var
  sb, b, c: TBitmap;
  Source, Dest: TLazIntfImage;
  Area: TRect;
  Sprite: TAniSprite;
  Derivedindex, X, Y: Integer;
Begin
  // Laden eines Sprites in die Vorschau
  If ListBox1.ItemIndex <> -1 Then Begin
    CheckBox1.Visible := ListBox1.ItemIndex > 0; // Show derived "option" if image is not the first in list
    Sprite := Ani.Sprite[ListBox1.ItemIndex];
    FRefreshingSprite := True;
    Try
      CheckBox1.Checked := Sprite.Derived;
      CheckBox2.Checked := Sprite.AlphaImage;
      edit7.text := inttostr(Sprite.Width);
      edit8.text := inttostr(Sprite.Height);
      edit9.text := inttostr(Sprite.FrameCount);
      edit10.text := inttostr(Sprite.FramesPerCol);
      edit11.text := inttostr(Sprite.FramesPerRow);
      edit12.text := inttostr(Sprite.TimePerFrame);
      edit13.text := inttostr(Sprite.FrameOffset);
      edit1.text := Sprite.Name;
    Finally
      FRefreshingSprite := False;
    End;
    label6.caption := format('[%d..%d]', [Sprite.StartAngle, Sprite.EndAngle]);
    // Raus Suchen des "Abgeleiteten" Bildes
    sb := ani.GetBitmapOf(ListBox1.ItemIndex);
    If assigned(sb) Then Begin
      Derivedindex := ani.GetDerivedIndexOf(ListBox1.ItemIndex);
      c := Nil;
      Try
        If Assigned(Ani.Sprite[Derivedindex].AlphaMask) Then
          c := MulImage(sb, Ani.Sprite[Derivedindex].AlphaMask, True);
        If Assigned(c) Then sb := c;
        If Not IntersectRect(Area, Sprite.Rect, Rect(0, 0, sb.Width, sb.Height)) Then
          Image1.Picture.Clear
        Else If Area = Rect(0, 0, sb.Width, sb.Height) Then
          Image1.Picture.Assign(sb)
        Else Begin
          // Direct pixel copy also works when GTK3 cannot draw onto a bitmap canvas.
          Source := sb.CreateIntfImage;
          Dest := Nil;
          b := Nil;
          Try
            Dest := TLazIntfImage.Create(0, 0, [riqfRGB]);
            Dest.SetSize(Area.Right - Area.Left, Area.Bottom - Area.Top);
            For Y := 0 To Dest.Height - 1 Do
              For X := 0 To Dest.Width - 1 Do
                Dest.Colors[X, Y] := Source.Colors[Area.Left + X, Area.Top + Y];
            b := TBitmap.Create;
            b.LoadFromIntfImage(Dest);
            Image1.Picture.Assign(b);
          Finally
            b.Free;
            Dest.Free;
            Source.Free;
          End;
        End;
      Finally
        c.Free;
      End;
      edit3.text := inttostr(Sprite.Rect.Top);
      edit6.text := inttostr(Sprite.Rect.Left);
      edit4.text := inttostr(Sprite.Rect.Right);
      edit5.text := inttostr(Sprite.Rect.Bottom);
    End
    Else Begin
      image1.Picture.Clear;
      edit3.text := '0';
      edit4.text := '0';
      edit5.text := '0';
      edit6.text := '0';
    End;
  End;
End;

End.

