(******************************************************************************)
(* Lempel-Ziv-Welch Demo                                          28.03.2009  *)
(*                                                                            *)
(* Version     : 0.04                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Demo application to show how to use ulzw.pas                 *)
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
(*               0.02 - Rework code internals, and Update help                *)
(*               0.03 - replace messagebox by label                           *)
(*               0.04 - Fix Division by zero on small files                   *)
(*                      Fix Memleaks, Byte/sec, check damaged files           *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE ObjFPC}{$H+}

Interface

Uses
  SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, uLZW, LCLIntf, LCLType;

Type

  { TForm1 }

  TForm1 = Class(TForm)
    GroupBox1: TGroupBox;
    Button1: TButton;
    GroupBox2: TGroupBox;
    Button3: TButton;
    Button5: TButton;
    Button6: TButton;
    Label1: TLabel;
    OpenDialog1: TOpenDialog;
    SaveDialog1: TSaveDialog;
    OpenDialog2: TOpenDialog;
    Procedure Button5Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button1Click(Sender: TObject);
    Procedure FormDestroy(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
  private
    { Private-Deklarationen }
  public
    { Public-Deklarationen }
  End;

Var
  Form1: TForm1;
  LZW: TLZW;

Implementation

{$R *.lfm}

Procedure WriteString(Const Stream: TStream; Value: String);
Var
  b: Byte;
  i: Integer;
Begin
  i := length(Value);
  stream.write(i, sizeof(i));
  For i := 1 To Length(value) Do Begin
    b := ord(value[i]);
    stream.write(b, sizeof(b));
  End;
End;

Function ReadString(Const Stream: Tstream): String;
Var
  i: integer;
  b: Byte;
Begin
  result := '';
  i := 0; // Prevent Compiler Warning
  b := 0; // Prevent Compiler Warning
  stream.read(i, sizeof(i));
  If (i < 1) Or (i > stream.size - stream.position) Then Begin
    Raise Exception.Create('Error, invalid file format.');
  End;
  setlength(result, i);
  For i := 1 To length(result) Do Begin
    stream.read(b, sizeof(b));
    result[i] := chr(b);
  End;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  close;
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  caption := 'LZW ver. 0.04 by Corpsman';
  lzw := TLZW.create;
  OpenDialog1.initialdir := ExtractFilePath(paramstr(0));
  saveDialog1.initialdir := ExtractFilePath(paramstr(0));
  OpenDialog2.initialdir := ExtractFilePath(paramstr(0));
  label1.caption := 'Click "Open file"';
End;

Procedure TForm1.FormDestroy(Sender: TObject);
Begin
  lzw.free;
End;

Procedure TForm1.Button6Click(Sender: TObject);
Begin
  Showmessage(caption + LineEnding + LineEnding +
    'Support : www.Corpsman.de' + LineEnding + LineEnding +
    'This demo is based on the Lempel-Ziv-Welch algorithmus.' + LineEnding +
    'It show''s how easy it is to implement a compression Application.'
    );
End;

Procedure TForm1.Button1Click(Sender: TObject);
{$DEFINE EXACKTINFO}
Var
{$IFDEF EXACKTINFO}
  SizeBefore, SizeAfter,
{$ENDIF EXACKTINFO}
  d, d2: cardinal;
  f1, f2: TFilestream;
  m1, m2: TMemoryStream;
Begin
  If Opendialog1.execute Then Begin
    OpenDialog1.initialdir := ExtractFilePath(Opendialog1.Filename);
    If Savedialog1.execute Then Begin
      button1.enabled := false;
      saveDialog1.initialdir := ExtractFilePath(savedialog1.filename);
      m1 := TMemoryStream.create;
      m2 := TMemoryStream.create;
      Try
        f1 := TFileStream.create(Opendialog1.Filename, fmopenread);
        Try
          m1.CopyFrom(f1, f1.size);
        Finally
          f1.free;
        End;
{$IFDEF EXACKTINFO}
        SizeBefore := m1.size;
{$ENDIF EXACKTINFO}
        m1.position := 0;
        WriteString(m2, ExtractFileName(Opendialog1.Filename));
        d := GetTickCount;
        lzw.Compress(m1, m2);
        d2 := GetTickCount;
        If d2 = d Then d2 := d + 1; // Kleine Dateien sind schneller als die Auflösung von GetTickCount
{$IFDEF EXACKTINFO}
        SizeAfter := m2.Size;
{$ENDIF EXACKTINFO}
        f2 := TFileStream.create(savedialog1.filename, fmcreate Or fmopenwrite);
        Try
          m2.position := 0;
          f2.CopyFrom(m2, m2.size);
        Finally
          f2.free;
        End;
        label1.caption :=
          'Time :' + FloattostrF((d2 - d) / 1000, FFFixed, 7, 3)
{$IFDEF EXACKTINFO}
        + LineEnding + 'Compression Rate :' + FloattostrF((SizeBefore / SizeAfter) * 100, FFFixed, 7, 2) + '%' + LineEnding +
          'Byte/sec :' + floattostrf(SizeBefore / (d2 - d) * 1000, fffixed, 7, 3)
{$ENDIF EXACKTINFO}
        ;
      Finally
        m1.free;
        m2.free;
        button1.enabled := True;
      End;
    End
    Else Begin
      label1.caption := '';
    End;
  End
  Else Begin
    label1.caption := '';
  End;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Var
  d, d2: cardinal;
  s, path: String;
  f1, f2: TFilestream;
  m1, m2: TMemorystream;
Begin
  If Opendialog2.execute Then Begin
    OpenDialog2.initialdir := ExtractFilePath(Opendialog2.Filename);
    SelectDirectory('Select directory', '', Path);
    If Path <> '' Then Begin
      button3.enabled := false;
      m1 := TMemoryStream.create;
      m2 := TMemoryStream.create;
      Try
        f1 := TFileStream.create(Opendialog2.Filename, fmopenread);
        Try
          m1.CopyFrom(f1, f1.size);
        Finally
          f1.free;
        End;
        m1.position := 0;
        s := ExtractFileName(ReadString(m1));
        d := GetTickCount;
        LZW.DeCompress(m1, m2);
        d2 := GetTickCount;
        m2.position := 0;
        f2 := TFileStream.create(IncludeTrailingBackslash(Path) + s, fmcreate Or fmopenwrite);
        Try
          f2.CopyFrom(m2, m2.size);
        Finally
          f2.free;
        End;
        label1.caption := 'Ready [ Time :' + FloattostrF((d2 - d) / 1000, FFFixed, 7, 3) + ' ].';
      Finally
        m1.free;
        m2.free;
        button3.enabled := True;
      End;
    End
    Else Begin
      label1.caption := '';
    End;
  End
  Else Begin
    label1.caption := '';
  End;
End;

End.

