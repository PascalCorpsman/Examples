(******************************************************************************)
(* Send_get_file demo                                              ??.??.???? *)
(*                                                                            *)
(* Version     : 0.09                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : <Module_description>                                         *)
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
(*               0.02 - 0.05 : ??                                             *)
(*               0.06 - Beim Lesen des Letzten Chunks gabs ne AV, weil über   *)
(*                      die Streamsize gelesen wurde..                        *)
(*               0.07 - Neues Feature : Shutdown on transmit end              *)
(*                      Bugfix : Refresh Bug von label9 (Fortschrittsanzeige) *)
(*                               unter Linux                                  *)
(*                      Neues Feature : Detailreichere Fortschrittsanzeige    *)
(*                                      (immer eine Nachkomma Einheit mit)    *)
(*               0.08 - publish reenable SSL - Linux Only                     *)
(*               0.09 - FIX: compile error on Linux, use the SSL settings for *)
(*                      the file transfer                                     *)
(*                      FIX: access violation, if the SSL method was changed  *)
(*                      FIX: empty files, already complete files on           *)
(*                      "continue" and a canceled save dialog blocked the     *)
(*                      transfer                                              *)
(*                      FIX: abort of a running transfer on both sides        *)
(*                      FIX: remove path from the received filename           *)
(*                      FIX: application did hang, if the connection was      *)
(*                      closed while a dialog was open or data was sent       *)
(*                      FIX: remaining time between 25 and 60 sec / min was   *)
(*                      shown as days                                         *)
(*                                                                            *)
(*                                                                            *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, FileUtil, Forms, Controls, Graphics, Dialogs, StdCtrls,
  ExtCtrls, ComCtrls, lNetComponents, lcommon, lNet, lclintf, lHTTPUtil, lhttp
{$IFDEF Linux}
  , lNetSSL, openssl
{$ENDIF}
  ;

(*
 * LNet von : http://lnet.wordpress.com/download/
 *)

Type

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Button10: TButton;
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
    CheckBox3: TCheckBox;
    CheckBox4: TCheckBox;
    CheckBox5: TCheckBox;
    Edit1: TEdit;
    Edit2: TEdit;
    Edit3: TEdit;
    Edit4: TEdit;
    Edit5: TEdit;
    Edit6: TEdit;
    Edit7: TEdit;
    Edit8: TEdit;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    GroupBox3: TGroupBox;
    GroupBox4: TGroupBox;
    Label1: TLabel;
    Label10: TLabel;
    Label13: TLabel;
    Label14: TLabel;
    Label15: TLabel;
    Label16: TLabel;
    Label17: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    LHTTPClientComponent1: TLHTTPClientComponent;
    LTCPComponent1: TLTCPComponent;
    OpenDialog1: TOpenDialog;
    OpenDialog2: TOpenDialog;
    ProgressBar1: TProgressBar;
    RadioGroup1: TRadioGroup;
    SaveDialog1: TSaveDialog;
    Timer1: TTimer;
{$IFDEF Linux}
    LSSLSessionComponent1: TLSSLSessionComponent;
    LSSLSessionComponent2: TLSSLSessionComponent;
{$ENDIF}
    Procedure Button10Click(Sender: TObject);
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Button6Click(Sender: TObject);
    Procedure Button7Click(Sender: TObject);
    Procedure Button8Click(Sender: TObject);
    Procedure Button9Click(Sender: TObject);
    Procedure CheckBox1Change(Sender: TObject);
    Procedure CheckBox4Change(Sender: TObject);
    Procedure FormClose(Sender: TObject; Var CloseAction: TCloseAction);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormDropFiles(Sender: TObject; Const FileNames: Array Of String);
    Function LHTTPClientComponent1Input(ASocket: TLHTTPClientSocket;
      ABuffer: PChar; ASize: integer): integer;
    Procedure LTCPComponent1Accept(aSocket: TLSocket);
    Procedure LTCPComponent1CanSend(aSocket: TLSocket);
    Procedure LTCPComponent1Connect(aSocket: TLSocket);
    Procedure LTCPComponent1Disconnect(aSocket: TLSocket);
    Procedure LTCPComponent1Error(Const msg: String; aSocket: TLSocket);
    Procedure LTCPComponent1Receive(aSocket: TLSocket);
    Procedure RadioGroup1Click(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    { private declarations }
    fInfoText: String; // Siehe ShowInfo
    fAskingForFile: Boolean; // True, solange die Dialoge von AskForFile offen sind
    fInLNetEvent: Boolean; // True, solange UpdateGui aus einem L-net Ereignis heraus läuft
    fDisconnectRequest: Boolean; // True, wenn der Benutzer währenddessen die Verbindung getrennt hat
    Procedure UpdateGui; // Application.ProcessMessages während einer laufenden Übertragung
    Procedure DoDisconnect(Data: PtrInt);
    Procedure ShowInfo(Const aText: String); // ShowMessage, aber erst nach dem L-net Ereignis
    Procedure DoShowInfo(Data: PtrInt);
    Procedure AskForFile(Data: PtrInt); // Fragt den Benutzer wohin die angebotene Datei soll und antwortet dem Sender
    Procedure ResetTransfer; // Bricht eine evtl. laufende Übertragung ab
    Procedure TransferFinished; // Die Datei wurde vollständig übertragen
    Procedure ShowClientDisconnected;
    Function SSLAvailable: Boolean;
    Procedure ApplySSLSettings;
  public
    { public declarations }
  End;

  TProgramState = (
    sSWaitForFileInfo, // Der Empfänger wartet auf die Datei Informationen
    sCWaitForFileAcknowledge, // Der Sender Wartet darauf mit der Übertragung beginnen zu dürfen
    sSReceiveData, // Der Empfänger empfängt bis die Datei vollständig ist und beendet dann mit der "Fin" Nachricht.
    sCSendData // Der Sender Sendet was er hat, und wartet dann auf die "Fin" Nachricht
    );

  TTransmitFile = Record
    Filename: String; // Dateiname, der zu sendenden / empfangenden Datei
    Filesize: int64; // Größe in Bytes der zu sendenden / empfangenden Datei
    Stream: TFileStream; // Filestream der zu sendenden / empfangenden Datei
    Socket: TLSocket; // Die Verbindung, über welche die Datei übertragen wird
    LastTime: DWord; // Der Letzte Zeitpunkt an dem die Dateiübertragung an die LCL visualisiert wurde
    LastPos: int64; // Die File Position am Letzten Zeitpunkt an dem die Dateiübertragung an die LCL visualisiert wurde
  End;

Const
  JunkSize = 1024 * 20; // = 20 KB Junk Size ( muss kleiner 65 KB sein, der Rest ist eigentlich Egal )
  SimplePassWd = $AA; // Invertiere jedes 2. Bit, nicht weil es sinnvoll ist, sondern eher weil es skriptkids abhalten soll.

Var
  Form1: TForm1;
  FIsserver: boolean = False; // Wenn True, dann ist die Anwendung Server
  ProgramState: TProgramState; // Zum Abspeichern des Aktuellen Programmstatus
  TransmitFile: TTransmitFile; // Alle Daten zur aktuell zu übertragenden Datei
  Transmitbuffer: TMemoryStream = Nil; // Der Puffer für die zu übertragende Datei
  isclosing: Boolean = false; // Wird beim beenden auf True gesetzt, und soll ein ShutdownLinux verhindern.

Implementation

Uses
  lazutf8, lazfileutils,
  unit2, process;

{$R *.lfm}

{ TForm1 }

Procedure ShutdownPC;
Var
  p: TProcess;
Begin
{$IFDEF LINUX}
  If FileExists('/usr/bin/dbus-send') Then Begin
    p := TProcess.Create(Nil);
    p.Options := [poStderrToOutPut];
    writeLn('Shutting down Linux...');
    p.CommandLine := 'dbus-send --system --print-reply --dest=org.freedesktop.ConsoleKit /org/freedesktop/ConsoleKit/Manager org.freedesktop.ConsoleKit.Manager.Stop';
    p.Execute;
    p.Free;
    halt(0);
  End
  Else
    writeLn('DBus command line utility not found!');
{$ENDIF}
{$IFDEF WINDOWS}
  p := TProcess.Create(Nil);
  p.CommandLine := 'shutdown -s -t 00 -f';
  p.Options := [];
  p.Execute;
  p.free;
  halt(0);
{$ENDIF}
End;

(*
 * Formatiert eine Zeitangabe in eine mit passendem Präfix
 *)

Function pretty(Value: int64): String;
Var
  suf: String;
  hours: Boolean;
Begin
  hours := false;
  // 15sec
  suf := 'sec';
  If Value > 60 Then Begin
    // 10min 42sec
    suf := 'min ' + inttostr(value Mod 60) + 'sec';
    Value := Value Div 60;
    If Value > 60 Then Begin
      // 2h 30m
      suf := 'h ' + inttostr(value Mod 60) + 'm';
      Value := Value Div 60;
      hours := true;
    End;
  End;
  If hours And (Value > 24) Then Begin
    If value Div 24 > 1 Then Begin
      // 2days 7h
      suf := 'days ' + inttostr(value Mod 24) + 'h';
    End
    Else Begin
      // 1day 14h
      suf := 'day ' + inttostr(value Mod 24) + 'h';
    End;
    Value := Value Div 24;
  End;
  Result := IntToStr(Value) + suf;
End;

(*
 * Liest aus Transmit File den Nächsten Junk aus.
 *)

Procedure Get_Next_Chunk();
Var
  Count: int64;
Begin
  If Not assigned(TransmitFile.Stream) Then Begin
    exit;
  End;
  Transmitbuffer.Clear;
  Transmitbuffer.Position := 0;
  // Nie mehr als die angekündigte Dateigröße senden, auch wenn die Datei inzwischen gewachsen ist
  Count := TransmitFile.Stream.Size;
  If Count > TransmitFile.Filesize Then Count := TransmitFile.Filesize;
  Count := Count - TransmitFile.Stream.Position;
  If Count > JunkSize Then Count := JunkSize;
  If Count > 0 Then Begin // CopyFrom mit 0 würde die ganze Datei kopieren
    Transmitbuffer.CopyFrom(TransmitFile.Stream, Count);
  End;
  Transmitbuffer.Position := 0;
End;

(*
 * Der Dateiname kommt aus dem Netzwerk -> nur den reinen Namen verwenden, niemals einen Pfad
 *)

Function RemovePath(Const aFilename: String): String;
Var
  i: Integer;
Begin
  result := aFilename;
  For i := length(result) Downto 1 Do Begin
    If result[i] In ['/', '\'] Then Begin // Beides prüfen, der Sender kann ein anderes Betriebssystem haben
      delete(result, 1, i);
      break;
    End;
  End;
  For i := 1 To length(result) Do Begin
    If result[i] In [#0..#31, ':'] Then result[i] := '_';
  End;
  If (result = '') Or (result = '.') Or (result = '..') Then result := 'unknown';
End;

Procedure TForm1.FormCreate(Sender: TObject);
Begin
  Caption := 'Send Get File ver. 0.09, by Corpsman, support : www.Corpsman.de';
  TForm(self).Constraints.MaxHeight := TForm(self).Height;
  TForm(self).Constraints.MinHeight := TForm(self).Height;
  TForm(self).Constraints.Maxwidth := TForm(self).Width;
  TForm(self).Constraints.Minwidth := TForm(self).Width;
  edit1.Text := '9876';
  edit2.Text := '9876';
  edit3.Text := '127.0.0.1';
  edit4.Text := '';
  edit5.Text := '';
  edit6.Text := '';
  edit7.Text := '';
  edit8.Text := '';
  label3.Caption := 'not connected';
  label6.Caption := 'not connected';
  OpenDialog1.InitialDir := ExtractFilePath(ParamStrUTF8(0));
  OpenDialog2.InitialDir := ExtractFilePath(ParamStrUTF8(0));
  SaveDialog1.InitialDir := ExtractFilePath(ParamStrUTF8(0));
  label10.Caption := '';
  Transmitbuffer := TMemoryStream.Create;
  Transmitbuffer.Clear;
  Transmitbuffer.Position := 0;
  TransmitFile.Stream := Nil;
  TransmitFile.Filename := '';
  TransmitFile.Filesize := 0;
  TransmitFile.Socket := Nil;
  fInfoText := '';
  fAskingForFile := false;
  fInLNetEvent := false;
  fDisconnectRequest := false;
{$IFDEF Windows}
  GroupBox3.Enabled := false;
  label17.caption := 'No ssl support for Windows systems, sorry ..';
{$ENDIF}
{$IFDEF Linux}
  LSSLSessionComponent1 := Nil;
  LSSLSessionComponent2 := Nil;
  Try
    InitSSLInterface;
    LSSLSessionComponent1 := TLSSLSessionComponent.create(self);
    LSSLSessionComponent1.Method := msTLS;
    LSSLSessionComponent2 := TLSSLSessionComponent.create(self);
    LSSLSessionComponent2.Method := msTLS;
    LSSLSessionComponent2.SSLActive := False;
    LHTTPClientComponent1.Session := LSSLSessionComponent1;
    LTCPComponent1.Session := LSSLSessionComponent2; // Wird über die Einstellungen in GroupBox3 gesteuert
  Except
    // Keine passende OpenSSL Version installiert, ohne SSL kann trotzdem übertragen werden
    LSSLSessionComponent2 := Nil;
    GroupBox3.Enabled := false;
    label17.caption := 'No ssl library found.';
  End;
{$ENDIF}
End;

Procedure TForm1.FormDropFiles(Sender: TObject; Const FileNames: Array Of String
  );
Var
  s: String;
Begin
  // On Drop file
  If high(filenames) <> -1 Then Begin
    // Warum auch immer in Edit4 nicht immer das steht was da stehen soll...
    s := filenames[0];
    Edit4.Text := S;
  End;
End;

Function TForm1.LHTTPClientComponent1Input(ASocket: TLHTTPClientSocket;
  ABuffer: PChar; ASize: integer): integer;
Var
  s: String;
Begin
  s := '';
  setlength(s, ASize);
  move(ABuffer^, s[1], ASize);
  edit5.Text := trim(s);
  Result := 0;
End;

Procedure TForm1.LTCPComponent1Accept(aSocket: TLSocket);
Begin
  label10.Caption := 'Client connected';
  button7.Enabled := Not assigned(TransmitFile.Socket);
End;

Procedure TForm1.LTCPComponent1CanSend(aSocket: TLSocket);
Var
  Data: Array[0..JunkSize - 1] Of byte;
  Sent: integer;
  oPos: int64;
  j, i: integer;
  b: byte;
  d2, d: int64;
  t: String;
Begin
  If (ProgramState <> sCSendData) Or (aSocket <> TransmitFile.Socket) Then
    exit;
  Repeat
    //    if not assigned(Transmitbuffer) then exit;
    If (Transmitbuffer.Size = 0) Or (Transmitbuffer.Position >= Transmitbuffer.Size) Then Begin
      Get_Next_Chunk();
    End;
    // Wenn die Datei Komplett gesendet wurde.
    If (Transmitbuffer.Size = 0) Then
      exit;
    oPos := Transmitbuffer.Position;
    j := 0;
    b := 0;
    For i := opos To Transmitbuffer.Size - 1 Do Begin
      Transmitbuffer.Read(b, SizeOf(b));
      Data[i - opos] := b Xor SimplePassWd;
      Inc(j);
    End;
    sent := LTCPComponent1.Send(Data, j, aSocket);
    If ProgramState <> sCSendData Then exit; // Die Verbindung wurde getrennt, siehe LTCPComponent1Error
    Transmitbuffer.Position := opos + sent;
    If TransmitFile.LastTime + 1000 < GetTickCount Then Begin
      ProgressBar1.Position := round((TransmitFile.Stream.Position * 100) / TransmitFile.filesize);
      ProgressBar1.Hint := inttostr(ProgressBar1.Position) + '%';
      d := TransmitFile.Stream.Position - TransmitFile.LastPos;
      If d > 0 Then Begin
        t := IntToStr(d Div 1024) + ' KB / Sec';
        If d <> 0 Then Begin
          d2 := (TransmitFile.filesize - TransmitFile.Stream.Position);
          d := d2 Div d;
          t := t + '     Time : ' + pretty(d);
        End;
        label9.Caption := t;
      End;
      TransmitFile.lastpos := TransmitFile.Stream.Position;
      TransmitFile.LastTime := GetTickCount;
{$IFDEF LINUX}
      form1.Refresh;
{$ENDIF}
      UpdateGui;
      If fDisconnectRequest Or isclosing Then exit; // Der Benutzer hat die Verbindung getrennt
    End;
  Until (Sent = 0);
End;

Procedure TForm1.LTCPComponent1Connect(aSocket: TLSocket);
Begin
  // Hier ist immer nur der Sender Code
  label10.Caption := '';
  label6.Caption := 'connected';
  GroupBox2.Enabled := False;
  GroupBox3.Enabled := False;
  CheckBox3.Enabled := False;
  edit3.Enabled := False;
  edit2.Enabled := False;
  button7.Enabled := True;
End;

(*
 * Während ein L-net Ereignis läuft, darf kein modaler Dialog geöffnet werden, da L-net solange
 * keine weiteren Ereignisse verarbeitet (z.B. das Trennen der Verbindung).
 *)

Procedure TForm1.ShowInfo(Const aText: String);
Begin
  If fInfoText <> '' Then fInfoText := fInfoText + LineEnding;
  fInfoText := fInfoText + aText;
  Application.QueueAsyncCall(@DoShowInfo, 0);
End;

Procedure TForm1.DoShowInfo(Data: PtrInt);
Var
  s: String;
Begin
  s := fInfoText;
  fInfoText := '';
  If (s <> '') And (Not isclosing) Then ShowMessage(s);
End;

(*
 * Wird die Verbindung getrennt, während L-net noch in einem ihrer Ereignisse ist, dann kommt L-net
 * durcheinander -> Der Wunsch wird nur gemerkt und danach ausgeführt.
 *)

Procedure TForm1.UpdateGui;
Begin
  fDisconnectRequest := False;
  fInLNetEvent := True;
  Application.ProcessMessages;
  fInLNetEvent := False;
  If fDisconnectRequest Then Application.QueueAsyncCall(@DoDisconnect, 0);
End;

Procedure TForm1.DoDisconnect(Data: PtrInt);
Begin
  fDisconnectRequest := False;
  If FIsserver Then Begin
    Button2Click(Nil);
  End
  Else Begin
    Button4Click(Nil);
  End;
End;

Procedure TForm1.AskForFile(Data: PtrInt);
Var
  t: String;
Begin
  If fAskingForFile Or (Not assigned(TransmitFile.Socket)) Then exit;
  fAskingForFile := True;
  Try
    SaveDialog1.FileName := TransmitFile.Filename;
    If Not SaveDialog1.Execute Then Begin
      If assigned(TransmitFile.Socket) Then Begin
        TransmitFile.Socket.SendMessage('The receiver canceled the transfer.');
        ResetTransfer;
        Button7.Enabled := True;
      End;
      exit;
    End;
    TransmitFile.Filename := SaveDialog1.FileName;
    Form2Option := FileOverwrite;
    If FileExistsUTF8(TransmitFile.Filename) Then Begin
      Form2Option := -1;
      form2.ShowModal;
    End;
  Finally
    fAskingForFile := False;
  End;
  If Not assigned(TransmitFile.Socket) Then Begin
    ShowInfo('The connection was closed, before the transfer could start.');
    exit;
  End;
  t := '';
  Try
    Case (Form2Option) Of
      FileOverwrite: Begin
          TransmitFile.Stream := TFileStream.Create(utf8tosys(TransmitFile.filename), fmcreate Or fmopenwrite);
          t := 'OK';
        End;
      FileContinue: Begin
          TransmitFile.Stream := TFileStream.Create(utf8tosys(TransmitFile.filename), fmopenwrite);
          If TransmitFile.Stream.Size > TransmitFile.Filesize Then Begin
            Raise exception.create('The existing file is bigger than the file to receive, it is not possible to continue.');
          End;
          TransmitFile.Stream.Position := TransmitFile.Stream.Size;
          t := 'CONTINUE~' + inttostr(TransmitFile.Stream.Size);
        End;
    End;
  Except
    On e: Exception Do Begin
      TransmitFile.Socket.SendMessage('Error, the receiver could not open the file.');
      ResetTransfer;
      Button7.Enabled := True;
      ShowInfo(e.Message);
      exit;
    End;
  End;
  If TransmitFile.Stream.Position >= TransmitFile.Filesize Then Begin
    // Es gibt nichts zu übertragen (leere Datei oder bereits vollständig)
    TransmitFile.Socket.SendMessage('FIN');
    TransferFinished;
    exit;
  End;
  TransmitFile.LastTime := GetTickCount;
  TransmitFile.LastPos := TransmitFile.Stream.Position;
  ProgramState := sSReceiveData;
  label9.Visible := True;
  label13.Visible := True;
  ProgressBar1.Visible := True;
  ProgressBar1.Position := 0;
  TransmitFile.Socket.SendMessage(t);
End;

Procedure TForm1.ResetTransfer;
Begin
  If assigned(TransmitFile.Stream) Then
    TransmitFile.Stream.Free;
  TransmitFile.Stream := Nil;
  TransmitFile.Socket := Nil;
  ProgramState := sSWaitForFileInfo;
  Label9.Visible := False;
  Label13.Visible := False;
  ProgressBar1.Visible := False;
End;

Procedure TForm1.TransferFinished;
Begin
  ResetTransfer;
  Button7.Enabled := True;
  If CheckBox5.Checked Then Begin
    sleep(1000); // Warten, das die "Fin" Nachricht auch sicher raus geht.
    // Wir trennen die Verbindung
    If FIsserver Then Begin
      Button2Click(Nil);
    End
    Else Begin
      Button4Click(Nil);
    End;
    sleep(1000);
    ShutdownPC(); // Linux Runterfahren
    halt; // Sollten wir dann noch Leben, beenden wir uns selbst.
  End
  Else Begin
    ShowInfo('Finished.');
  End;
End;

Function TForm1.SSLAvailable: Boolean;
Begin
{$IFDEF Linux}
  result := assigned(LSSLSessionComponent2);
{$ELSE}
  result := false;
{$ENDIF}
End;

Procedure TForm1.ApplySSLSettings;
Begin
{$IFDEF Linux}
  If Not SSLAvailable Then exit;
  // L-net verträgt Änderungen nur, wenn SSL Aktiv ist, sonst wird ihr alter Kontext mehrfach frei gegeben
  LSSLSessionComponent2.SSLActive := CheckBox1.Checked;
  If CheckBox1.Checked Then Begin
    Case RadioGroup1.ItemIndex Of
      0: LSSLSessionComponent2.Method := msTLS;
      1: LSSLSessionComponent2.Method := msTLSv1_2;
    End;
    LSSLSessionComponent2.CAFile := edit6.Text;
    LSSLSessionComponent2.KeyFile := edit7.Text;
    LSSLSessionComponent2.Password := edit8.Text;
  End;
{$ENDIF}
End;

Procedure TForm1.ShowClientDisconnected;
Begin
  label6.Caption := 'not connected';
  GroupBox2.Enabled := True;
  GroupBox3.Enabled := SSLAvailable;
  label10.Caption := '';
  CheckBox3.Enabled := True;
  edit3.Enabled := True;
  edit2.Enabled := True;
  Button7.Enabled := False;
End;

Procedure TForm1.LTCPComponent1Disconnect(aSocket: TLSocket);
Begin
  If FIsServer Then Begin
    If aSocket = TransmitFile.Socket Then ResetTransfer;
    // Der eigene Server Socket und der gerade getrennte werden noch mit gezählt
    If LTCPComponent1.Count <= 2 Then label10.Caption := '';
    Button7.Enabled := (LTCPComponent1.Count > 2) And (Not assigned(TransmitFile.Socket));
  End
  Else Begin
    Button4.OnClick(Nil);
  End;
  // Wenn die Gegenstelle Unerwartet beendet, wird auch runter gefahren.
  If CheckBox5.Checked Then Begin
    // Todo : Hier sollte evtl. eine Verzögerung von x-Sekunden angezeigt werden (So wie beim Wecker, mit möglichkeit ab zu brechen).
    sleep(5000);
    Application.ProcessMessages;
    Sleep(1000);
    If isclosing Then exit; // Der versuch den Benutzer "Abbrechen" zu lassen.
    ShutdownPC;
  End;
End;

Procedure TForm1.LTCPComponent1Error(Const msg: String; aSocket: TLSocket);
Begin
  // Bei einem Fehler während des Sendens kommt kein OnDisconnect mehr
  If assigned(aSocket) And (aSocket = TransmitFile.Socket) Then Begin
    ResetTransfer;
    If FIsserver Then Begin
      label10.Caption := '';
      Button7.Enabled := False;
    End
    Else Begin
      ShowClientDisconnected;
    End;
  End;
  ShowInfo(msg);
End;

Procedure TForm1.LTCPComponent1Receive(aSocket: TLSocket);
Var
  s, t: String;
  j, i: integer;
  filename: String;
  Data: Array[0..JunkSize - 1] Of byte;
  d2, d: int64;
Begin
  Case ProgramState Of
    sSWaitForFileInfo: Begin // Der Empfänger Wartet auf die Dateiinformationen
        // Auspacken Dateinamen und Dateigröße
        If aSocket.GetMessage(s) > 0 Then Begin
          If aSocket = TransmitFile.Socket Then exit; // Der Benutzer hat noch nicht entschieden
          filename := '';
          d := -1;
          For i := length(s) Downto 1 Do Begin
            If s[i] = '~' Then Begin
              d := StrToInt64Def(copy(s, i + 1, length(s)), -1);
              filename := copy(s, 1, i - 1);
              break;
            End;
          End;
          If d >= 0 Then Begin
            If fAskingForFile Or assigned(TransmitFile.Socket) Then Begin
              aSocket.SendMessage('The receiver is busy.');
              exit;
            End;
            TransmitFile.Filename := RemovePath(filename);
            TransmitFile.Filesize := d;
            TransmitFile.Socket := aSocket;
            Button7.Enabled := False;
            Application.QueueAsyncCall(@AskForFile, 0);
          End
          Else Begin
            // Ungültige daten Übertragen ..
          End;
        End;
      End;
    sCWaitForFileAcknowledge: Begin // Der Sender Wartet auf die Starte Senden Nachricht
        If (aSocket.GetMessage(s) > 0) And (aSocket = TransmitFile.Socket) Then Begin
          d := -1;
          If s = 'OK' Then d := 0;
          If pos('CONTINUE~', s) = 1 Then d := StrToInt64Def(copy(s, pos('~', s) + 1, length(s)), -1);
          If s = 'FIN' Then Begin // Der Empfänger hat bereits alles
            TransferFinished;
          End
          Else If (d < 0) Or (d > TransmitFile.Filesize) Then Begin
            // Der Empfänger hat abgelehnt
            ResetTransfer;
            Button7.Enabled := True;
            ShowInfo(s);
          End
          Else Begin
            // Start des Filetransfer
            Try
              TransmitFile.Stream := TFileStream.Create(utf8tosys(TransmitFile.filename), fmopenread);
              TransmitFile.Stream.Position := d;
            Except
              On e: Exception Do Begin
                aSocket.Disconnect(true); // Der Empfänger wartet bereits auf die Daten
                ShowInfo(e.Message);
                exit;
              End;
            End;
            ProgramState := sCSendData;
            ProgressBar1.Position := 0;
            ProgressBar1.Visible := True;
            Label9.Visible := True;
            Label13.Visible := True;
            Label9.Caption := '';
            Transmitbuffer.Clear; // Löschen von allem was bisher war
            TransmitFile.LastTime := GetTickCount;
            TransmitFile.LastPos := d;
            // Starten des Senden Vorgangs
            LTCPComponent1.OnCanSend(aSocket);
          End;
        End;
      End;
    sSReceiveData: Begin // Der Empfänger Empfängt Daten
        j := aSocket.Get(Data, JunkSize);
        If aSocket <> TransmitFile.Socket Then exit; // Ein anderer Client, seine Daten gehören nicht in die Datei
        If TransmitFile.Stream.position + j <= TransmitFile.filesize Then Begin
          For i := 0 To j - 1 Do Begin
            Data[i] := Data[i] Xor SimplePassWD;
          End;
        End
        Else Begin
          j := TransmitFile.filesize - TransmitFile.Stream.position;
          For i := 0 To j - 1 Do Begin
            Data[i] := Data[i] Xor SimplePassWD;
          End;
        End;
        Try
          TransmitFile.stream.WriteBuffer(Data, j);
        Except
          On e: Exception Do Begin
            aSocket.Disconnect(true); // Nur so bekommt der Sender mit, dass es nicht weiter geht
            ShowInfo(e.Message);
            exit;
          End;
        End;
        If TransmitFile.Stream.position >= TransmitFile.filesize Then Begin
          // Die Übertragung ist beendet.
          aSocket.SendMessage('FIN');
          TransferFinished;
          exit;
        End;
        If TransmitFile.LastTime + 1000 < GetTickCount Then Begin
          ProgressBar1.Position := round((TransmitFile.Stream.Position * 100) / TransmitFile.filesize);
          ProgressBar1.Hint := inttostr(ProgressBar1.Position) + '%';
          d := TransmitFile.Stream.Position - TransmitFile.LastPos;
          If d > 0 Then Begin
            t := IntToStr(d Div 1024) + ' KB / Sec';
            If d <> 0 Then Begin
              d2 := (TransmitFile.filesize - TransmitFile.Stream.Position);
              d := d2 Div d;
              t := t + '     Time : ' + pretty(d);
            End;
            label9.Caption := t;
          End;
          TransmitFile.lastpos := TransmitFile.Stream.Position;
          TransmitFile.LastTime := GetTickCount;
{$IFDEF LINUX}
          form1.Refresh;
{$ENDIF}
          UpdateGui;
        End;
      End;
    sCSendData: Begin // Der Sender Hat Gesendet und wartet auf das "Fin" des Empfängers.
        If aSocket.GetMessage(s) > 0 Then Begin
          If (s = 'FIN') And (aSocket = TransmitFile.Socket) Then Begin
            TransferFinished;
          End;
        End;
      End;
  End;
End;

Procedure TForm1.RadioGroup1Click(Sender: TObject);
Begin
{$IFDEF Linux}
  If Not (SSLAvailable And CheckBox1.Checked) Then exit; // Siehe ApplySSLSettings
  Case RadioGroup1.ItemIndex Of
    0: LSSLSessionComponent2.Method := msTLS;
    1: LSSLSessionComponent2.Method := msTLSv1_2;
  End;
{$ENDIF}
End;

Procedure TForm1.Timer1Timer(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  // receiver Connect
  If fInLNetEvent Then exit; // Während einer Übertragung muss zuerst getrennt werden
  Button4.OnClick(Nil);
  ApplySSLSettings;
  If CheckBox2.Checked Then Begin
    LTCPComponent1.SocketNet := LAF_INET6;
  End
  Else Begin
    LTCPComponent1.SocketNet := LAF_INET;
  End;
  If LTCPComponent1.Listen(StrToInt(Edit1.Text)) Then Begin
    label3.Caption := 'connected';
    GroupBox1.Enabled := False;
    GroupBox3.Enabled := False;
    ProgramState := sSWaitForFileInfo;
    CheckBox2.Enabled := False;
    edit1.Enabled := False;
    FIsServer := True;
  End;
End;

Procedure TForm1.Button10Click(Sender: TObject);
Begin
  If OpenDialog2.Execute Then
    edit7.Text := systoutf8(OpenDialog2.FileName);
End;

Procedure TForm1.Button2Click(Sender: TObject);
Begin
  // Receiver Disconnect
  If fInLNetEvent Then Begin
    fDisconnectRequest := True; // Siehe UpdateGui
    exit;
  End;
  LTCPComponent1.Disconnect(True);
  ResetTransfer;
  label3.Caption := 'not connected';
  GroupBox1.Enabled := True;
  GroupBox3.Enabled := SSLAvailable;
  label10.Caption := '';
  CheckBox2.Enabled := True;
  edit1.Enabled := True;
  Button7.Enabled := False;
End;

Procedure TForm1.Button3Click(Sender: TObject);
Begin
  // Sender Connect
  If fInLNetEvent Then exit; // Während einer Übertragung muss zuerst getrennt werden
  Button2.OnClick(Nil);
  ApplySSLSettings;
  If CheckBox3.Checked Then Begin
    LTCPComponent1.SocketNet := LAF_INET6;
  End
  Else Begin
    LTCPComponent1.SocketNet := LAF_INET;
  End;
  If LTCPComponent1.Connect(Edit3.Text, StrToInt(Edit2.Text)) Then Begin
    FIsServer := False;
    ProgramState := sSWaitForFileInfo;
  End;
End;

Procedure TForm1.Button4Click(Sender: TObject);
Begin
  // Sender Disconnect
  If fInLNetEvent Then Begin
    fDisconnectRequest := True; // Siehe UpdateGui
    exit;
  End;
  LTCPComponent1.Disconnect(True);
  ResetTransfer;
  ShowClientDisconnected;
End;

Procedure TForm1.Button5Click(Sender: TObject);
Begin
  // Sender Load Filename
  If OpenDialog1.Execute Then Begin
    edit4.Text := {systoutf8}(OpenDialog1.FileName);
  End;
End;

Procedure TForm1.Button6Click(Sender: TObject);
Begin
  Close;
End;

Procedure TForm1.Button7Click(Sender: TObject);
Begin
  If FileExistsUTF8(edit4.Text) Then Begin
    If Not assigned(LTCPComponent1.Iterator) Then exit; // Keine Verbindung
    ProgramState := sCWaitForFileAcknowledge;
    TransmitFile.Socket := LTCPComponent1.Iterator;
    TransmitFile.filename := Edit4.Text;
    TransmitFile.filesize := FileSize(utf8tosys(Edit4.Text));
    Button7.Enabled := False;
    LTCPComponent1.SendMessage(ExtractFileName(Edit4.Text) + '~' + IntToStr(TransmitFile.filesize));
  End
  Else Begin
    Showmessage(format('Error could not open ' + LineEnding + '%s', [edit4.text]));
  End;
End;

Procedure TForm1.Button8Click(Sender: TObject);
Var
  aHost, aURI: String;
  aPort: word;
  Url: String;
Begin
  (*
   Auf www.Corpsman.de ist eine PHP Datei die macht folgendes :

    <?php
    echo $_SERVER['REMOTE_ADDR'];
    ?>

   *)
  url := 'https://corpsman.de/ip_info.php';
  DecomposeURL(URL, aHost, aURI, aPort);
  LHTTPClientComponent1.Host := aHost;
  LHTTPClientComponent1.URI := aURI;
  LHTTPClientComponent1.Port := aPort;
  LHTTPClientComponent1.SendRequest;
End;

Procedure TForm1.Button9Click(Sender: TObject);
Begin
  If OpenDialog2.Execute Then
    edit6.Text := systoutf8(OpenDialog2.FileName);
End;

Procedure TForm1.CheckBox1Change(Sender: TObject);
Begin
{$IFDEF Linux}
  If SSLAvailable Then LSSLSessionComponent2.SSLActive := CheckBox1.Checked;
{$ENDIF}
End;

Procedure TForm1.CheckBox4Change(Sender: TObject);
Begin
  If CheckBox4.Checked Then
    edit8.PasswordChar := #0
  Else
    edit8.PasswordChar := '*';
End;

Procedure TForm1.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Begin
  CloseAction := caFree;
  If LTCPComponent1.Connected Then Begin
    CloseAction := caNone; // make sure we quit gracefuly
    LTCPComponent1.Disconnect; // call disconnect (soft)
    Timer1.Enabled := True; // if time runs out, quit ungracefully
  End;
  If CloseAction <> canone Then Begin
    If assigned(Transmitbuffer) Then
      Transmitbuffer.Free;
    Transmitbuffer := Nil;
    If assigned(TransmitFile.Stream) Then
      TransmitFile.Stream.Free;
    TransmitFile.Stream := Nil;
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: boolean);
Begin
  isclosing := true;
End;

End.

