(******************************************************************************)
(* usynapsedownloader                                              04.12.2024 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Downloader that utilizes the httpSend class to download a    *)
(*               file and notify a application about the progress.            *)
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
(*               0.02 - ADD: Abort, cancels a running download                *)
(*                      FIX: HTTP errors (e.g. 404) were stored as file       *)
(*                      FIX: existing target was deleted before the download  *)
(*               0.03 - FIX: Abort crashed with a stack overflow              *)
(*                      FIX: incomplete downloads after a redirect were       *)
(*                      stored                                                *)
(*                      FIX: Follow_Links lost the port and used wrong        *)
(*                      headers                                               *)
(*                      FIX: progress after redirects and with lower case or  *)
(*                      missing Content-Length                                *)
(*                      FIX: AV if the file could not be written              *)
(*                                                                            *)
(******************************************************************************)
Unit usynapsedownloader;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, blcksock, httpsend, synautil;

Type

  TOnFileDownloadUpdateEvent = Procedure(Sender: TObject; aSize, aTotalSize: Int64) Of Object;

  { TSynapesDownloader }

  TSynapesDownloader = Class
  private
    fInstance: THTTPSend;
    aTotalSize, aFileSize: int64;
    Function Follow_Links(Connection: THTTPSend; BaseURL: String): Boolean;
    Procedure OnHookSocketStatus(Sender: TObject; Reason: THookSocketReason; Const Value: String);
  public
    OnFileDownloadUpdateEvent: TOnFileDownloadUpdateEvent;
    Abort: Boolean; // Auf true setzen (z.B. in OnFileDownloadUpdateEvent), um den laufenden Download abzubrechen

    Constructor Create; virtual;
    Destructor Destroy; override;

    Function DownloadFile(URL: String; Filename: String): Boolean;
  End;

Implementation

Uses
  ssl_openssl;

{ TSynapesDownloader }

(*
 * Verfolgt 302 und 301 Weiterleitungen
 * False, wenn die letzte Anfrage nicht vollständig beantwortet wurde
 *)

Function TSynapesDownloader.Follow_Links(Connection: THTTPSend; BaseURL: String
  ): Boolean;
  Function ExtractBaseURL(U: String): String;
  Var
    Prot, User, Pass, Host, Port, Path, Para: String;
  Begin
    Prot := '';
    User := '';
    Pass := '';
    Host := '';
    Port := '';
    Path := '';
    Para := '';
    ParseURL(u, Prot, User, Pass, Host, Port, Path, Para);
    result := Prot + '://' + host;
    If (Port <> '80') And (Port <> '443') Then result := result + ':' + Port;
    result := result + '/';
  End;
Var
  t: String;
  timeout, i: Integer;
Begin
  result := true;
  If BaseURL = '' Then exit;
  BaseURL := ExtractBaseURL(BaseURL);
  timeout := 20;
  While result And ((Connection.ResultCode = 303) Or (Connection.ResultCode = 302) Or (Connection.ResultCode = 301)) And (timeout >= 0) Do Begin
    dec(timeout);
    t := '';
    For i := 0 To Connection.Headers.Count - 1 Do Begin
      If pos('location:', lowercase(Connection.Headers[i])) = 1 Then Begin // Nicht Content-Location, Access-Control-Expose-Headers ..
        t := Connection.Headers[i];
        t := copy(t, pos(':', t) + 1, length(t));
        t := trim(t);
        If t = '' Then break;
        If pos('http', lowercase(t)) <> 1 Then Begin // Relative Links können in den Parametern auch ein http.. haben
          If t[1] = '/' Then delete(t, 1, 1);
          t := BaseURL + t;
        End;
        Connection.Headers.Clear;
        Connection.Document.Clear;
        BaseURL := ExtractBaseURL(t);
        aTotalSize := 0; // Die Antwort mit der Weiterleitung zählt nicht zum Download
        aFileSize := 0;
        result := Connection.HTTPMethod('GET', t);
        break;
      End;
    End;
    If t = '' Then Begin
      // das Location feld konnte im Header nicht gefunden werden.
      exit;
    End;
  End;
End;

Procedure TSynapesDownloader.OnHookSocketStatus(Sender: TObject;
  Reason: THookSocketReason; Const Value: String);
Var
  i: Integer;
  s: String;
  sa: TStringArray;
Begin
  If Not assigned(fInstance) Then exit;
  If Abort Then Begin
    fInstance.Abort; // Nicht AbortSocket, das ruft wieder OnStatus auf
    exit;
  End;
  If aTotalSize = 0 Then Begin
    // Read Filesize from Header
    For i := 0 To fInstance.Headers.Count - 1 Do Begin
      s := fInstance.Headers[i];
      If pos('content-length:', lowercase(s)) = 1 Then Begin
        sa := s.Split(':');
        If length(sa) = 2 Then Begin
          aTotalSize := StrToInt64Def(trim(sa[1]), 0);
        End;
      End;
    End;
  End
  Else Begin
    If Reason = HR_ReadCount Then Begin
      aFileSize := aFileSize + StrToInt64Def(value, 0);
      If assigned(OnFileDownloadUpdateEvent) Then Begin
        OnFileDownloadUpdateEvent(self, aFileSize, aTotalSize);
      End;
    End;
  End;
End;

Constructor TSynapesDownloader.Create;
Begin
  Inherited Create;
  OnFileDownloadUpdateEvent := Nil;
  Abort := false;
End;

Destructor TSynapesDownloader.Destroy;
Begin
  If assigned(fInstance) Then fInstance.free;
  fInstance := Nil;
  Inherited Destroy;
End;

Function TSynapesDownloader.DownloadFile(URL: String; Filename: String
  ): Boolean;
Var
  f: TFileStream;
  s, dir: String;
Begin
  result := false;
  If assigned(fInstance) Then fInstance.free;
  fInstance := Nil;
  // Das Ziel wird erst überschrieben, wenn der Download geklappt hat (fmCreate unten)
  Abort := false;
  aTotalSize := 0;
  aFileSize := 0;

  fInstance := THTTPSend.Create;

  // TODO: Proxy support ?
  //fInstance.ProxyHost := ProxyHost;
  //fInstance.ProxyPass := ProxyPass;
  //fInstance.ProxyPort := ProxyPort;
  //fInstance.ProxyUser := ProxyUser;

  fInstance.Sock.OnStatus := @OnHookSocketStatus;
  If Not (fInstance.HTTPMethod('GET', url) And Follow_Links(fInstance, url)) Then Begin
    s :=
      '\-fInstance.ResultCode: ' + inttostr(fInstance.ResultCode) + ' ; ' + fInstance.ResultString + LineEnding +
      '\-fInstance.Sock.LastError: ' + inttostr(fInstance.Sock.LastError) + ' ; ' + fInstance.Sock.LastErrorDesc + LineEnding +
      '\-fInstance.Sock.SSL.LastError: ' + inttostr(fInstance.Sock.SSL.LastError) + ' ; ' + fInstance.Sock.SSL.LastErrorDesc;
    fInstance.free;
    fInstance := Nil;
    Raise Exception.Create(s);
    exit;
  End;
  If fInstance.ResultCode <> 200 Then Begin
    s := 'Error, ' + url + ': HTTP ' + inttostr(fInstance.ResultCode) + ' ' + fInstance.ResultString;
    fInstance.free;
    fInstance := Nil;
    Raise Exception.Create(s);
    exit;
  End;
  If fInstance.Document.Size <> 0 Then Begin
    // Fertig melden, hat ja wohl geklappt ;)
    If assigned(OnFileDownloadUpdateEvent) Then Begin
      OnFileDownloadUpdateEvent(self, fInstance.Document.Size, fInstance.Document.Size);
    End;
    dir := ExtractFileDir(Filename);
    If dir <> '' Then Begin
      If Not ForceDirectories(dir) Then Begin
        s := 'Error, could not create: ' + ExtractFileDir(Filename);
        fInstance.free;
        fInstance := Nil;
        Raise Exception.Create(s);
        exit;
      End;
    End;
    f := Nil;
    Try
      f := TFileStream.Create(Filename, fmOpenWrite Or fmCreate);
      f.CopyFrom(fInstance.Document, fInstance.Document.Size);
      f.Free;
      result := true;
    Except
      On av: Exception Do Begin
        fInstance.free;
        fInstance := Nil;
        f.Free;
        Raise;
        exit;
      End;
    End;
  End;
  fInstance.free;
  fInstance := Nil;
End;

End.

