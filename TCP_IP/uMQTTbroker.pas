(******************************************************************************)
(* uMQTTbroker.pas                                                 13.10.2023 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : This is a really small MQTT broker for use with the Lnet     *)
(*               component.                                                   *)
(*                                                                            *)
(*               !! Attention !!                                              *)
(*                                                                            *)
(*               This is a work in Progress not all MQTT features are         *)
(*               implemented, nor fully understood.                           *)
(*                                                                            *)
(*               Whats working:                                               *)
(*                -listen on a port                                           *)
(*                -accept incomming connections (no checking, no logging)     *)
(*                -call callbacks when client send:                           *)
(*                 * CONNECT                                                  *)
(*                 * PUBLISH                                                  *)
(*                 * SUBSCRIBE (only informing, no implementation of features)*)
(*                 * PINGREQ                                                  *)
(*                                                                            *)
(*               So this component is only usefull if a client is directly    *)
(*               publishing to the broker and the brokers callbacks are used  *)
(*               to evaluate the published values.                            *)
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
(* Known Issues: it seems that the socket is not freeed correctly             *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - Support for Unsubsciption                             *)
(*               0.03 - FIX: packets longer than 127 bytes stopped the broker *)
(*                      if they arrived in several parts                      *)
(*                      FIX: more than one packet per receive event           *)
(*                      FIX: events and login state were taken from the wrong *)
(*                      client                                                *)
(*                      FIX: payload of QoS 0 messages was always empty       *)
(*                      FIX: SUBSCRIBE / UNSUBSCRIBE with more than one topic *)
(*                      FIX: check length of all received fields              *)
(*                      ADD: PUBREL (needed for QoS 2) and DISCONNECT         *)
(*                      FIX: close connection on protocol errors              *)
(*                                                                            *)
(******************************************************************************)

(*
 * Documentation: http://docs.oasis-open.org/mqtt/mqtt/v3.1.1/os/mqtt-v3.1.1-os.html
 *)

Unit uMQTTbroker;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, lNet;

// Table 2.1 - Control packet types
Const
  CPT_CONNECT = 1;
  CPT_CONNACK = 2;
  CPT_PUBLISH = 3;
  CPT_PUBACK = 4;
  CPT_PUBREC = 5;
  CPT_PUBREL = 6;
  CPT_PUBCOMP = 7;
  CPT_SUBSCRIBE = 8;
  CPT_SUBACK = 9;
  CPT_UNSUBSCRIBE = 10;
  CPT_UNSUBACK = 11;
  CPT_PINGREQ = 12;
  CPT_PINGRESP = 13;
  CPT_DISCONNECT = 14;
  //  CPT_RESERVED = 15;

Type
  (*
   * For each connection a separate client
   *)
  TClients = Record
    ID: Integer; // For External Reverences, always increasing number > 0
    Socket: TLSocket;
    RecvBytes: Array Of Byte;
    MQTTConnected: Boolean;
    // TODO: Add list of Subsribes and identifier
  End;

  // Figure 2.1
  TMQTTPacket = Record
    ControlPacketType: byte;
    Flags: byte;
    Payload: Array Of Byte;
  End;

  // Table 3.4
  TQoS = (QoS0, QoS1, QoS2);

  // Figure 3.27
  TReturn = (rQoS0, rQoS1, rQoS2, rFailure);

  TOnLog = Procedure(Sender: TObject; ClientID: integer; LogText: String) Of Object; // 0 = from Broker
  TOnSubscribeRequest = Function(Sender: TObject; ClientID: integer; PackageIdentifier: uint16; Subscription: String): TReturn Of Object;
  TOnUnSubscribeRequest = Procedure(Sender: TObject; ClientID: integer; PackageIdentifier: uint16; Subscription: String) Of Object;
  TOnPublishRequest = Procedure(Sender: TObject; ClientID: integer; aName, aPayload: String; DUP, Retain: Boolean) Of Object;
  TOnClientEvent = Procedure(Sender: TObject; ClientID: integer) Of Object;

  { TMQTTBroker }

  TMQTTBroker = Class
  private
    fClientIDs: integer;
    fconnection: TLTcp;
    fClients: Array Of TClients;

    Function GetListening: Boolean;
    Procedure OnAccept(aSocket: TLSocket);
    Procedure OnDisconnect(aSocket: TLSocket);
    Procedure OnReceive(aSocket: TLSocket);
    Procedure OnError(Const msg: String; aSocket: TLSocket);

    Function SocketToindex(Const aSocket: TLSocket): integer;

    (*
     * Versucht aus den bereits empfangenen Daten ein "komplettes" zu extrahieren
     *)
    Function TryExtractaPacket(Clientindex: Integer; Out aPacket: TMQTTPacket): Boolean;

    (*
     * Behandelt alle Packete außer das Connect Packet
     *)
    Procedure HandlePacket(Clientindex: Integer; Const aPacket: TMQTTPacket);

    (*
     * Jedes Packet hat seinen eigenen Event Handler, damit das besser "Maintainbar" ist.
     *)
    Procedure HandleConnectPacket(Clientindex: Integer; Const aPacket: TMQTTPacket);
    Procedure HandleSubscribePacket(Clientindex: Integer; Const aPacket: TMQTTPacket);
    Procedure HandleUnSubscribePacket(Clientindex: Integer; Const aPacket: TMQTTPacket);
    Procedure HandlePublishPacket(Clientindex: Integer; Const aPacket: TMQTTPacket);
    Procedure HandlePubRelPacket(Clientindex: Integer; Const aPacket: TMQTTPacket);
    Procedure HandlePingPacket(Clientindex: Integer; Const aPacket: TMQTTPacket);

    (*
     * Liest ab Offset einen String (2 Byte Länge + Inhalt) und setzt Offset dahinter
     * False, wenn das Packet dafür zu kurz ist.
     *)
    Function ReadString(Const aPacket: TMQTTPacket; Var Offset: Integer; Out Value: String): Boolean;

    (*
     * Der Client hält sich nicht an das Protokoll, dann muss die Verbindung getrennt werden
     *)
    Procedure DropClient(Clientindex: Integer; Const Reason: String);

    Procedure Log(ClientID: integer; Const aValue: String);
  public
    Port: integer; // Default 1883

    OnLog: TOnLog; // Callback for internal "logging" informations

    OnAcceptMQTTClient: TOnClientEvent;
    OnSubscribeRequest: TOnSubscribeRequest;
    OnUnSubscribeRequest: TOnUnSubscribeRequest;
    OnPublishRequest: TOnPublishRequest;
    OnPingEvent: TOnClientEvent;

    Property Listening: Boolean read GetListening;

    Constructor Create(Const aConnection: TLTcp); virtual;
    Destructor Destroy(); override;

    Function Listen: Boolean;
    Procedure Disconnect;

    Procedure CallAction(); // Only needed if TLTcp is not LCL-Component (console mode applications)
  End;

Implementation

Procedure Nop;
Begin

End;

{ TMQTTBroker }

Constructor TMQTTBroker.Create(Const aConnection: TLTcp);
Begin
  Inherited create();
  fconnection := aConnection;
  Port := 1883;
  // TODO: ggf. die Orig Events als Callback puffern und diese auch aufrufen
  fconnection.OnAccept := @OnAccept;
  fconnection.OnDisconnect := @OnDisconnect;
  fconnection.OnReceive := @OnReceive;
  fconnection.OnError := @OnError;

  OnLog := Nil;

  OnAcceptMQTTClient := Nil;
  OnSubscribeRequest := Nil;
  OnUnSubscribeRequest := Nil;
  OnPublishRequest := Nil;
  OnPingEvent := Nil;

  fClients := Nil;
End;

Destructor TMQTTBroker.Destroy;
Begin
  If fconnection.Connected Then fconnection.Disconnect(true);
  fconnection.OnAccept := Nil;
  fconnection.OnDisconnect := Nil;
  fconnection.OnReceive := Nil;
  fconnection.OnError := Nil;
  // Connection is not owned -> so no fconnection.free; !
End;

Function TMQTTBroker.Listen: Boolean;
Begin
  Disconnect;
  setlength(fClients, 0);
  result := fconnection.Listen(Port);
  If result Then Begin
    fClientIDs := 0;
    log(0, 'Start listening on port: ' + inttostr(Port));
  End;
End;

Procedure TMQTTBroker.Disconnect;
Begin
  If fconnection.Connected Then Begin
    fconnection.Disconnect(true);
    CallAction;
  End;
End;

Procedure TMQTTBroker.CallAction;
Begin
  fconnection.CallAction;
End;

Procedure TMQTTBroker.OnAccept(aSocket: TLSocket);
Begin
  setlength(fClients, high(fClients) + 2);
  inc(fClientIDs);
  fClients[high(fClients)].Socket := aSocket;
  fClients[high(fClients)].ID := fClientIDs;
  fClients[high(fClients)].RecvBytes := Nil;
  fClients[high(fClients)].MQTTConnected := false;
  log(fClientIDs, 'Accepted connection');
End;

Function TMQTTBroker.GetListening: Boolean;
Begin
  result := fconnection.Connected;
End;

Procedure TMQTTBroker.OnDisconnect(aSocket: TLSocket);
Var
  ci, i, j: Integer;
Begin
  // Den Client aus der Liste der Bekannten werfen
  For i := 0 To high(fClients) Do Begin
    If fClients[i].Socket = aSocket Then Begin
      ci := fClients[i].ID;
      For j := i To high(fClients) - 1 Do Begin
        fClients[j] := fClients[j + 1];
      End;
      setlength(fClients, high(fClients));
      log(ci, 'Client disconnected');
      exit;
    End;
  End;
  log(0, 'Lost unknown connection');
End;

Procedure TMQTTBroker.OnReceive(aSocket: TLSocket);
Const
  BuffSize = 2048;
Var
  index: integer;
  Buffer: Array[0..2047] Of byte;
  BytesCount, i: Integer;
  aIndex: SizeInt;
  aPacket: TMQTTPacket;
Begin
  index := SocketToindex(aSocket);
  If index < 0 Then Begin // Wir kennen den Socket nicht -> Platt machen
    aSocket.Disconnect(true);
    exit;
  End;
  // Wir müssen immer lesen, was der Socket gelesen hat, sonst wirds ganz unschön..
  BytesCount := aSocket.Get(Buffer[0], BuffSize);
  While BytesCount > 0 Do Begin
    // TODO: Das könnte man Performanter implementieren ...
    // Die Daten an den Aktuellen Lese Speicher anfügen
    aIndex := length(fClients[index].RecvBytes);
    setlength(fClients[index].RecvBytes, aIndex + BytesCount);
    For i := 0 To BytesCount - 1 Do Begin
      fClients[index].RecvBytes[aIndex + i] := Buffer[i];
    End;
    // Nach jedem Lesen Versuchen wir MQTT Packete zu empfangen, es können auch mehrere auf einmal angekommen sein.
    While TryExtractAPacket(index, aPacket) Do Begin
      If fClients[index].MQTTConnected Then Begin
        HandlePacket(index, aPacket);
      End
      Else Begin
        HandleConnectPacket(index, aPacket);
      End;
      index := SocketToindex(aSocket);
      If index < 0 Then exit;
      If aSocket.ConnectionStatus <> scConnected Then exit; // Die Verbindung wurde beim Behandeln getrennt
    End;
    If aSocket.ConnectionStatus <> scConnected Then exit;
    BytesCount := aSocket.Get(Buffer[0], BuffSize);
  End;
End;

Procedure TMQTTBroker.OnError(Const msg: String; aSocket: TLSocket);
Var
  index: integer;
Begin
  index := SocketToindex(aSocket);
  If index >= 0 Then Begin
    Log(fClients[index].ID, 'Error: ' + msg);
  End
  Else Begin
    Log(0, 'Error: ' + msg);
  End;
  // OnDisconnect(aSocket); -- This causes a endlessloop we have to trust L-net to call the "Disconnect" event !
End;

Function TMQTTBroker.SocketToindex(Const aSocket: TLSocket): integer;
Var
  i: Integer;
Begin
  result := -1;
  For i := 0 To high(fClients) Do Begin
    If fClients[i].Socket = aSocket Then Begin
      result := i;
      exit;
    End;
  End;
End;

Function TMQTTBroker.TryExtractaPacket(Clientindex: Integer; Out
  aPacket: TMQTTPacket): Boolean;
Var
  RemainingLength, i, Multiplier, aPayloadStartIndex: Integer;
  EncodedByte: uint8;
Begin
  result := false;
  If Clientindex > high(fClients) Then exit; // Der Client wurde mittlerweile frei gegeben ..
  // Der Fixed Header hat auf jeden Fall 2 Byte
  If length(fClients[Clientindex].RecvBytes) < 2 Then exit;
  // Decoding the Remaining Length
  aPayloadStartIndex := 1;
  Multiplier := 1;
  RemainingLength := 0;
  Repeat
    If aPayloadStartIndex > high(fClients[Clientindex].RecvBytes) Then exit; // Die Länge der Remaining Bytes wurde noch nicht Vollständig eingelesen -> Raus
    If aPayloadStartIndex > 4 Then Begin // Die Länge ist mit maximal 4 Bytes codiert
      DropClient(Clientindex, 'invalid packet length');
      exit;
    End;
    EncodedByte := fClients[Clientindex].RecvBytes[aPayloadStartIndex];
    RemainingLength := RemainingLength + (EncodedByte And $7F) * Multiplier;
    Multiplier := Multiplier * 128;
    inc(aPayloadStartIndex); // Switch to next Byte
  Until ((EncodedByte And $80) = 0);
  // Nachricht vollständig empfangen ?
  If length(fClients[Clientindex].RecvBytes) < RemainingLength + aPayloadStartIndex Then exit;
  // Nachricht ist Vollständig -> Auslesen und den Empfangspuffer entsprechend verkürzen
  result := true;
  aPacket.ControlPacketType := (fClients[Clientindex].RecvBytes[0] Shr 4) And $F;
  aPacket.Flags := (fClients[Clientindex].RecvBytes[0]) And $F;
  setlength(aPacket.Payload, RemainingLength);
  For i := 0 To RemainingLength - 1 Do Begin
    aPacket.Payload[i] := fClients[Clientindex].RecvBytes[i + aPayloadStartIndex];
  End;
  For i := RemainingLength + aPayloadStartIndex To length(fClients[Clientindex].RecvBytes) - 1 Do Begin
    fClients[Clientindex].RecvBytes[i - RemainingLength - aPayloadStartIndex] := fClients[Clientindex].RecvBytes[i];
  End;
  setlength(fClients[Clientindex].RecvBytes, length(fClients[Clientindex].RecvBytes) - aPayloadStartIndex - RemainingLength);
End;

Procedure TMQTTBroker.HandleConnectPacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);

  Procedure SendCONN_ACK(ReturnCode: uint8); // Antwort auf das Connect Packet
  Var
    a: Array Of byte;
  Begin
    a := Nil;
    setlength(a, 4);
    a[0] := CPT_CONNACK Shl 4;
    a[1] := 2; // Remaining Length = 2
    a[2] := 0; // Connect Acknowledge Flags: SP = 0
    a[3] := ReturnCode; // Connect Return Code: = 0
    fClients[Clientindex].Socket.Send(a[0], length(a));
  End;

  Procedure RejectLogin(ReturnCode: uint8); // Nach einer Ablehnung muss der Server die Verbindung trennen
  Begin
    SendCONN_ACK(ReturnCode);
    log(fClients[Clientindex].ID, 'Login rejected');
    fClients[Clientindex].Socket.Disconnect(true);
  End;

Const
  ConnAccepted = 0;
  ConnUnacceptableProtocolVersion = 1;
  ConnIdentifierRejected = 2;
  ConnServerUnavailable = 3;
  ConnBadUsernameOrPassword = 4;
  ConnNotauthorized = 5;

Var
  KeepAlive: UInt16;
  ConnectFlags: uint8;
Begin
  (*
   * Der Aufbau des Connect Packetes ist vorgeschrieben als:
   * <Protocol Name><Protocol Level><Connect Flags><Keep Alive>
   *)
  //       | -- Payload beginnt mit [0] !
  // 10 3E 00 04 4D 51 54 54 04 26 02 EE 00 0A 77 61 74 65 72 6D 65 74 65 72 00 15 77 61 74 65 72 6D 65 74 65 72 2F 63 6F 6E 6E 65 63 74 69 6F 6E 00 0F 63 6F 6E 6E 65 63 74 69 6F 6E 20 6C 6F 73 74
  // +++++ =Header
  //       +++++++++++++++++ =<4>MQTT
  //                         ++ Protokol Level =<4>
  //                            ++ Connect Flags = (Will Retain, Will Flag, Clean Session)
  //                               +++++ =Keep Alive
  If (aPacket.ControlPacketType <> CPT_CONNECT) Or
    (length(aPacket.Payload) < 10) Then Begin // Die Länge bis zu den Connect Flags schon mal vor Prüfen
    DropClient(Clientindex, 'first packet is not a valid connect request');
    exit;
  End;
  (*
   * Prüfung <Protocol Name> => 00 04 "MQTT"
   *)
  If (aPacket.Payload[0] <> 0) Or
    (aPacket.Payload[1] <> 4) Or
    (aPacket.Payload[2] <> ord('M')) Or
    (aPacket.Payload[3] <> ord('Q')) Or
    (aPacket.Payload[4] <> ord('T')) Or
    (aPacket.Payload[5] <> ord('T')) Then Begin
    RejectLogin(ConnUnacceptableProtocolVersion);
    exit;
  End;
  // Prüfen Protokol Level = 4
  If (aPacket.Payload[6] <> 4) Then Begin
    RejectLogin(ConnUnacceptableProtocolVersion);
    exit;
  End;
  // Prüfen ob das Reserved Flag = 0
  ConnectFlags := aPacket.Payload[7];
  If (ConnectFlags And $01 <> 0) Then Begin
    RejectLogin(ConnNotauthorized);
    exit;
  End;
  KeepAlive := (aPacket.Payload[8] Shl 8) Or (aPacket.Payload[9]); // in S
  // 3.1.3 Payload
  // The payload of the CONNECT Packet contains one or more length-prefixed fields, whose presence is determined by the flags in the variable header. These fields, if present, MUST appear in the order Client Identifier, Will Topic, Will Message, User Name, Password [MQTT-3.1.3-1].
  // TODO: die Payload könnte man auch auswerten ...
  SendCONN_ACK(ConnAccepted);
  fClients[Clientindex].MQTTConnected := true;
  If assigned(OnAcceptMQTTClient) Then OnAcceptMQTTClient(self, fClients[Clientindex].ID);
End;

Procedure TMQTTBroker.HandleSubscribePacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  PackageIdentifier: uint16;

  Subscribtion: String;
  Offset, cnt, i: Integer;
  a: Array Of Byte;
  Results: Array Of Byte;
  q: TReturn;
Begin
  //                            +++++= Package Subscribtion
  // Unknown package: 8 2 [31]: 00 0A 00 1A 77 61 74 65 72 6D 65 74 65 72 2F 63 74 72 6C 2F 66 6C 6F 77 5F 73 74 61 72 74 00
  // Unknown package: 8 2 [33]: 00 0B 00 1C 77 61 74 65 72 6D 65 74 65 72 2F 63 74 72 6C 2F 73 65 74 5F 70 72 65 76 61 6C 75 65 00
  If length(aPacket.Payload) < 2 Then Begin
    DropClient(Clientindex, 'invalid subscribe request');
    exit;
  End;
  PackageIdentifier := aPacket.Payload[0] Shl 8 Or aPacket.Payload[1];
  //  log(format('Subsribe: %0.4X : %s', [PackageIdentifier, Subscribtion]));
  // Subsribe: 0011 : watermeter/ctrl/flow_start
  // Subsribe: 0012 : watermeter/ctrl/set_prevalue

  // Da gibt es ganz viel : http://docs.oasis-open.org/mqtt/mqtt/v3.1.1/os/mqtt-v3.1.1-os.html#_Topic_wildcards

  // das "/" ist ein Topic level separator -> quasi wie ein Verzeichnis Separator
  // das "#" ist ein Wildcard -> damit kann dann quasi gefilter werden.
  // das "+" ist ein Wildcard -> damit kann dann quasi gefilter werden aber nur 1 Level, was auch immer das heist ...

  // Es können mehrere Topics in einem Packet angefragt werden, zu jedem gehört noch 1 Byte QoS
  Offset := 2;
  Results := Nil;
  Repeat
    If (Not ReadString(aPacket, Offset, Subscribtion)) Or (Offset > high(aPacket.Payload)) Then Begin
      DropClient(Clientindex, 'invalid subscribe request');
      exit;
    End;
    inc(Offset); // Requested QoS
    If assigned(OnSubscribeRequest) Then Begin
      q := OnSubscribeRequest(self, fClients[Clientindex].ID, PackageIdentifier, Subscribtion);
    End
    Else Begin
      // Eine Exception würde hier die Ereignisbehandlung von L-net dauerhaft blockieren
      log(fClients[Clientindex].ID, 'Error, a client want to subsribe, but no callback is defined.');
      q := rFailure;
    End;
    setlength(Results, length(Results) + 1);
    // Add Result from Application
    Case q Of
      rQoS0: Results[high(Results)] := 0;
      rQoS1: Results[high(Results)] := 1;
      rQoS2: Results[high(Results)] := 2;
      rFailure: Results[high(Results)] := $80;
    End;
  Until Offset > high(aPacket.Payload);

  // --> Verlangte Antwort SUBACK
  a := Nil;
  setlength(a, 7 + length(Results));
  a[0] := CPT_SUBACK Shl 4;
  cnt := length(Results) + 2; // Länge der Payload, 7-Bit weise codiert
  i := 1;
  Repeat
    a[i] := cnt And $7F;
    cnt := cnt Shr 7;
    If cnt <> 0 Then a[i] := a[i] Or $80;
    inc(i);
  Until cnt = 0;
  a[i] := (PackageIdentifier Shr 8) And $FF; // Repeat Package Subscribtion
  a[i + 1] := PackageIdentifier And $FF; // Repeat Package Subscribtion
  move(Results[0], a[i + 2], length(Results));
  fClients[Clientindex].Socket.Send(a[0], i + 2 + length(Results));
End;

Procedure TMQTTBroker.HandleUnSubscribePacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  PacketIdentifier: uint16;
  Subscribtion: String;
  a: Array Of Byte;
  Offset: Integer;
Begin
  If length(aPacket.Payload) < 2 Then Begin
    DropClient(Clientindex, 'invalid unsubscribe request');
    exit;
  End;
  PacketIdentifier := aPacket.Payload[0] Shl 8 Or aPacket.Payload[1];
  // Es können mehrere Topics in einem Packet abgemeldet werden
  Offset := 2;
  Repeat
    If Not ReadString(aPacket, Offset, Subscribtion) Then Begin
      DropClient(Clientindex, 'invalid unsubscribe request');
      exit;
    End;
    If assigned(OnUnSubscribeRequest) Then Begin
      OnUnSubscribeRequest(self, fClients[Clientindex].ID, PacketIdentifier, Subscribtion);
    End
    Else Begin
      log(fClients[Clientindex].ID, 'Error, a client want to unsubsribe, but no callback is defined.');
    End;
  Until Offset > high(aPacket.Payload);
  a := Nil;
  setlength(a, 4);
  a[0] := CPT_UNSUBACK Shl 4;
  a[1] := 2;
  a[2] := (PacketIdentifier Shr 8) And $FF; //Packet Identifier MSB
  a[3] := (PacketIdentifier) And $FF; //Packet Identifier LSB
  fClients[Clientindex].Socket.Send(a[0], length(a));
End;

Procedure TMQTTBroker.HandlePublishPacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  PackageIdentifier: uint16;
  QoSLevel: byte;
  Retain, DUP: Boolean;
  Payload, Name: String;
  Offset: Integer;
  a: Array Of Byte;
Begin
  a := Nil;
  dup := (aPacket.Flags And $08 = $08); // Wenn True, dann wurde das Packet wiederhohlt gesendet
  QoSLevel := (aPacket.Flags And $06) Shr 1; // 0, 1, 2 = valid, 3 = Fehler -> Abbruch der Verbindung !
  Retain := (aPacket.Flags And $01 = $01); // if true, than the server should store this value !
  // Payload is: Topic Name, Packet Identifier (only if QoS > 0), Application Message
  Offset := 0;
  If (QoSLevel = 3) Or (Not ReadString(aPacket, Offset, Name)) Or
    ((QoSLevel <> 0) And (Offset + 1 > high(aPacket.Payload))) Then Begin
    DropClient(Clientindex, 'invalid publish request');
    exit;
  End;
  //  Unknown package: 3 2 [31]: 00 11 77 61 74 65 72 6D 65 74 65 72 2F 73 74 61 74 75 73 00 21 54 61 6B 65 20 49 6D 61 67 65
  PackageIdentifier := 0;
  Payload := '';
  If QoSLevel In [1, 2] Then Begin
    PackageIdentifier := (aPacket.Payload[Offset] Shl 8) Or aPacket.Payload[Offset + 1];
    Offset := Offset + 2;
  End;
  If Offset <= high(aPacket.Payload) Then Begin
    setlength(Payload, length(aPacket.Payload) - Offset);
    move(aPacket.Payload[Offset], Payload[1], length(Payload));
  End;
  If assigned(OnPublishRequest) Then Begin
    OnPublishRequest(self, fClients[Clientindex].ID, Name, Payload, DUP, Retain);
  End
  Else Begin
    log(fClients[Clientindex].ID, 'Error, a client published a value, but no callback is defined.');
  End;
  // Berechnen der Antwort
  Case QoSLevel Of
    0: Begin
        // Nothing, QoS0 will not be replied to.
      End;
    1: Begin // PUBACK
        setlength(a, 4);
        a[0] := CPT_PUBACK Shl 4;
        a[1] := 2;
        a[2] := (PackageIdentifier Shr 8) And $FF;
        a[3] := (PackageIdentifier) And $FF;
        fClients[Clientindex].Socket.Send(a[0], length(a));
      End;
    2: Begin // PUBREC
        setlength(a, 4);
        a[0] := CPT_PUBREC Shl 4;
        a[1] := 2;
        a[2] := (PackageIdentifier Shr 8) And $FF;
        a[3] := (PackageIdentifier) And $FF;
        fClients[Clientindex].Socket.Send(a[0], length(a));
      End;
  End;
End;

Procedure TMQTTBroker.HandlePubRelPacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  a: Array Of byte;
Begin
  // 2. Teil von QoS 2: PUBLISH -> PUBREC -> PUBREL -> PUBCOMP
  If length(aPacket.Payload) < 2 Then Begin
    DropClient(Clientindex, 'invalid pubrel');
    exit;
  End;
  a := Nil;
  setlength(a, 4);
  a[0] := CPT_PUBCOMP Shl 4;
  a[1] := 2;
  a[2] := aPacket.Payload[0]; //Packet Identifier MSB
  a[3] := aPacket.Payload[1]; //Packet Identifier LSB
  fClients[Clientindex].Socket.Send(a[0], length(a));
End;

Procedure TMQTTBroker.HandlePingPacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  a: Array Of byte;
Begin
  // 2023.10.13 19:06:10 Unknown package: 12 0 [0]:
  a := Nil;
  setlength(a, 2);
  a[0] := CPT_PINGRESP Shl 4;
  a[1] := 0;
  fClients[Clientindex].Socket.Send(a[0], length(a));
  If Assigned(OnPingEvent) Then Begin
    OnPingEvent(self, fClients[Clientindex].ID);
  End;
End;

Function TMQTTBroker.ReadString(Const aPacket: TMQTTPacket;
  Var Offset: Integer; Out Value: String): Boolean;
Var
  len: Integer;
Begin
  result := false;
  Value := '';
  If Offset + 2 > length(aPacket.Payload) Then exit;
  len := (aPacket.Payload[Offset] Shl 8) Or aPacket.Payload[Offset + 1];
  Offset := Offset + 2;
  If Offset + len > length(aPacket.Payload) Then exit;
  If len > 0 Then Begin
    setlength(Value, len);
    move(aPacket.Payload[Offset], Value[1], len);
  End;
  Offset := Offset + len;
  result := true;
End;

Procedure TMQTTBroker.DropClient(Clientindex: Integer; Const Reason: String);
Begin
  Log(fClients[Clientindex].ID, 'Drop client due to ' + Reason);
  fClients[Clientindex].Socket.Disconnect(true); // Das OnDisconnect Event kommt dann von L-net
End;

Procedure TMQTTBroker.HandlePacket(Clientindex: Integer;
  Const aPacket: TMQTTPacket);
Var
  s: String;
  i: Integer;
Begin
  Case aPacket.ControlPacketType Of
    CPT_CONNECT: Begin
        // Ein erneutes Connect Packet -> Fehler Abbruch und Raus
        Log(fClients[Clientindex].ID, 'Drop client due to invalid second connect request');
        fClients[Clientindex].Socket.Disconnect(true);
        exit;
      End;
    //    CPT_CONNACK: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    CPT_PUBLISH: HandlePublishPacket(Clientindex, aPacket);
    //    CPT_PUBACK: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    //    CPT_PUBREC: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    CPT_PUBREL: HandlePubRelPacket(Clientindex, aPacket);
    //    CPT_PUBCOMP:
    CPT_SUBSCRIBE: HandleSubscribePacket(Clientindex, aPacket);
    //    CPT_SUBACK: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    CPT_UNSUBSCRIBE: HandleUnSubscribePacket(Clientindex, aPacket);
    //    CPT_UNSUBACK: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    CPT_PINGREQ: HandlePingPacket(Clientindex, aPacket);
    //    CPT_PINGRESP: -- Das Gibts auf dem Server gar nicht ist ja eine Antwort
    CPT_DISCONNECT: fClients[Clientindex].Socket.Disconnect(true); // Der Client meldet sich ordentlich ab
    //  CPT_RESERVED = 15;
  Else Begin
      // Alles was wir nicht kennen wird raus geloggt
      s := '';
      For i := 0 To high(aPacket.Payload) Do Begin
        s := s + format(' %0.2X', [aPacket.Payload[i]]);
      End;
      Log(fClients[Clientindex].ID, 'Unknown package: ' + format('%d %d [%d]:' + s, [aPacket.ControlPacketType, aPacket.Flags, length(aPacket.Payload)]));
    End;
  End;
End;

Procedure TMQTTBroker.Log(ClientID: integer; Const aValue: String);
Begin
  If assigned(OnLog) Then Begin
    OnLog(self, ClientID, aValue);
  End;
End;

End.

