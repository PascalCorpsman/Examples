(******************************************************************************)
(* MCP Demo                                                        30.11.2026 *)
(*                                                                            *)
(* Version     : 0.02                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Demo application for umcp.pas. Simulates a smart home        *)
(*               whose devices can be listed and switched by an LLM client    *)
(*               via MCP.                                                     *)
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
(*               0.02 - FIX: set_device_state always answered with an empty   *)
(*                      text                                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls,
  lNetComponents, umcp, uJSON, lNet;

Type

  TDevice = Record
    Name: String;
    _type: String;
    ID: String;
    State: Boolean; // True = an
    Image: TImage;
    BaseIndex: Integer; // Off Zustand Index in der Imageliste
  End;

  TRoom = Record
    Name: String;
    ID: String;
    Location: String;
    Devices: Array Of TDevice;
  End;

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    Image1: TImage;
    Image10: TImage;
    Image11: TImage;
    Image12: TImage;
    Image13: TImage;
    Image14: TImage;
    Image15: TImage;
    Image16: TImage;
    Image17: TImage;
    Image18: TImage;
    Image19: TImage;
    Image2: TImage;
    Image20: TImage;
    Image21: TImage;
    Image22: TImage;
    Image3: TImage;
    Image4: TImage;
    Image5: TImage;
    Image6: TImage;
    Image7: TImage;
    Image8: TImage;
    Image9: TImage;
    ImageList1: TImageList;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    LTCPComponent1: TLTCPComponent;
    Procedure Button1Click(Sender: TObject);
    Procedure FormClose(Sender: TObject; Var CloseAction: TCloseAction);
    Procedure FormCreate(Sender: TObject);
    Procedure DeviceClick(Sender: TObject);
    Procedure LTCPComponent1Accept(aSocket: TLSocket);
    Procedure LTCPComponent1Disconnect(aSocket: TLSocket);
  private
    fRooms: Array Of troom;
    fMCPServer: TMCPServer;

    Function Onset_device_state(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;
    Function OnGet_home_devices(Sender: TObject; Const aArguments: TJSONObj): TMCPToolCallbackResult;

    Function SetDeviceState(aDevice, aState: String): Boolean;
  public

  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Function Device(_type, name, ID: String; State: Boolean; Const aImage: TImage): TDevice;
Begin
  result._type := _type;
  result.Name := Name;
  result.ID := ID;
  result.State := State;
  result.Image := aImage;
  result.BaseIndex := aImage.ImageIndex;
End;

Function Room(Name, Location, ID: String; Const devices: Array Of TDevice): TRoom;
Var
  i: Integer;
Begin
  Result.Name := Name;
  Result.ID := ID;
  Result.Location := Location;
  result.Devices := Nil;
  setlength(result.Devices, length(devices));
  For i := 0 To high(devices) Do Begin
    result.Devices[i] := devices[i];
  End;
End;

Function RoomToString(Const aRoom: TRoom): String;
Var
  i: Integer;
Begin
  (*
   * Die Goldene Regel, wenn es der Mensch gut versteht, versteht es auch das LLM
   * Markdown wäre hier ebenfalls denkbar ;)
   *)
  result := 'Room: ' + aRoom.Name + ' ' + aRoom.Location + ' (Room-ID: ' + aRoom.ID + ')' + LineEnding;
  For i := 0 To high(aRoom.Devices) Do Begin
    result := result +
      '  Device: ' + aRoom.Devices[i].Name + LineEnding +
      '    Type: ' + aRoom.Devices[i]._type + LineEnding +
      '    Device-ID: ' + aRoom.Devices[i].ID + LineEnding +
      '    State: ' + BoolToStr(aRoom.Devices[i].State, 'On', 'Off') + LineEnding;
  End;
  result := result + LineEnding;
End;

Function RoomToJSON(Const aRoom: TRoom): TJSONObj;
Var
  jn, jn2: TJSONNode;
  ja: TJSONArray;
  i: Integer;
Begin
  jn := TJSONNode.Create;
  jn.AddObj(TJSONValue.Create('id', aRoom.ID, true));
  jn.AddObj(TJSONValue.Create('name', aRoom.Name, true));
  jn.AddObj(TJSONValue.Create('location', aRoom.Location, true));
  If assigned(aRoom.Devices) Then Begin
    ja := TJSONArray.Create;
    jn.AddObj(TJSONNodeObj.Create('devices', ja));
    For i := 0 To high(aRoom.Devices) Do Begin
      jn2 := TJSONNode.Create;
      jn2.AddObj(TJSONValue.Create('id', aRoom.Devices[i].ID, true));
      jn2.AddObj(TJSONValue.Create('name', aRoom.Devices[i].Name, true));
      jn2.AddObj(TJSONValue.Create('type', aRoom.Devices[i]._type, true));
      jn2.AddObj(TJSONValue.Create('state', BoolToStr(aRoom.Devices[i].State, 'true', 'false'), false));
      ja.AddObj(jn2);
    End;
  End;
  result := jn;
End;

{ TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
  Procedure AddRoom(Const aRoom: TRoom);
  Begin
    setlength(fRooms, high(fRooms) + 2);
    fRooms[high(fRooms)] := aRoom;
  End;

Var
  Info: TServerInfo;
  Prompt: TMCPPrompt;
Begin
  caption := 'MCP Home Assist demo server by Corpsman, www.Corpsman.de';
  label2.caption := '0';
  label4.caption := '0';
  fMCPServer := TMCPServer.Create(LTCPComponent1);
  info.Name := 'MCP Demo Server';
  info.Title := 'MCP Home Assist demo server';
  info.Version := '0.02';

  fMCPServer.RegisterTool('get_home_devices',
    'Returns all rooms and devices in the smart home. Call this tool first whenever you need a device ID or do not know which devices exist.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {}' +
    '}'
    ),
    @OnGet_home_devices
    );

  fMCPServer.RegisterTool('set_device_state',
    'Schaltet ein bestimmtes Gerät anhand seiner Geräte-ID ein oder aus.',
    StringToJSONObject(
    '{' +
    '  "type": "object",' +
    '  "properties": {' +
    '    "device_id": {' +
    '      "type": "string",' +
    '      "description": "Turns a device on or off using a device ID returned by get_home_devices."' +
    '    },' +
    '    "state": {' +
    '      "type": "boolean",' +
    '      "description": "true zum Einschalten, false zum Ausschalten"' +
    '    }' +
    '  },' +
    '  "required": ["device_id", "state"]' +
    '}'
    ),
    @Onset_device_state
    );

  Prompt.Name := 'analyze_home';
  Prompt.Title := 'Smart Home analysieren';
  Prompt.Description := 'Analysiert den Zustand des Smart Homes';
  Prompt.Arguments := Nil;
  Prompt.Messages := TJSONArray(StringToJSONObject(
    '[' +
    '  {' +
    '    "role": "user",' +
    '    "content": {' +
    '      "type": "text",' +
    '      "text": "Analysiere den aktuellen Zustand meines Smart Homes. Verwende die verfügbaren Tools, um die Geräte abzufragen, und weise mich auf ungewöhnliche Zustände hin."' +
    '    }' +
    '  }' +
    ']'
    ));

  fMCPServer.RegisterPrompt(Prompt);

  fMCPServer.Listen(8000, info);
  fRooms := Nil;
  // EG
  AddRoom(Room('Küche', 'EG', '0',
    [device('Lampe', 'Deckenlampe', '0_0', false, Image4),
    device('Gerät', 'Kaffeemaschine', '0_1', false, Image17)]));
  AddRoom(Room('Wohnzimmer', 'EG', '1',
    [device('Lampe', 'Deckenlampe', '1_0', false, Image5),
    device('Gerät', 'Fernseher', '1_1', false, Image12),
      device('Gerät', 'Termostat', '1_2', false, Image13)]));
  AddRoom(Room('Flur', 'EG', '2',
    [device('Lampe', 'Deckenlampe', '2_0', false, Image6)]));
  AddRoom(Room('Klo', 'EG', '3',
    [device('Lampe', 'Wandlampe', '3_0', false, Image3)]));
  AddRoom(Room('Garage', 'EG', '4',
    [device('Lampe', 'Deckenlampe', '4_0', false, Image22),
    device('Gerät', 'Kamera', '4_1', false, Image21),
      device('Gerät', 'Tor', '4_2', false, Image14)
      ]));
  // 1. Stock
  AddRoom(Room('Kind1', 'OG', '10',
    [device('Lampe', 'Deckenlampe', '10_0', false, Image7),
    device('Lampe', 'Sternenhimmel', '10_1', false, Image19)]));
  AddRoom(Room('Kind2', 'OG', '11',
    [device('Lampe', 'Deckenlampe', '11_0', false, Image8),
    device('Gerät', 'PC', '11_1', false, Image18)]));
  AddRoom(Room('Bad', 'OG', '12',
    [device('Lampe', 'Deckenlampe', '12_0', false, Image9),
    device('Gerät', 'Waschmaschine', '12_1', false, Image20)]));
  AddRoom(Room('Flur', 'OG', '13',
    [device('Lampe', 'Deckenlampe', '13_0', false, Image11)]));
  AddRoom(Room('Schlafzimmer', 'OG', '14',
    [device('Lampe', 'Deckenlampe', '14_0', false, Image10),
    device('Gerät', 'Kamera', '14_1', false, Image16),
      device('Gerät', 'Bettsensor', '14_2', false, Image15)]));
End;

Procedure TForm1.DeviceClick(Sender: TObject);
Var
  i, j: Integer;
Begin
  // Gerät an / Aus schalten
  For i := 0 To high(fRooms) Do Begin
    For j := 0 To high(fRooms[i].Devices) Do Begin
      If fRooms[i].Devices[j].Image = sender Then Begin
        SetDeviceState(fRooms[i].Devices[j].ID, BoolToStr(Not fRooms[i].Devices[j].State, 'true', 'false'));
        exit;
      End;
    End;
  End;
End;

Procedure TForm1.LTCPComponent1Accept(aSocket: TLSocket);
Begin
  label2.caption := inttostr(strtoint(label2.caption) + 1);
End;

Procedure TForm1.LTCPComponent1Disconnect(aSocket: TLSocket);
Begin
  label2.caption := inttostr(strtoint(label2.caption) - 1);
End;

//  Zwei wichtige Architektur - Tipps für deinen Code
//
//  1. Tool - Namen & Beschreibungen steuern die Intelligenz:
//        Du musst keine starre Logik für "alle Lichter" programmieren.
//        Die KI übernimmt das Filtern(z.B.nach Raum, Gerätetyp oder aktuellem Status),
//        solange get_home_devices diese Infos klar zurückgibt.
//  2. Kein hartes Error - Handling bei Parameter - Fehlern:
//        Falls die KI doch mal eine falsche device_id schickt, gib im result
//        ein "isError": true mit einem klaren Text zurück(z.B."Unbekannte ID.
//        Bitte erst get_home_devices aufrufen").Die KI liest diese Fehlermeldung
//        und korrigiert ihren nächsten Schritt meist sofort selbst.

(* Wird damit aufgerufen
  {
  "jsonrpc": "2.0",
  "id": 4,
  "method": "tools/call",
  "params": {
    "name": "set_device_state",
    "arguments": {
      "device_id": "0_0",
      "state": false
    }
  }
  }
  *)

Function TForm1.Onset_device_state(Sender: TObject; Const aArguments: TJSONObj
  ): TMCPToolCallbackResult;
Var
  device_id, state: TJSONValue;
  jn: TJSONNode;
  erg: String;
Begin
  label4.caption := inttostr(strtoint(label4.caption) + 1);
  result.Content := Nil;
  result.structuredContent := Nil; // Ist Optional, haben wir hier keine Lust zu ;)
  // Auslesen der Notwendigen Parameter
  device_id := aArguments.FindPath('device_id') As TJSONValue;
  state := aArguments.FindPath('state') As TJSONValue;
  // 1. Gültiges Schema ?
  If (Not assigned(device_id)) Or (Not assigned(state)) Then exit;
  result.Content := TJSONArray.Create;
  jn := TJSONNode.Create;
  result.Successfully := SetDeviceState(device_id.Value, state.Value);
  If result.Successfully Then Begin
    erg := 'Erfolg: ' + device_id.Value + ' wurde ' + BoolToStr(lowercase(state.Value) = 'true', 'eingeschaltet.', 'ausgeschaltet.');
  End
  Else Begin
    erg := 'Fehler: Unbekannte ID ' + device_id.Value + '. Bitte erst get_home_devices aufrufen.';
  End;
  jn.AddObj(TJSONValue.Create('type', 'text', true));
  jn.AddObj(TJSONValue.Create('text', Erg, true));
  result.Content.AddObj(jn);
  (*
Antwort:

{
  "jsonrpc": "2.0",
  "id": 4,
  "result": {
    "content": [
      {
        "type": "text",
        "text": "Erfolg: light_wz_1 wurde ausgeschaltet."
      }
    ]
  }
}

*)
End;


(*

{
"jsonrpc": "2.0",
"id": 4,
"method": "tools/call",
"params": {
  "name": "Get_home_devices",
  "arguments": { }
  }
}


*)

Function TForm1.OnGet_home_devices(Sender: TObject; Const aArguments: TJSONObj
  ): TMCPToolCallbackResult;
Var
  jn: TJSONNode;
  erg: String;
  i: Integer;
  ja: TJSONArray;
  rooms: TJSONNodeObj;
Begin
  label4.caption := inttostr(strtoint(label4.caption) + 1);
  // Get Home devices, does not have any params ;)

  // Pflicht
  erg := 'Räume und Geräte: ' + LineEnding;
  For i := 0 To high(fRooms) Do Begin
    erg := erg + RoomToString(fRooms[i]);
  End;
  result.Content := TJSONArray.Create;
  jn := TJSONNode.Create;
  jn.AddObj(TJSONValue.Create('type', 'text', true));
  jn.AddObj(TJSONValue.Create('text', erg, true));
  result.Content.AddObj(jn);

  // Kür, dürfte auch Nil sein.
  result.structuredContent := TJSONNode.Create;
  ja := TJSONArray.Create;
  rooms := TJSONNodeObj.Create('rooms', ja);
  For i := 0 To high(fRooms) Do Begin
    ja.AddObj(
      RoomToJSON(fRooms[i])
      );
  End;
  TJSONNode(result.structuredContent).AddObj(rooms);
  result.Successfully := true;

  (* Antwort:
  {
  "jsonrpc": "2.0",
  "id": 3,
  "result": {
    "content": [
      {
        "type": "text",
        "text": "Räume & Geräte: Wohnzimmer: Deckenlampe (id: 'light_wz_1', status: an). Schlafzimmer: Nachttischlampe (id: 'light_sz_1', status: an). Küche: Spot (id: 'light_ku_1', status: aus)."
      }
    ]
  }
}
*)
End;

Function TForm1.SetDeviceState(aDevice, aState: String): Boolean;
Var
  i, j: Integer;
Begin
  aDevice := LowerCase(aDevice);
  result := false;
  For i := 0 To high(fRooms) Do Begin
    For j := 0 To high(fRooms[i].Devices) Do Begin
      If fRooms[i].Devices[j].ID = aDevice Then Begin
        If lowercase(aState) = 'true' Then Begin
          fRooms[i].Devices[j].State := true;
        End
        Else Begin
          fRooms[i].Devices[j].State := false;
        End;
        If assigned(fRooms[i].Devices[j].Image) Then Begin
          fRooms[i].Devices[j].Image.ImageIndex := fRooms[i].Devices[j].BaseIndex + ord(fRooms[i].Devices[j].State);
        End;
        result := true;
        exit;
      End;
    End;
  End;
End;

Procedure TForm1.FormClose(Sender: TObject; Var CloseAction: TCloseAction);
Begin
  fMCPServer.free;
End;

Procedure TForm1.Button1Click(Sender: TObject);
Begin
  close;
End;

End.

