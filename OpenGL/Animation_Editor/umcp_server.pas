Unit umcp_server;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, lnet, umcp, uJSON, uopengl_animation;

Const
  AnimationEditorDefaultMCPPort = 8001;

Type
  TGetEditorAnimation = Function: TOpenGL_Animation Of Object;
  TEditorChanged = Function: Boolean Of Object;
  TResetEditorAnimation = Function(DiscardChanges: Boolean; Out Error: String): Boolean Of Object;
  TImportEditorPNG = Function(Index: Integer; Data: TStream; Out Error: String): Boolean Of Object;
  TConfigureEditorRange = Function(Index, FrameOffset, FrameCount, FramesPerRow, FramesPerCol: Integer;
    Out Error: String): Boolean Of Object;
  TAppendEditorDerivedRange = Function(FrameOffset: Integer; Out Error: String): Boolean Of Object;
  TBuildEditorPreview = Function(Index: Integer; Out Error: String): Boolean Of Object;
  TSetEditorAngleOffset = Function(Degrees: Single; Out Error: String): Boolean Of Object;

  TAnimationEditorMCPServer = Class(TMCPServer)
  private
    FGetAnimation: TGetEditorAnimation;
    FChanged: TEditorChanged;
    FResetAnimation: TResetEditorAnimation;
    FImportPNG: TImportEditorPNG;
    FConfigureRange: TConfigureEditorRange;
    FAppendDerivedRange: TAppendEditorDerivedRange;
    FBuildPreview: TBuildEditorPreview;
    FSetAngleOffset: TSetEditorAngleOffset;
    FExport: TMemoryStream;
    FExportID: Integer;
    FExportExpires: QWord;
    Function RegisterEditorTool(Const Name, Description, SchemaJSON: String; Callback: TMCPToolCallback): Boolean;
    Function AnimationState: TJSONNode;
    Function GetAnimation(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function NewAnimation(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function ImportSpriteSheet(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function ConfigureRange(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function AppendDerivedRange(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function BuildPreview(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function SetAngleOffset(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function ExportAnimation(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
    Function ReadAnimationExport(Sender: TObject; Const Arguments: TJSONObj): TMCPTollCallbackResult;
  public
    Constructor Create(Const aTCPConnection: TLTcp; aGetAnimation: TGetEditorAnimation;
      aChanged: TEditorChanged; aResetAnimation: TResetEditorAnimation; aImportPNG: TImportEditorPNG;
      aConfigureRange: TConfigureEditorRange; aAppendDerivedRange: TAppendEditorDerivedRange;
      aBuildPreview: TBuildEditorPreview; aSetAngleOffset: TSetEditorAngleOffset); reintroduce;
    Destructor Destroy; override;
    Function Start(Const Version: String; Port: Word; Out Error: String): Boolean;
  End;


Implementation

Uses
  SysUtils, Math, base64, uopengl_spriteengine;

Const
  ExportChunkSize = 48 * 1024;
  MaxExportSize = 32 * 1024 * 1024;
  ExportTimeoutMS = 5 * 60 * 1000;

Function ReadInteger(Const Arguments: TJSONObj; Const Name: String;
  Minimum: Integer; Out Value: Integer): Boolean;
Var
  Field: TJSONObj;
Begin
  Field := Arguments.FindPath(Name);
  Result := (Field Is TJSONValue) And TryStrToInt(TJSONValue(Field).Value, Value) And
    (Value >= Minimum) And (Field.ToString('', True) = '"' + Name + '":' + IntToStr(Value));
End;

Function ToolResult(State: TJSONNode; Const Error: String): TMCPTollCallbackResult;
Var
  Content: TJSONNode;
  Text: String;
Begin
  Result.Content := TJSONArray.Create;
  Result.StructuredContent := State;
  Result.Successfully := Assigned(State);
  Text := Error;
  If Assigned(State) Then Text := State.ToString('', True);
  Content := TJSONNode.Create;
  Content.AddObj(TJSONValue.Create('type', 'text', True));
  Content.AddObj(TJSONValue.Create('text', Text, True));
  Result.Content.AddObj(Content);
End;

Constructor TAnimationEditorMCPServer.Create(Const aTCPConnection: TLTcp;
  aGetAnimation: TGetEditorAnimation; aChanged: TEditorChanged;
  aResetAnimation: TResetEditorAnimation; aImportPNG: TImportEditorPNG;
  aConfigureRange: TConfigureEditorRange; aAppendDerivedRange: TAppendEditorDerivedRange;
  aBuildPreview: TBuildEditorPreview; aSetAngleOffset: TSetEditorAngleOffset);
Begin
  Inherited Create(aTCPConnection);
  FGetAnimation := aGetAnimation;
  FChanged := aChanged;
  FResetAnimation := aResetAnimation;
  FImportPNG := aImportPNG;
  FConfigureRange := aConfigureRange;
  FAppendDerivedRange := aAppendDerivedRange;
  FBuildPreview := aBuildPreview;
  FSetAngleOffset := aSetAngleOffset;
End;

Destructor TAnimationEditorMCPServer.Destroy;
Begin
  FExport.Free;
  Inherited Destroy;
End;

Function TAnimationEditorMCPServer.RegisterEditorTool(Const Name, Description,
  SchemaJSON: String; Callback: TMCPToolCallback): Boolean;
Var
  Parser: TJSONParser;
  Schema: TJSONObj;
Begin
  Parser := TJSONParser.Create;
  Try
    Schema := Parser.Parse(SchemaJSON);
  Finally
    Parser.Free;
  End;
  Result := Assigned(Schema) And RegisterTool(Name, Description, Schema, Callback);
  If Not Result Then Schema.Free;
End;

Function TAnimationEditorMCPServer.Start(Const Version: String; Port: Word;
  Out Error: String): Boolean;
Var
  ServerInfo: TServerInfo;
Begin
  Result := False;
  If Not RegisterEditorTool('get_animation', 'Read the Animation Editor readiness and current document settings.',
    '{"type":"object","properties":{},"additionalProperties":false}', @GetAnimation)
    Or Not RegisterEditorTool('new_animation', 'Reset the editor to a new animation. Only confirm discarding pending edits with user permission.',
    '{"type":"object","properties":{"discard_unsaved_changes":{"type":"boolean"}},"additionalProperties":false}', @NewAnimation)
    Or Not RegisterEditorTool('import_sprite_sheet', 'Import PNG bytes into a source range and update the image pane, not the OpenGL preview.',
    '{"type":"object","properties":{"index":{"type":"integer","minimum":0},"png_base64":{"type":"string"}},' +
    '"required":["index","png_base64"],"additionalProperties":false}', @ImportSpriteSheet)
    Or Not RegisterEditorTool('configure_range', 'Set the frame window and optionally the grid of a source range. The grid determines the render size.',
    '{"type":"object","properties":{"index":{"type":"integer","minimum":0},"frame_offset":{"type":"integer","minimum":0},' +
    '"frame_count":{"type":"integer","minimum":1},"frames_per_row":{"type":"integer","minimum":1},' +
    '"frames_per_col":{"type":"integer","minimum":1}},"required":["index","frame_offset","frame_count"],"additionalProperties":false}', @ConfigureRange)
    Or Not RegisterEditorTool('append_derived_range', 'Append a range using the preceding source texture and frame count, set its frame offset, and redistribute angles.',
    '{"type":"object","properties":{"frame_offset":{"type":"integer","minimum":0}},"required":["frame_offset"],"additionalProperties":false}', @AppendDerivedRange)
    Or Not RegisterEditorTool('build_preview', 'Build OpenGL preview data for the given range. Build the source before any derived ranges.',
    '{"type":"object","properties":{"index":{"type":"integer","minimum":0}},"required":["index"],"additionalProperties":false}', @BuildPreview)
    Or Not RegisterEditorTool('set_angle_offset', 'Set the document angle offset in degrees, not the frame offset.',
    '{"type":"object","properties":{"degrees":{"type":"number","minimum":-360,"maximum":360}},"required":["degrees"],"additionalProperties":false}', @SetAngleOffset)
    Or Not RegisterEditorTool('export_animation', 'Snapshot the current .ani file bytes without saving on the editor host. Returns metadata for read_animation_export.',
    '{"type":"object","properties":{},"additionalProperties":false}', @ExportAnimation)
    Or Not RegisterEditorTool('read_animation_export', 'Read up to chunk_size decoded bytes from an .ani snapshot as Base64, starting at a zero-based byte offset.',
    '{"type":"object","properties":{"export_id":{"type":"integer","minimum":1},"offset":{"type":"integer","minimum":0}},' +
    '"required":["export_id","offset"],"additionalProperties":false}', @ReadAnimationExport) Then Begin
    Error := 'Could not register the Animation Editor tools.';
    Exit;
  End;
  ServerInfo.Name := 'animation-editor';
  ServerInfo.Title := 'Animation Editor';
  ServerInfo.Version := Version;
  Result := Listen(Port, ServerInfo, '127.0.0.1');
  If Result Then
    Error := ''
  Else
    Error := Format('Could not listen on 127.0.0.1:%d.', [Port]);
End;

Function TAnimationEditorMCPServer.AnimationState: TJSONNode;
Var
  Animation: TOpenGL_Animation;
  Entry, Area: TJSONNode;
  Ranges: TJSONArray;
  Sprite: TAniSprite;
  I, SourceIndex: Integer;
  FS: TFormatSettings;

  Procedure AddInteger(Node: TJSONNode; Const Name: String; Value: Integer);
  Begin
    Node.AddObj(TJSONValue.Create(Name, IntToStr(Value), False));
  End;

  Procedure AddBoolean(Node: TJSONNode; Const Name: String; Value: Boolean);
  Const
    BooleanText: Array[Boolean] Of String = ('false', 'true');
  Begin
    Node.AddObj(TJSONValue.Create(Name, BooleanText[Value], False));
  End;

Begin
  Animation := FGetAnimation();
  Result := TJSONNode.Create;
  AddBoolean(Result, 'ready', Assigned(Animation));
  If Assigned(Animation) Then Begin
      AddBoolean(Result, 'changed', FChanged());
      FS := DefaultFormatSettings;
      FS.DecimalSeparator := '.';
      Result.AddObj(TJSONValue.Create('angle_offset', FloatToStr(Animation.AngleOffset, FS), False));
      Ranges := TJSONArray.Create;
      Result.AddObj(TJSONNodeObj.Create('ranges', Ranges));
      SourceIndex := -1;
      For I := 0 To Animation.SpriteCount - 1 Do Begin
        Sprite := Animation.Sprite[I];
        If Not Sprite.Derived Then SourceIndex := I;
        Entry := TJSONNode.Create;
        Ranges.AddObj(Entry);
        AddInteger(Entry, 'index', I);
        Entry.AddObj(TJSONValue.Create('name', Sprite.Name, True));
        AddInteger(Entry, 'start_angle', Sprite.StartAngle);
        AddInteger(Entry, 'end_angle', Sprite.EndAngle);
        AddBoolean(Entry, 'derived', Sprite.Derived);
        AddBoolean(Entry, 'preview_built', Sprite.SpriteIndex <> SpriteIndexInvalid);
        AddInteger(Entry, 'source_index', SourceIndex);
        If (SourceIndex >= 0) And Assigned(Animation.Sprite[SourceIndex].Bitmap) Then Begin
          AddInteger(Entry, 'sheet_width', Animation.Sprite[SourceIndex].Bitmap.Width);
          AddInteger(Entry, 'sheet_height', Animation.Sprite[SourceIndex].Bitmap.Height);
        End;
        Area := TJSONNode.Create;
        Entry.AddObj(TJSONNodeObj.Create('rect', Area));
        AddInteger(Area, 'left', Sprite.Rect.Left);
        AddInteger(Area, 'top', Sprite.Rect.Top);
        AddInteger(Area, 'right', Sprite.Rect.Right);
        AddInteger(Area, 'bottom', Sprite.Rect.Bottom);
        AddInteger(Entry, 'frame_width', Sprite.Width);
        AddInteger(Entry, 'frame_height', Sprite.Height);
        AddInteger(Entry, 'frames_per_row', Sprite.FramesPerRow);
        AddInteger(Entry, 'frames_per_col', Sprite.FramesPerCol);
        AddInteger(Entry, 'frame_offset', Sprite.FrameOffset);
        AddInteger(Entry, 'frame_count', Sprite.FrameCount);
        AddInteger(Entry, 'time_per_frame_ms', Sprite.TimePerFrame);
        AddBoolean(Entry, 'alpha', Sprite.AlphaImage);
      End;
  End;
End;

Function TAnimationEditorMCPServer.GetAnimation(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 0) Then
    Exit(ToolResult(Nil, 'get_animation expects an empty arguments object.'));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.NewAnimation(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  Value: TJSONObj;
  DiscardChanges: Boolean;
  Error: String;
Begin
  DiscardChanges := False;
  If Not (Arguments Is TJSONNode) Then Exit(ToolResult(Nil, 'Expected an arguments object.'));
  If TJSONNode(Arguments).ObjCount <> 0 Then Begin
    Value := Arguments.FindPath('discard_unsaved_changes');
    If (TJSONNode(Arguments).ObjCount <> 1) Or Not (Value Is TJSONValue) Or
      ((Value.ToString('', True) <> '"discard_unsaved_changes":true') And
       (Value.ToString('', True) <> '"discard_unsaved_changes":false')) Then
      Exit(ToolResult(Nil, 'Expected an optional boolean discard_unsaved_changes.'));
    DiscardChanges := TJSONValue(Value).Value = 'true';
  End;
  If Not FResetAnimation(DiscardChanges, Error) Then Exit(ToolResult(Nil, Error));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.ImportSpriteSheet(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Const
  MaxPNGBytes = 4 * 1024 * 1024;
  PNGHeader = #137'PNG'#13#10#26#10#0#0#0#13'IHDR';
  MaxPixels = 4096 * 4096;
Var
  PNGValue: TJSONObj;
  Encoded, Decoded, Error: String;
  Index, I, Padding: Integer;
  W, H: QWord;
  Stream: TStringStream;
Begin
  If Not Assigned(FGetAnimation()) Then Exit(ToolResult(Nil, 'The Animation Editor is not ready.'));
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 2) Then
    Exit(ToolResult(Nil, 'Expected index and png_base64.'));
  PNGValue := Arguments.FindPath('png_base64');
  If Not ReadInteger(Arguments, 'index', 0, Index) Then
    Exit(ToolResult(Nil, 'index must be a non-negative integer.'));
  If Not (PNGValue Is TJSONValue) Then Exit(ToolResult(Nil, 'png_base64 must be a Base64 string.'));
  Encoded := TJSONValue(PNGValue).Value;
  If (Length(Encoded) = 0) Or (Length(Encoded) > ((MaxPNGBytes + 2) Div 3) * 4) Or
    (Length(Encoded) Mod 4 <> 0) Then Exit(ToolResult(Nil, 'Invalid Base64 length or PNG exceeds 4 MiB.'));
  Padding := 0;
  While (Padding < 2) And (Encoded[Length(Encoded) - Padding] = '=') Do Inc(Padding);
  For I := 1 To Length(Encoded) - Padding Do
    If Not (Encoded[I] In ['A'..'Z', 'a'..'z', '0'..'9', '+', '/']) Then
      Exit(ToolResult(Nil, 'Invalid Base64 characters.'));
  Decoded := DecodeStringBase64(Encoded);
  If (Length(Decoded) > MaxPNGBytes) Or (Length(Decoded) < 33) Or
    (Copy(Decoded, 1, Length(PNGHeader)) <> PNGHeader) Then
    Exit(ToolResult(Nil, 'Expected a PNG of at most 4 MiB.'));
  W := 0;
  H := 0;
  For I := 17 To 20 Do Begin
    W := W * 256 + Ord(Decoded[I]);
    H := H * 256 + Ord(Decoded[I + 4]);
  End;
  If (W = 0) Or (H = 0) Or (W > MaxPixels) Or (H > MaxPixels Div W) Then
    Exit(ToolResult(Nil, 'PNG dimensions exceed the 16 megapixel limit.'));
  Stream := TStringStream.Create(Decoded);
  Try
    If Not FImportPNG(Index, Stream, Error) Then Exit(ToolResult(Nil, Error));
  Finally
    Stream.Free;
  End;
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.ConfigureRange(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  Index, FrameOffset, FrameCount, FramesPerRow, FramesPerCol: Integer;
  Error: String;
Begin
  If Not (Arguments Is TJSONNode) Or Not ReadInteger(Arguments, 'index', 0, Index) Or
    Not ReadInteger(Arguments, 'frame_offset', 0, FrameOffset) Or
    Not ReadInteger(Arguments, 'frame_count', 1, FrameCount) Then
    Exit(ToolResult(Nil, 'Expected integer index and frame_offset (non-negative) and frame_count (positive).'));
  FramesPerRow := 0;
  FramesPerCol := 0;
  If TJSONNode(Arguments).ObjCount <> 3 Then Begin
    If (TJSONNode(Arguments).ObjCount <> 5) Or
      Not ReadInteger(Arguments, 'frames_per_row', 1, FramesPerRow) Or
      Not ReadInteger(Arguments, 'frames_per_col', 1, FramesPerCol) Then
      Exit(ToolResult(Nil, 'To set the grid, supply both frames_per_row and frames_per_col as positive integers.'));
  End;
  If Not FConfigureRange(Index, FrameOffset, FrameCount, FramesPerRow, FramesPerCol, Error) Then
    Exit(ToolResult(Nil, Error));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.AppendDerivedRange(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  FrameOffset: Integer;
  Error: String;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 1) Or
    Not ReadInteger(Arguments, 'frame_offset', 0, FrameOffset) Then
    Exit(ToolResult(Nil, 'Expected a non-negative integer frame_offset.'));
  If Not FAppendDerivedRange(FrameOffset, Error) Then Exit(ToolResult(Nil, Error));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.BuildPreview(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  Index: Integer;
  Error: String;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 1) Or
    Not ReadInteger(Arguments, 'index', 0, Index) Then
    Exit(ToolResult(Nil, 'Expected a non-negative integer index.'));
  If Not FBuildPreview(Index, Error) Then Exit(ToolResult(Nil, Error));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.SetAngleOffset(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  Field: TJSONObj;
  Degrees: Double;
  FS: TFormatSettings;
  Error: String;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 1) Then
    Exit(ToolResult(Nil, 'Expected degrees as a number from -360 to 360.'));
  Field := Arguments.FindPath('degrees');
  FS := DefaultFormatSettings;
  FS.DecimalSeparator := '.';
  If Not (Field Is TJSONValue) Or
    (Field.ToString('', True) <> '"degrees":' + TJSONValue(Field).Value) Or
    Not TryStrToFloat(TJSONValue(Field).Value, Degrees, FS) Or
    IsNan(Degrees) Or IsInfinite(Degrees) Or (Abs(Degrees) > 360) Then
    Exit(ToolResult(Nil, 'Expected degrees as a number from -360 to 360.'));
  If Not FSetAngleOffset(Degrees, Error) Then Exit(ToolResult(Nil, Error));
  Result := ToolResult(AnimationState, '');
End;

Function TAnimationEditorMCPServer.ExportAnimation(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  Animation: TOpenGL_Animation;
  Snapshot: TMemoryStream;
  Metadata: TJSONNode;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 0) Then
    Exit(ToolResult(Nil, 'export_animation expects an empty arguments object.'));
  Animation := FGetAnimation();
  If Not Assigned(Animation) Then Exit(ToolResult(Nil, 'The Animation Editor is not ready.'));
  Snapshot := TMemoryStream.Create;
  Try
    If Not Animation.SaveToStream(Snapshot) Then
      Exit(ToolResult(Nil, 'Could not serialize the animation.'));
    If (Snapshot.Size <= 0) Or (Snapshot.Size > MaxExportSize) Then
      Exit(ToolResult(Nil, 'The animation export must be nonempty and at most 32 MiB.'));
    FExport.Free;
    FExport := Snapshot;
    Snapshot := Nil;
    If FExportID = High(Integer) Then FExportID := 0;
    Inc(FExportID);
    FExportExpires := GetTickCount64 + ExportTimeoutMS;
    Metadata := TJSONNode.Create;
    Metadata.AddObj(TJSONValue.Create('export_id', IntToStr(FExportID), False));
    Metadata.AddObj(TJSONValue.Create('byte_count', IntToStr(FExport.Size), False));
    Metadata.AddObj(TJSONValue.Create('chunk_size', IntToStr(ExportChunkSize), False));
    Metadata.AddObj(TJSONValue.Create('suggested_filename', 'animation.ani', True));
    Result := ToolResult(Metadata, '');
  Finally
    Snapshot.Free;
  End;
End;

Function TAnimationEditorMCPServer.ReadAnimationExport(Sender: TObject;
  Const Arguments: TJSONObj): TMCPTollCallbackResult;
Var
  ID, Offset, Count: Integer;
  Bytes: RawByteString;
  Chunk: TJSONNode;
Begin
  If Not (Arguments Is TJSONNode) Or (TJSONNode(Arguments).ObjCount <> 2) Or
    Not ReadInteger(Arguments, 'export_id', 1, ID) Or Not ReadInteger(Arguments, 'offset', 0, Offset) Then
    Exit(ToolResult(Nil, 'Expected integer export_id and non-negative byte offset.'));
  If Assigned(FExport) And (GetTickCount64 >= FExportExpires) Then FreeAndNil(FExport);
  If Not Assigned(FExport) Or (ID <> FExportID) Then
    Exit(ToolResult(Nil, 'The export is unknown, expired or superseded. Call export_animation again.'));
  If Offset >= FExport.Size Then Exit(ToolResult(Nil, 'The offset must be within the export.'));
  Count := Min(Int64(ExportChunkSize), FExport.Size - Offset);
  SetLength(Bytes, Count);
  FExport.Position := Offset;
  FExport.ReadBuffer(Bytes[1], Count);
  Chunk := TJSONNode.Create;
  Chunk.AddObj(TJSONValue.Create('export_id', IntToStr(ID), False));
  Chunk.AddObj(TJSONValue.Create('offset', IntToStr(Offset), False));
  Chunk.AddObj(TJSONValue.Create('byte_count', IntToStr(Count), False));
  Chunk.AddObj(TJSONValue.Create('data_base64', EncodeStringBase64(Bytes), True));
  Result := ToolResult(Chunk, '');
End;

End.

