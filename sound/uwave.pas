(******************************************************************************)
(* uwave.pas                                                       ??.??.???? *)
(*                                                                            *)
(* Version     : 0.04                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : FPC implementation to read / write / create .wav files       *)
(*               This unit is nothing than complete, but still usefull and    *)
(*               usable.                                                      *)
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
(*               0.02 - Support "LIST", "id3 " Chunk                          *)
(*               0.03 - Improve Info parsing and handling                     *)
(*               0.04 - FIX: 8-Bit samples are unsigned (128 = silence)       *)
(*                      FIX: clamp and round samples on save                  *)
(*                      FIX: accept unknown chunks, bigger fmt chunks, damaged*)
(*                           sizes and more than one entry in the Info list   *)
(*                      FIX: memleak if loading or saving fails               *)
(*                      ADD: Support for 24 and 32 Bit samples                *)
(*                      ADD: Store Info                                       *)
(*                                                                            *)
(******************************************************************************)


Unit uwave;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils;

Type

  (*
   * Quelle :
   *          http://soundfile.sapp.org/doc/WaveFormat/
   *          https://de.wikipedia.org/wiki/RIFF_WAVE
   *          https://www.recordingblogs.com/wiki/list-chunk-of-a-wave-file
   *)
  TRIFF = Record
    ChunkSize: uInt32; // Filesize - 8
    Format: String; // Muss immer "WAVE" sein.
  End;

  TFMT = Record
    ID: String; // Muss immer 'fmt ' sein, wenn das nicht der Fall ist, dann ist der Record noch nicht initialisiert
    AudioFormat: uInt16;
    NumChannels: uInt16;
    SampleRate: uInt32; // Frequenz mit der das Wave abgetastet wurde, sollte [44100, 22050]
    ByteRate: uInt32; // = SampleRate * NumChannels * BitsPerSample/8
    BlockAlign: uInt16; // = NumChannels * BitsPerSample/8
    BitsPerSample: uInt16; // Auflösung der Daten in Bit (8, 16, 24 oder 32)
  End;

  TInfo = Record
    IARL: String; //	The location where the subject of the file is archived
    IART: String; //	The artist of the original subject of the file
    ICMS: String; //	The name of the person or organization that commissioned the original subject of the file
    ICMT: String; //	General comments about the file or its subject
    ICOP: String; //	Copyright information about the file (e.g., "Copyright Some Company 2011")
    ICRD: String; //	The date the subject of the file was created (creation date) (e.g., "2022-12-31")
    ICRP: String; //	Whether and how an image was cropped
    IDIM: String; //	The dimensions of the original subject of the file
    IDPI: String; //	Dots per inch settings used to digitize the file
    IENG: String; //	The name of the engineer who worked on the file
    IGNR: String; //	The genre of the subject
    IKEY: String; //	A list of keywords for the file or its subject
    ILGT: String; //	Lightness settings used to digitize the file
    IMED: String; //	Medium for the original subject of the file
    INAM: String; //	Title of the subject of the file (name)
    IPLT: String; //	The number of colors in the color palette used to digitize the file
    IPRD: String; //	Name of the title the subject was originally intended for
    ISBJ: String; //	Description of the contents of the file (subject)
    ISFT: String; //	Name of the software package used to create the file
    ISRC: String; //	The name of the person or organization that supplied the original subject of the file
    ISRF: String; //	The original form of the material that was digitized (source form)
    ITCH: String; //	The name of the technician who digitized the subject file
  End;

  (*
   * Usage :
   *         1. Load and Visualize
   *            .create
   *            .loadfromfile / .loadfromstream
   *            for i := 0 to Samplecount - 1 do
   *               .Sample[Channel, i]
   *
   *         2. Create and Store
   *            .create
   *            .InitNewBuffer
   *            .AddSample / .AddMultipleSamples oder .Sample[Channel, i]
   *            .savefromfile / .savetostream
   *)

  { TWave }

  TWave = Class
  private
    fRIFF: TRIFF;
    ffmt: TFMT;
    fInfo: TInfo;
    (*
     * 1- Dimension = Kanal
     * 2- Dimension = X
     *)
    fRawData: Array Of Array Of Single; // Wir speichern Intern alles als 4-Byte Float im Range [-1 .. 1] und Rechnen dann immer entsprechend um ;)

    Function GetChannelCount: uint32;
    Function GetSample(Channel, Index: integer): Single;
    Procedure SetSample(Channel, Index: integer; AValue: Single);
    Function GetSampleCount: uInt32;
    Function GetSampleRate: uInt32;
    Function ReadCheckString(Const Stream: TStream; Data: String): Boolean; // Liest und Prüft ob Data als nächstes als Text im Stream steht.
    Procedure WriteString(Const Stream: TStream; Data: String); // Schreibt den String ohne Längeninformation in den Stream

    Function ReadText(Const Stream: TStream; Count: Int64): String; // Liest maximal Count Zeichen, am Streamende entsprechend weniger
    Procedure SkipBytes(Const Stream: TStream; Count: Int64); // Überliest Count Bytes (ohne Seek, damit das mit jedem Stream geht)

    Function ReadChunk(Const Stream: TStream; Var Suceed: Boolean): Int64; // Liest den nächsten Chunk, Ergebnis = Anzahl der gelesenen Bytes, 0 = Ende des Streams
    Function LoadRIFFChunk(Const Stream: TStream): Boolean;
    (*
     * Die folgenden Routinen lesen den Inhalt eines Chunks, unter der Annahme das ID und ChunkSize bereits gelesen wurden.
     * Ergebnis = Anzahl der davon gelesenen Bytes, den Rest überliest ReadChunk
     *)
    Function ReadFmtChunk(Const Stream: TStream; ChunkSize: uInt32; Var Suceed: Boolean): Int64;
    Function ReadDataChunk(Const Stream: TStream; ChunkSize: uInt32; Var Suceed: Boolean): Int64; // Die gelesenen Daten werden an fRawData hinten an gehängt.
    Function ReadListChunk(Const Stream: TStream; ChunkSize: uInt32): Int64;

    Procedure SaveRiFFChunk(Const Stream: TStream);
    Function InfoChunkSize: uInt32; // Größe des kompletten Info Chunks, 0 wenn es keine Info gibt
    Procedure SaveInfoChunk(Const Stream: TStream);
    Procedure SaveFmtChunk(Const Stream: TStream);
    Procedure SaveDataChunk(Const Stream: TStream);

    Function ReadSample(Const Stream: TStream; Out Value: Single): Boolean; // False, wenn der Stream zu Ende ist
    Procedure WriteSample(Const Stream: TStream; Value: Single);

    Procedure ClearRawData;
    Procedure ClearInfo;
    Function InfoField(Const ID: String): PString; // Zeiger auf den Text in fInfo, Nil wenn die ID unbekannt ist
  public
    Property Info: TInfo read fInfo write fInfo; // Aus dem Wave gelesene Info, wird beim Save mit geschrieben

    Property ChannelCount: uint32 read GetChannelCount; // Anzahl der Kanäle (1 = Mono, 2 = Stereo, .. )
    Property SampleRate: uInt32 read GetSampleRate; // Frequenz in derer das Wave Vorliegt (= Samples Pro Sekunde)
    Property SampleCount: uInt32 read GetSampleCount; // Anzahl der Samples
    Property Sample[Channel, Index: integer]: Single read GetSample write SetSample; // Zugriff auf das einzelne Sample

    Constructor Create;
    Destructor Destroy; override;

    Function LoadFromFile(Const Filename: String): Boolean;
    Function LoadFromStream(Const Stream: TStream): Boolean;

    Function SaveToFile(Const Filename: String): Boolean;
    Function SaveToStream(Const Stream: TStream): Boolean;

    (*
     * Initialisiert die Internen Puffer mit einem neuen Datensatz, welcher später Gespeichert werden kann
     * Ist die Anzahl der zu erstellenden Samples Bekannt kann diese zur steigerung der Performance bereits mit angegeben werden.
     * Dann ist der Zugriff via Sample[] zu nutzen.
     *
     * Wenn die Anzahl der Samples nicht bekannt ist, dann muss SampleCount = 0 übergeben werden und die später
     * an zu fügenden Samples via AddSample eingefügt werden.
     *)
    Function InitNewBuffer(NewChannelCount, NewSampleRate, BitsPerSample: integer; NewSampleCount: integer = 0): Boolean;
    (*
     * Fügt ein einzelnes Sample Hinzu das Array Data muss genau so Breit sein wieviele ChannelCount vorhanden sind sonst Fehler
     *)
    Function AddSample(Const Data: Array Of Single): boolean;
    (*
     * Fügt eine Menge An Samples hinzu dabei muss Data ein Vielvaches von ChannelCount sein sonst Fehler
     * Der Aufbau des Arrays muss wie Folgt sein
     *   <Kanal_1_Sample_1_> .. <Kanal_N_Sample_1> .. <Kanal_1_Sample_2_> .. <Kanal_N_Sample_2> .. .. <Kanal_1_Sample_K_> .. <Kanal_N_Sample_K>
     *)
    Function AddMultipleSamples(Const Data: Array Of Single): boolean;
  End;

Implementation

Uses math;

Const
  InfoIDs: Array[0..21] Of String = (
    'IARL', 'IART', 'ICMS', 'ICMT', 'ICOP', 'ICRD', 'ICRP', 'IDIM', 'IDPI', 'IENG', 'IGNR',
    'IKEY', 'ILGT', 'IMED', 'INAM', 'IPLT', 'IPRD', 'ISBJ', 'ISFT', 'ISRC', 'ISRF', 'ITCH');

{ TWave }

Constructor TWave.Create;
Begin
  Inherited;
  fRawData := Nil;
  ffmt.ID := '';
  ffmt.SampleRate := 0;
  ClearInfo;
End;

Destructor TWave.Destroy;
Begin
  ClearRawData;
End;

Function TWave.ReadCheckString(Const Stream: TStream; Data: String): Boolean;
Var
  buf: String;
Begin
  result := false;
  buf := '';
  setlength(buf, length(data));
  stream.Read(buf[1], length(data));
  result := buf = data;
End;

Procedure TWave.WriteString(Const Stream: TStream; Data: String);
Var
  b: char;
  i: Integer;
Begin
  For i := 1 To length(data) Do Begin
    b := data[i];
    Stream.Write(b, sizeof(b));
  End;
End;

Function TWave.ReadText(Const Stream: TStream; Count: Int64): String;
Var
  buf: Array[0..1023] Of Char;
  i, j: integer;
Begin
  // In Blöcken, damit eine defekte Größenangabe nicht beliebig viel Speicher anfordert.
  result := '';
  While Count > 0 Do Begin
    i := Stream.Read(buf, min(Count, sizeof(buf)));
    If i <= 0 Then exit;
    j := length(result);
    setlength(result, j + i);
    move(buf, result[j + 1], i);
    Count := Count - i;
  End;
End;

Procedure TWave.SkipBytes(Const Stream: TStream; Count: Int64);
Var
  buf: Array[0..1023] Of Byte;
  i: integer;
Begin
  While Count > 0 Do Begin
    i := Stream.Read(buf, min(Count, sizeof(buf)));
    If i <= 0 Then exit;
    Count := Count - i;
  End;
End;

Function TWave.ReadChunk(Const Stream: TStream; Var Suceed: Boolean): Int64;
Var
  SubChunkID: String;
  ChunkSize: uInt32;
  Used: Int64;
Begin
  result := 0;
  SubChunkID := ReadText(Stream, 4);
  ChunkSize := 0;
  If (length(SubChunkID) <> 4) Or
    (Stream.Read(ChunkSize, sizeof(ChunkSize)) <> sizeof(ChunkSize)) Then exit; // Ende des Streams
  Used := 0;
  Case SubChunkID Of
    'fmt ': Used := ReadFmtChunk(Stream, ChunkSize, Suceed);
    'data': Used := ReadDataChunk(Stream, ChunkSize, Suceed);
    'LIST': Used := ReadListChunk(Stream, ChunkSize);
    // Alles andere (z.B. 'fact', 'bext' oder 'id3 ', siehe https://de.wikipedia.org/wiki/ID3-Tag) wird nur überlesen
  End;
  result := Int64(ChunkSize) + (ChunkSize And 1); // Chunks mit ungerader Länge haben ein Füllbyte
  SkipBytes(Stream, result - Used);
  result := result + 8; // SubChunkID + ChunkSize
End;

Function TWave.ReadFmtChunk(Const Stream: TStream; ChunkSize: uInt32;
  Var Suceed: Boolean): Int64;
Begin
  result := 0;
  Suceed := false;
  If ffmt.ID <> '' Then exit; // Es darf nur einen Format Chunk geben
  // Mindestens 16 Bytes, manche Programme schreiben 18 oder 40, die weiteren werden nicht benötigt
  If ChunkSize < 16 Then exit;
  // das Format, wir unterstützen nur 1 = Uncompressed
  ffmt.AudioFormat := 2; //-- init mit Ungültig
  ffmt.NumChannels := 0;
  ffmt.BitsPerSample := 0;
  stream.Read(ffmt.AudioFormat, sizeof(ffmt.AudioFormat));
  stream.Read(ffmt.NumChannels, sizeof(ffmt.NumChannels));
  stream.Read(ffmt.SampleRate, sizeof(ffmt.SampleRate));
  stream.Read(ffmt.ByteRate, sizeof(ffmt.ByteRate));
  stream.Read(ffmt.BlockAlign, sizeof(ffmt.BlockAlign));
  stream.Read(ffmt.BitsPerSample, sizeof(ffmt.BitsPerSample));
  result := 16;
  If (ffmt.AudioFormat = $FFFE) And (ChunkSize >= 40) Then Begin
    // WAVE_FORMAT_EXTENSIBLE, das eigentliche Format sind die ersten 2 Byte der GUID am Ende
    SkipBytes(Stream, 8);
    stream.Read(ffmt.AudioFormat, sizeof(ffmt.AudioFormat));
    result := 26;
  End;
  If ffmt.AudioFormat <> 1 Then exit;
  (*
   * Wenn die Bedingungen schon bekannt sind können wir sie auch prüfen *g*
   *)
  If ffmt.NumChannels = 0 Then exit;
  If Not (ffmt.BitsPerSample In [8, 16, 24, 32]) Then exit;
  If ffmt.ByteRate <> (ffmt.SampleRate * ffmt.NumChannels * (ffmt.BitsPerSample Div 8)) Then exit;
  If ffmt.BlockAlign <> (ffmt.NumChannels * (ffmt.BitsPerSample Div 8)) Then exit;
  (*
   * Alles I.O. Dann geben wir das auch Raus
   *)
  Suceed := true;
  ffmt.ID := 'fmt ';
  setlength(fRawData, ffmt.NumChannels); // Wir reservieren für die n Kanäle die Einstiegspointer
End;

Procedure TWave.SaveFmtChunk(Const Stream: TStream);
Var
  s: uInt32;
Begin
  WriteString(Stream, 'fmt ');
  s := 16; // Der header ist 16 Byte Groß
  stream.Write(s, sizeof(s));
  stream.Write(ffmt.AudioFormat, sizeof(ffmt.AudioFormat));
  stream.Write(ffmt.NumChannels, sizeof(ffmt.NumChannels));
  stream.Write(ffmt.SampleRate, sizeof(ffmt.SampleRate));
  stream.Write(ffmt.ByteRate, sizeof(ffmt.ByteRate));
  stream.Write(ffmt.BlockAlign, sizeof(ffmt.BlockAlign));
  stream.Write(ffmt.BitsPerSample, sizeof(ffmt.BitsPerSample));
End;

Procedure TWave.SaveDataChunk(Const Stream: TStream);
Var
  s: uInt32;
  i, j: Integer;
Begin
  WriteString(Stream, 'data');
  s := ffmt.NumChannels * Length(fRawData[0]) * (ffmt.BitsPerSample Div 8);
  stream.Write(s, sizeof(s));
  For i := 0 To high(fRawData[0]) Do Begin
    For j := 0 To high(fRawData) Do Begin
      WriteSample(Stream, fRawData[j, i]);
    End;
  End;
  If odd(s) Then WriteString(Stream, #0); // Füllbyte
End;

Function TWave.ReadDataChunk(Const Stream: TStream; ChunkSize: uInt32;
  Var Suceed: Boolean): Int64;
Var
  cnt, i, Size: Int64;
  j: integer;
  Value: Single;
Begin
  result := 0;
  If ffmt.ID = '' Then Begin // Fehler Format wurde noch nicht gelesen
    Suceed := false;
    exit;
  End;
  // berechnen der Anzahl der Datenpunkte die nach diesem Chunk vorhanden sind
  i := length(fRawData[0]);
  cnt := i + ChunkSize Div ffmt.BlockAlign;
  // Auslesen der SampleDaten und entsprechend der Kanäle aufteilen
  Size := i;
  While i < cnt Do Begin
    If i >= Size Then Begin
      // Der Speicher wächst mit den gelesenen Daten, da ChunkSize bei defekten Dateien größer als die Datei sein kann.
      Size := min(cnt, 2 * Size + 65536);
      For j := 0 To high(fRawData) Do Begin
        setlength(fRawData[j], Size);
      End;
    End;
    For j := 0 To high(fRawData) Do Begin
      If Not ReadSample(Stream, Value) Then cnt := i; // Datei zu kurz -> nur die vollständigen Datenpunkte übernehmen
      fRawData[j, i] := Value;
    End;
    If i < cnt Then Begin
      i := i + 1;
      result := result + ffmt.BlockAlign;
    End;
  End;
  For j := 0 To high(fRawData) Do Begin
    setlength(fRawData[j], cnt);
  End;
End;

Function TWave.ReadListChunk(Const Stream: TStream; ChunkSize: uInt32): Int64;
Var
  aInfoId, aText: String;
  aInfoIDSize: UInt32;
  aSize: Int64;
  p: PString;
Begin
  // https://www.daubnet.com/en/file-format-riff
  result := 0;
  If ChunkSize < 4 Then exit;
  result := 4;
  If ReadText(Stream, 4) <> 'INFO' Then exit; // Andere Listen z.B. 'adtl' werden überlesen
  While result + 8 <= ChunkSize Do Begin
    aInfoId := ReadText(Stream, 4);
    aInfoIDSize := 0;
    If Stream.Read(aInfoIDSize, sizeof(aInfoIDSize)) <> sizeof(aInfoIDSize) Then exit;
    result := result + 8;
    aSize := min(aInfoIDSize, ChunkSize - result);
    aText := ReadText(Stream, aSize);
    result := result + aSize;
    If odd(aSize) And (result < ChunkSize) Then Begin // Füllbyte
      SkipBytes(Stream, 1);
      result := result + 1;
    End;
    // Die Texte sind mit #0 abgeschlossen
    If pos(#0, aText) <> 0 Then setlength(aText, pos(#0, aText) - 1);
    p := InfoField(aInfoId);
    If assigned(p) Then p^ := aText;
  End;
End;

Function TWave.ReadSample(Const Stream: TStream; Out Value: Single): Boolean;
Var
  i8: uInt8;
  i16: Int16;
  i32: Int32;
Begin
  (*
   * Laden entsprechend der Bitrate und Konvertieren nach [-1 .. 1]
   *)
  result := false;
  Value := 0;
  Case ffmt.BitsPerSample Of
    8: Begin // 8 Bit ist als einziges Format ohne Vorzeichen, die Null liegt bei 128
        i8 := 128;
        result := stream.Read(i8, sizeof(i8)) = sizeof(i8);
        Value := (i8 - 128) / 127;
      End;
    16: Begin
        i16 := 0;
        result := Stream.Read(i16, sizeof(i16)) = sizeof(i16);
        Value := i16 / 32767;
      End;
    24: Begin
        i32 := 0;
        result := Stream.Read(i32, 3) = 3;
        If i32 > $7FFFFF Then i32 := i32 - $1000000; // Vorzeichen
        Value := i32 / $7FFFFF;
      End;
    32: Begin
        i32 := 0;
        result := Stream.Read(i32, sizeof(i32)) = sizeof(i32);
        Value := i32 / high(int32);
      End;
  Else Begin
      Raise Exception.create('BitPerSample value ' + inttostr(ffmt.BitsPerSample) + ' not implemented.');
    End;
  End;
  // Clamp falls doch irgendwo Rundungsfehler sind.
  Value := max(-1.0, min(1.0, Value));
End;

Procedure TWave.WriteSample(Const Stream: TStream; Value: Single);
Var
  i8: uInt8;
  i16: Int16;
  i32: Int32;
  d: Double;
Begin
  d := max(-1.0, min(1.0, Value)); // AddSample und AddMultipleSamples begrenzen die Werte nicht
  Case ffmt.BitsPerSample Of
    8: Begin
        i8 := round(d * 127) + 128;
        stream.Write(i8, sizeof(i8));
      End;
    16: Begin
        i16 := round(d * 32767);
        stream.Write(i16, sizeof(i16));
      End;
    24: Begin
        i32 := round(d * $7FFFFF);
        stream.Write(i32, 3);
      End;
    32: Begin
        i32 := round(d * high(int32));
        stream.Write(i32, sizeof(i32));
      End;
  Else Begin
      Raise Exception.create('BitPerSample value ' + inttostr(ffmt.BitsPerSample) + ' not implemented.');
    End;
  End;
End;

Procedure TWave.ClearRawData;
Var
  i: Integer;
Begin
  For i := 0 To high(fRawData) Do Begin
    setlength(fRawData[i], 0);
  End;
  setlength(fRawData, 0);
End;

Procedure TWave.ClearInfo;
Begin
  finfo.IARL := '';
  finfo.IART := '';
  finfo.ICMS := '';
  finfo.ICMT := '';
  finfo.ICOP := '';
  finfo.ICRD := '';
  finfo.ICRP := '';
  finfo.IDIM := '';
  finfo.IDPI := '';
  finfo.IENG := '';
  finfo.IGNR := '';
  finfo.IKEY := '';
  finfo.ILGT := '';
  finfo.IMED := '';
  finfo.INAM := '';
  finfo.IPLT := '';
  finfo.IPRD := '';
  finfo.ISBJ := '';
  finfo.ISFT := '';
  finfo.ISRC := '';
  finfo.ISRF := '';
  finfo.ITCH := '';
End;

Function TWave.InfoField(Const ID: String): PString;
Begin
  result := Nil;
  Case ID Of
    'IARL': result := @fInfo.IARL;
    'IART': result := @fInfo.IART;
    'ICMS': result := @fInfo.ICMS;
    'ICMT': result := @fInfo.ICMT;
    'ICOP': result := @fInfo.ICOP;
    'ICRD': result := @fInfo.ICRD;
    'ICRP': result := @fInfo.ICRP;
    'IDIM': result := @fInfo.IDIM;
    'IDPI': result := @fInfo.IDPI;
    'IENG': result := @fInfo.IENG;
    'IGNR': result := @fInfo.IGNR;
    'IKEY': result := @fInfo.IKEY;
    'ILGT': result := @fInfo.ILGT;
    'IMED': result := @fInfo.IMED;
    'INAM': result := @fInfo.INAM;
    'IPLT': result := @fInfo.IPLT;
    'IPRD': result := @fInfo.IPRD;
    'ISBJ': result := @fInfo.ISBJ;
    'ISFT': result := @fInfo.ISFT;
    'ISRC': result := @fInfo.ISRC;
    'ISRF': result := @fInfo.ISRF;
    'ITCH': result := @fInfo.ITCH;
  End;
End;

Procedure TWave.SetSample(Channel, Index: integer; AValue: Single);
Begin
  If (Channel >= 0) And (Channel <= high(fRawData)) And
    (Index >= 0) And (index <= high(fRawData[Channel])) Then Begin
    aValue := min(1.0, max(-1.0, aValue));
    fRawData[Channel, Index] := AValue;
  End
  Else Begin
    Raise Exception.Create(format('Error invalid index / Channel [%d/%d]', [Channel, Index]));
  End;
End;

Function TWave.LoadRIFFChunk(Const Stream: TStream): Boolean;
Begin
  result := false;
  If Not ReadCheckString(Stream, 'RIFF') Then exit;
  fRIFF.ChunkSize := 0;
  stream.Read(fRIFF.ChunkSize, sizeof(fRIFF.ChunkSize));
  If Not ReadCheckString(Stream, 'WAVE') Then exit;
  fRIFF.Format := 'WAVE';
  result := true;
End;

Procedure TWave.SaveRiFFChunk(Const Stream: TStream);
Begin
  WriteString(Stream, 'RIFF');
  stream.Write(fRIFF.ChunkSize, sizeof(fRIFF.ChunkSize));
  WriteString(Stream, 'WAVE');
End;

Function TWave.InfoChunkSize: uInt32;
Var
  i, j: integer;
Begin
  result := 0;
  For i := 0 To high(InfoIDs) Do Begin
    j := length(InfoField(InfoIDs[i])^);
    If j <> 0 Then result := result + 8 + j + 1 + (j + 1) Mod 2; // ID, Größe, Text, abschließende #0, Füllbyte
  End;
  If result <> 0 Then result := result + 12; // 'LIST' + Chunksize (4-Byte) + 'INFO'
End;

Procedure TWave.SaveInfoChunk(Const Stream: TStream);
Var
  aSize: uint32;
  s: String;
  i: Integer;
Begin
  // https://www.daubnet.com/en/file-format-riff
  aSize := InfoChunkSize();
  If aSize = 0 Then exit; // No Info needed to write
  aSize := aSize - 8;
  WriteString(Stream, 'LIST');
  Stream.Write(aSize, SizeOf(aSize));
  WriteString(Stream, 'INFO');
  For i := 0 To high(InfoIDs) Do Begin
    s := InfoField(InfoIDs[i])^;
    If s <> '' Then Begin
      s := s + #0;
      aSize := length(s);
      WriteString(Stream, InfoIDs[i]);
      Stream.Write(aSize, SizeOf(aSize));
      WriteString(Stream, s);
      If odd(aSize) Then WriteString(Stream, #0); // Füllbyte
    End;
  End;
End;

Function TWave.GetSampleCount: uInt32;
Begin
  If assigned(fRawData) Then Begin
    result := length(fRawData[0]);
  End
  Else
    result := 0;
End;

Function TWave.GetSampleRate: uInt32;
Begin
  result := ffmt.SampleRate;
End;

Function TWave.GetSample(Channel, Index: integer): Single;
Begin
  If (Channel >= 0) And (Channel <= high(fRawData)) And
    (Index >= 0) And (index <= high(fRawData[Channel])) Then Begin
    result := fRawData[Channel, Index];
  End
  Else Begin
    Raise Exception.Create(format('Error invalid index / Channel [%d/%d]', [Channel, Index]));
  End;
End;

Function TWave.GetChannelCount: uint32;
Begin
  result := length(fRawData);
End;

Function TWave.LoadFromStream(Const Stream: TStream): Boolean;
Var
  BytesToRead, i: Int64;
Begin
  ClearInfo();
  result := LoadRIFFChunk(Stream);
  If Not result Then exit; // RIFF header nicht erkannt.
  // Lesen der Subchunks so lange bis alle Daten eingelesen wurden.
  ffmt.ID := ''; // Markieren als noch nicht Initialisiert
  ClearRawData;
  BytesToRead := Int64(fRIFF.ChunkSize) - 4; // 'WAVE' ist schon gelesen
  // Programme die in eine Pipe schreiben kennen die Größe nicht -> Lesen bis zum Ende
  If (fRIFF.ChunkSize = 0) Or (fRIFF.ChunkSize = high(uInt32)) Then BytesToRead := high(Int64);
  While (BytesToRead > 0) And result Do Begin
    i := ReadChunk(Stream, Result);
    If i = 0 Then break; // Ende des Streams
    BytesToRead := BytesToRead - i;
  End;
  If SampleCount = 0 Then result := false; // Keine Daten gefunden
End;

Function TWave.SaveToFile(Const Filename: String): Boolean;
Var
  m: TMemoryStream;
Begin
  m := TMemoryStream.Create;
  Try
    result := SaveToStream(m);
    If result Then m.SaveToFile(Filename);
  Finally
    m.free;
  End;
End;

Function TWave.SaveToStream(Const Stream: TStream): Boolean;
Var
  Size: Int64;
Begin
  result := false;
  If ffmt.ID = '' Then exit;
  // Die Chunksize der RIFF Datei ( = Filesize - 8 Byte) muss noch berechnet werden, der Rest wurde mit InitNewBuffer bereits gemacht.
  Size :=
    // RIFF - Header
// Die Fehlenden 8-byte zur Filesize sind der Text 'RIFF' und die RiffChunksize
  4 + // 'WAVE'
  // Format - Chunk
  8 + // 'fmt ' + fmtChunksize (4-Byte)
  16 + // Anzahl Nutzdatenbytes FMT-Chunk
  // Data - Chunk
  8 + // 'data' + dataChungsize (4-byte)
  Int64(ffmt.NumChannels) * Length(fRawData[0]) * (ffmt.BitsPerSample Div 8) // Speicherverbrauch durch die Daten
  ;
  If odd(Size) Then Size := Size + 1; // Füllbyte des Data - Chunk
  Size := Size + InfoChunkSize();
  If Size > high(uInt32) Then exit; // Mehr geht in dem Format nicht
  fRIFF.ChunkSize := Size;
  SaveRiFFChunk(Stream);
  SaveFmtChunk(Stream);
  SaveDataChunk(stream);
  SaveInfoChunk(Stream);
  result := true;
End;

Function TWave.InitNewBuffer(NewChannelCount, NewSampleRate,
  BitsPerSample: integer; NewSampleCount: integer): Boolean;
Var
  i: Integer;
Begin
  result := false;
  If Not (bitsPerSample In [8, 16, 24, 32]) Then exit;
  If (NewChannelCount <= 0) Or (NewChannelCount > high(ffmt.NumChannels)) Then exit;
  If (NewSampleRate <= 0) Or (NewSampleCount < 0) Then exit;
  ClearRawData;
  // Init des neuen ffmt Headers
  ffmt.ID := 'fmt ';
  ffmt.AudioFormat := 1;
  ffmt.NumChannels := NewChannelCount;
  setlength(fRawData, NewChannelCount);
  For i := 0 To NewChannelCount - 1 Do Begin
    setlength(fRawData[i], NewSampleCount);
  End;
  ffmt.SampleRate := NewSampleRate;
  ffmt.ByteRate := NewSampleRate * NewChannelCount * (BitsPerSample Div 8);
  ffmt.BlockAlign := NewChannelCount * (BitsPerSample Div 8);
  ffmt.BitsPerSample := BitsPerSample;
  result := true;
End;

Function TWave.AddSample(Const Data: Array Of Single): boolean;
Var
  j: Integer;
Begin
  result := false;
  If Not assigned(fRawData) Then exit; // InitNewBuffer fehlt
  If Length(data) <> Length(fRawData) Then exit;
  For j := 0 To high(fRawData) Do Begin
    setlength(fRawData[j], high(fRawData[j]) + 2);
    fRawData[j, high(fRawData[j])] := data[j];
  End;
  result := true;
End;

Function TWave.AddMultipleSamples(Const Data: Array Of Single): boolean;
Var
  c, cnt, olen, j, i: integer;
Begin
  result := false;
  If Not assigned(fRawData) Then exit; // InitNewBuffer fehlt
  If length(data) Mod length(fRawData) <> 0 Then exit;
  c := length(fRawData); // Anzahl der Kanäle
  cnt := length(data) Div c; // Anzahl der Ein zu fügenden Samples
  For j := 0 To high(fRawData) Do Begin
    oLen := length(fRawData[j]); // Alte Länge für Offset Berechnung
    setlength(fRawData[j], olen + cnt);
    For i := 0 To cnt - 1 Do Begin
      fRawData[j, oLen + i] := data[j + c * i];
    End;
  End;
  result := true;
End;

Function TWave.LoadFromFile(Const Filename: String): Boolean;
Var
  m: TMemoryStream;
Begin
  If Not FileExists(Filename) Then Begin
    result := false;
    exit;
  End;
  m := TMemoryStream.Create;
  Try
    m.LoadFromFile(Filename);
    result := LoadFromStream(m);
  Finally
    m.free;
  End;
End;

End.

