(******************************************************************************)
(* uneuralnetwork.pas                                              ??.??.2022 *)
(*                                                                            *)
(* Version     : 0.02                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : Implementation of a multi layer neural network with bias     *)
(*               neurons.                                                     *)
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
(*               0.02 - FIX: SaveToFile always returned false, Modified was   *)
(*                      never reset, LoadFromFile with invalid files,         *)
(*                      overflow in Sigmoid                                   *)
(*                                                                            *)
(******************************************************************************)
Unit uneuralnetwork;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, uvectormath;

Type

  { TNeuralNetwork }

  TNeuralNetwork = Class
  private
    // -- Alles was gespeichert wird
    flayers: Array Of TMatrixNxM;
    fBias: Array Of TMatrixNxM;
    finputDim, fOutputDim: integer;
    fRecentAverageError: Single;
    // -- Arbeitsvariablen
    fModified: Boolean;
  public
    LearnRate: Single;
    Property Modified: Boolean read fModified;
    Constructor Create(Layers: Array Of Integer); // z.B. [2,4,1] -> 2 Eingang, 4 hidden, 1 Output
    Function Predict(input: TVectorN): TVectorN;
    Procedure Train(input, targets: TVectorN);
    Function getRecentAverageError(): Single;
    Function SaveToFile(Const Filename: String): Boolean;
    Function LoadFromFile(Const Filename: String): Boolean;
    Function Info(): String;
  End;

Implementation

Function Sigmoid(x: Single): Single;
Begin
  If x < -80 Then x := -80; // exp of large values raises a floating point overflow
  result := 1 / (1 + exp(-x));
End;

Function DerivSigmoid(x: Single): Single;
Var
  s: Single;
Begin
  //s := Sigmoid(x); // Da der Übergabe parameter bereits via Sigmoid bearbeitet wurde, kann das hier weg gelassen werden
  s := x;
  result := s * (1 - s);
End;

{ TNeuralNetwork }

Constructor TNeuralNetwork.Create(Layers: Array Of Integer);
Var
  i: Integer;
Begin
  fModified := false;
  LearnRate := 0.1; // Egal hauptsache Definiert, macht nachher eh die Kontrollierende Anwendung
  If length(Layers) < 2 Then Begin
    Raise Exception.Create('Error, you have to select at leas 2 layers.');
  End;
  fRecentAverageError := layers[high(Layers)]; // Wir gehen davon aus, dass jeder Ausgangsknoten Falsch ist !
  // Wir benötigen 1-Schicht weniger als Layers Angefragt sind
  setlength(fLayers, high(Layers));
  setlength(fBias, high(Layers));
  // Erstellen der ganzen Übergangsmatrizen
  For i := 0 To high(Layers) - 1 Do Begin
    flayers[i] := ZeroNxM(Layers[i], Layers[i + 1]);
    fBias[i] := ZeroNxM(1, Layers[i + 1]);
    RandomizeNxM(flayers[i]);
    RandomizeNxM(fBias[i]);
  End;
  // Für die Checks
  finputDim := Layers[0];
  fOutputDim := layers[high(layers)];
End;

Function TNeuralNetwork.Predict(input: TVectorN): TVectorN;
Var
  v: TMatrixNxM;
  i: Integer;
Begin
  If length(input) <> finputDim Then Begin
    Raise exception.Create('Error, input has invalid size.');
  End;
  // Input Conversion
  v := VNToNxM(input);
  // FeedForward
  For i := 0 To high(flayers) Do Begin
    v := flayers[i] * v;
    v := v + fBias[i];
    MapMatrix(v, @Sigmoid);
  End;
  // Output Conversion
  result := NxMToVN(v);
End;

Procedure TNeuralNetwork.Train(input, targets: TVectorN);
Var
  v: Array Of TMatrixNxM;
  i: Integer;
  delta, g, e: TMatrixNxM;
Begin
  If length(input) <> finputDim Then Begin
    Raise exception.Create('Error, input has invalid size.');
  End;
  If length(targets) <> fOutputDim Then Begin
    Raise exception.Create('Error, target has invalid size.');
  End;
  fModified := true;
  // 1. Feed Forward
  setlength(v, length(flayers) + 1);
  // Input Conversion
  v[0] := VNToNxM(input);
  // FeedForward
  For i := 0 To high(flayers) Do Begin
    v[i + 1] := flayers[i] * v[i];
    v[i + 1] := v[i + 1] + fBias[i];
    MapMatrix(v[i + 1], @Sigmoid);
  End;
  // Output stands in v[length(flayers)]
  // 2. Back Propagation
  // Calculate Error of Output
  e := VNToNxM(targets) - v[length(flayers)];
  fRecentAverageError := (fRecentAverageError + LenVN(targets - NxMToVN(v[length(flayers)]))) / 2; // Schleifender Mittelwert
  // Propagate through the layers
  For i := high(flayers) Downto 0 Do Begin
    // Calculate the Gradient
    g := MapMatrix2(v[i + 1], @DerivSigmoid);
    g := HadamardNxM(g, e);
    g := LearnRate * g;

    delta := g * TransposeMatrix(v[i]);

    // Adjust Weights and bias
    flayers[i] := flayers[i] + delta;
    fBias[i] := fBias[i] + g;

    // Calculate Error for next layer
    If i <> 0 Then Begin
      // i = 0 would calculate the Error from the input, this is not needed
      // anymore => not calculate it to preserve compution time
      e := TransposeMatrix(flayers[i]) * e;
    End;
  End;
End;

Function TNeuralNetwork.getRecentAverageError(): Single;
Begin
  result := fRecentAverageError;
End;

Function TNeuralNetwork.SaveToFile(Const Filename: String): Boolean;
Var
  fs: TFileStream;
  ui: uint32;
Begin
  result := false;
  fs := TFileStream.Create(Filename, fmCreate Or fmOpenWrite);
  Try
    // Speichern der Dimension
    fs.WriteBuffer(finputDim, sizeof(finputDim));
    fs.WriteBuffer(fOutputDim, sizeof(fOutputDim));
    fs.WriteBuffer(fRecentAverageError, sizeof(fRecentAverageError));
    // Speichern der Matrizen
    ui := length(flayers);
    fs.WriteBuffer(ui, sizeof(ui));
    For ui := 0 To high(flayers) Do Begin
      SaveMNxMToStream(fs, flayers[ui]);
    End;
    ui := length(fBias);
    fs.WriteBuffer(ui, sizeof(ui));
    For ui := 0 To high(fBias) Do Begin
      SaveMNxMToStream(fs, fBias[ui]);
    End;
  Finally
    fs.free;
  End;
  fModified := false;
  result := true;
End;

Function TNeuralNetwork.LoadFromFile(Const Filename: String): Boolean;
Var
  fs: TFileStream;
  cnt: uint32;
  i, fiDim, fODim, Dim: integer;
  err: Single;
  layers, Bias: Array Of TMatrixNxM; // Only take over if everything is valid
Begin
  result := false;
  layers := Nil;
  Bias := Nil;
  fs := TFileStream.Create(Filename, fmOpenRead);
  Try
    // Laden der Dimension
    fiDim := 0;
    fODim := 0;
    fs.ReadBuffer(fiDim, sizeof(finputDim));
    fs.ReadBuffer(fODim, sizeof(fOutputDim));
    If (finputDim <> fiDim) Or (fOutputDim <> fODim) Then Begin
      Raise exception.create('Error, the defined net has a different interface, than the net to load.');
    End;
    err := 0;
    fs.ReadBuffer(err, sizeof(err));
    // Laden der Matrizen
    cnt := 0;
    fs.ReadBuffer(cnt, sizeof(cnt));
    If (cnt = 0) Or (cnt > fs.Size) Then Begin
      Raise exception.create('Error, invalid layer count, file invalid.');
    End;
    setlength(layers, cnt);
    For i := 0 To high(layers) Do Begin
      layers[i] := LoadMNxMFromStream(fs);
    End;
    cnt := 0;
    fs.ReadBuffer(cnt, sizeof(cnt));
    If length(layers) <> cnt Then Begin
      Raise exception.create('Error, bias and layer dim is different, file invalid.');
    End;
    setlength(Bias, cnt);
    For i := 0 To high(Bias) Do Begin
      Bias[i] := LoadMNxMFromStream(fs);
    End;
  Finally
    fs.free;
  End;
  // The output of each layer has to fit to the input of the next one
  Dim := finputDim;
  For i := 0 To high(layers) Do Begin
    If (length(layers[i]) <> Dim) Or (Dim = 0) Or (length(Bias[i]) <> 1) Or
      (length(layers[i, 0]) <> length(Bias[i, 0])) Then Begin
      Raise exception.create('Error, layer dimensions do not match, file invalid.');
    End;
    Dim := length(layers[i, 0]);
  End;
  If Dim <> fOutputDim Then Begin
    Raise exception.create('Error, layer dimensions do not match, file invalid.');
  End;
  setlength(flayers, length(layers));
  setlength(fBias, length(Bias));
  For i := 0 To high(layers) Do Begin
    flayers[i] := layers[i];
    fBias[i] := Bias[i];
  End;
  fRecentAverageError := err;
  fModified := false;
  result := true;
End;

Function TNeuralNetwork.Info(): String;
Var
  i: Integer;
  ui64: uint64;
Begin
  // Layer Informationen
  result := 'Layers: [';
  ui64 := 0;
  For i := 0 To high(flayers) Do Begin
    result := result + inttostr(length(flayers[i])) + ', ';
    ui64 := ui64 + length(flayers[i]) * length(flayers[i, 0]);
    ui64 := ui64 + length(fBias[i]) * length(fBias[i, 0]);
  End;
  result := result + inttostr(length(flayers[high(flayers), 0])) + ']' + LineEnding;
  result := result + 'Trainable params: ' + IntToStr(ui64);

End;

End.

