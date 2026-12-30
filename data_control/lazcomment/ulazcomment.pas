(******************************************************************************)
(* Lazcomment                                                      08.09.2009 *)
(*                                                                            *)
(* Version     : 0.02                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : www.Corpsman.de                                              *)
(*                                                                            *)
(* Description : comments or uncomments selected textblocks                   *)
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
(*               0.02 - Fix Comment / uncomment starting in the first line    *)
(*                      Fix wrong lines on Linux                              *)
(*                      Speedup                                               *)
(*                                                                            *)
(******************************************************************************)
Unit ulazcomment;

{$MODE objfpc}{$H+}

Interface

Uses classes;

Procedure Comment(Const Lines: TStrings; SelStart, SelEnd: Integer; is_C_Code: Boolean = false);

Implementation

Procedure Comment(Const Lines: TStrings; SelStart, SelEnd: Integer; is_C_Code: Boolean = false);
Var
  b: Boolean;
  i, j, k: integer;
  s: String;
Begin
  s := Lines.Text; // Lines.Text ist langsam, deswegen nur 1 mal Lesen und Schreiben
  If selend < selstart Then Begin
    i := selstart;
    selstart := selend;
    selend := i;
  End;
  If SelStart = SelEnd Then Begin
    // Eine einzige ganze Zeile Kommentieren -- Fertig, getestet.
    For i := Selstart Downto 1 Do
      If (s[i] = #10) Or (i = 1) Then Begin
        // wir haben nun zwar das crt aber die "Leerzeichen, am Anfang der Zeile müssen ignoriert werden."
        If s[i] = #10 Then
          k := i + 1
        Else
          k := 1; // In der 1. Zeile gibt es kein #10 davor
        j := k;
        While s[j] = #32 Do
          inc(j);
        If (s[j] = '/') And (s[j + 1] = '/') Then Begin
          // Kommentar Entfernen
          s := copy(s, 1, j - 1) + copy(s, j + 2, length(s));
        End
        Else Begin
          // Kommentar Einfügen
          s := copy(s, 1, k - 1) + '//' + copy(s, k, length(s));
        End;
        break;
      End;
  End
  Else Begin
    // Es mus unterschieden werden, zwischen kommentar in einer Zeile, oder mehrere Zeilen Auskommentieren.
    // SelEnd zeigt auf das 1. Zeichen nach der Auswahl
    b := false;
    For i := SelStart To SelEnd - 1 Do
      If s[i] = #10 Then Begin
        b := True;
        break;
      End;
    If b Then Begin
      // Mehrere Zeilen wurden zum auskommentieren ausgewählt -- Fertig, getestet.
      (*
      Erst mal ermitteln, ob ein oder Auskommentiert werden mus.
      *)
      i := selstart - 1;
      While (i >= 1) And (s[i] <> #10) Do
        dec(i);
      inc(i);
      While s[i] = #32 Do
        inc(i);
      If (s[i] = '/') And (s[i + 1] = '/') Then Begin
        // Kommentar Entfernen
        i := SelEnd - 1;
        j := selstart;
        While i >= j Do Begin
          If s[i] = #10 Then Begin
            k := i + 1;
            While s[k] = #32 Do
              inc(k);
            If (s[k] = '/') And (s[k + 1] = '/') Then Begin
              s := copy(s, 1, k - 1) + copy(s, k + 2, length(s));
            End;
          End;
          dec(i);
        End;
        While (i >= 1) And (s[i] <> #10) Do Begin
          dec(i);
        End;
        k := i + 1;
        While s[k] = #32 Do
          inc(k);
        If (s[k] = '/') And (s[k + 1] = '/') Then Begin
          s := copy(s, 1, k - 1) + copy(s, k + 2, length(s));
        End;
      End
      Else Begin
        // Kommentar Einfügen
        i := SelEnd - 1;
        j := selstart;
        While i >= j Do Begin
          If s[i] = #10 Then Begin
            s := copy(s, 1, i) + '//' + copy(s, i + 1, length(s));
          End;
          dec(i);
        End;
        i := j - 1;
        While (i >= 1) And (s[i] <> #10) Do Begin
          dec(i);
        End;
        s := copy(s, 1, i) + '//' + copy(s, i + 1, length(s));
      End;
    End
    Else Begin
      //Ein kurzer Teilstring in einer Zeile wurde ausgewählt und wird mit { } auskommentiert. -- Fertig, getestet.
      If is_C_Code Then Begin
        If (s[selstart] = '/') And (s[selstart + 1] = '*') And (s[selend - 2] = '*') And (s[selend - 1] = '/') Then Begin
          // Kommentar Entfernen
          s := copy(s, 1, selstart - 1) +
            copy(s, Selstart + 2, selend - selstart - 4) +
            copy(s, selend, length(s));
        End
        Else Begin
          // Kommentar Einfügen
          s := copy(s, 1, selstart - 1) + '/*' +
            copy(s, selstart, selend - selstart) + '*/' +
            copy(s, SelEnd, length(s));
        End;
      End
      Else Begin
        If (s[selstart] = '{') And (s[selend - 1] = '}') Then Begin
          // Kommentar Entfernen
          s := copy(s, 1, selstart - 1) +
            copy(s, Selstart + 1, selend - selstart - 2) +
            copy(s, selend, length(s));
        End
        Else Begin
          // Kommentar Einfügen
          s := copy(s, 1, selstart - 1) + '{' +
            copy(s, selstart, selend - selstart) + '}' +
            copy(s, SelEnd, length(s));
        End;
      End;
    End;
  End;
  Lines.Text := s;
End;

End.

