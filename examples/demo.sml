(* demo.sml - a short tour of sml-music: pitches, MIDI, frequencies, scales,
   chords, and key signatures. Deterministic: identical output on every run
   and on both compilers. Frequencies are printed with a forced-decimal
   formatter so the bytes match across MLton and Poly/ML. *)

structure M = Music

(* forced-decimal real formatter: always a decimal point, leading '-' for
   negatives (never SML's '~'). *)
fun fmtReal n r =
  let val s = Real.fmt (StringCvt.FIX (SOME n)) r
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

fun p s = valOf (M.parseNote s)
fun classes ps = String.concatWith " " (List.map M.pitchClassName ps)
fun named ps = String.concatWith " " (List.map M.noteName ps)

val () = print "Pitches and MIDI:\n"
val () =
  List.app
    (fn s =>
       let val pt = p s
       in print ("  " ^ M.noteName pt ^ "  MIDI " ^ Int.toString (M.toMidi pt)
                 ^ "  " ^ fmtReal 4 (M.frequency pt) ^ " Hz\n")
       end)
    ["C4", "A4", "A5", "F#3", "Bb5"]

val () = print "\nIntervals from C4:\n"
val () =
  List.app
    (fn (name, semi) =>
       print ("  +" ^ Int.toString semi ^ " semis (" ^ name ^ ") -> "
              ^ M.noteName (M.transpose (p "C4") semi) ^ "\n"))
    [("perfect fifth", M.perfectFifth), ("octave", M.octaveInterval)]

val () = print "\nScales:\n"
val () = print ("  C major          " ^ classes (M.scale (p "C4") M.Major) ^ "\n")
val () = print ("  A natural minor  " ^ classes (M.scale (p "A4") M.NaturalMinor) ^ "\n")
val () = print ("  F major          " ^ classes (M.scale (p "F4") M.Major) ^ "\n")
val () = print ("  C dorian         " ^ classes (M.scale (p "C4") M.Dorian) ^ "\n")
val () = print ("  C major pent.    " ^ classes (M.scale (p "C4") M.MajorPentatonic) ^ "\n")

val () = print "\nChords (root position):\n"
val () = print ("  C major triad    " ^ classes (M.chord (p "C4") M.MajorTriad) ^ "\n")
val () = print ("  C dom7           " ^ classes (M.chord (p "C4") M.Dom7) ^ "\n")
val () = print ("  C dim7           " ^ classes (M.chord (p "C4") M.Dim7) ^ "\n")
val cmaj = M.chord (p "C4") M.MajorTriad
val () = print ("  1st inversion    " ^ named (M.invert cmaj 1) ^ "\n")
val () = print ("  identify [E4,G4,C5] -> "
                ^ (case M.chordName (M.invert cmaj 1) of SOME s => s | NONE => "?") ^ "\n")

val () = print "\nKeys / circle of fifths:\n"
val () =
  List.app
    (fn s =>
       let val sig0 = M.keySignature (p s)
           val tag = if sig0 > 0 then "+" ^ Int.toString sig0 ^ " sharps"
                     else if sig0 < 0 then Int.toString (~sig0) ^ " flats"
                     else "0"
       in print ("  " ^ s ^ " major: " ^ tag ^ "\n") end)
    ["C4", "G4", "D4", "F4", "Bb4"]
val () = print ("  circle of fifths from C: "
                ^ String.concatWith " "
                    (List.map M.pitchClassName (M.circleOfFifths (p "C4"))) ^ "\n")

val () = print ("\njust vs equal (G above C4): equal "
                ^ fmtReal 4 (M.freqJust (p "C4") (p "G4")) ^ " Hz just, "
                ^ fmtReal 4 (M.freqEqual (p "G4")) ^ " Hz equal\n")
