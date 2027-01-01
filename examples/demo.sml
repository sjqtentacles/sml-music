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

val () = print ("\njust vs equal (G above C4): "
                ^ fmtReal 4 (M.freqJust (p "C4") (p "G4")) ^ " Hz just, "
                ^ fmtReal 4 (M.freqEqual (p "G4")) ^ " Hz equal\n")

(* ---- pitches without strings, spelled intervals ---- *)
val () = print "\nSpelled intervals:\n"
val db4 = valOf (M.make { letter = #"D", accidental = ~1, octave = 4 })
fun fmtInt n = if n < 0 then "-" ^ Int.toString (~n) else Int.toString n
fun iv s = valOf (M.ivlFromString s)
val () =
  List.app
    (fn (a, b) =>
       let val x = M.intervalBetween (p a, p b)
       in print ("  " ^ a ^ " to " ^ b ^ ": " ^ M.ivlToString x ^ " ("
                 ^ fmtInt (M.ivlSemitones x) ^ " semitones), inverts to "
                 ^ M.ivlToString (M.ivlInvert x) ^ "\n")
       end)
    [("C4", "E4"), ("C4", "Fb4"), ("F4", "B4"), ("B3", "F4"), ("E4", "C4"), ("C4", "D5")]
val () = print ("  Db4 up a minor third: " ^ M.noteName (M.transposeBy db4 (iv "m3"))
                ^ "   (transpose by 3 semitones: " ^ M.noteName (M.transpose db4 3) ^ ")\n")
val () = print ("  C4 up A4 / d5: " ^ M.noteName (M.transposeBy (p "C4") (iv "A4")) ^ " / "
                ^ M.noteName (M.transposeBy (p "C4") (iv "d5")) ^ "\n")

val () = print "\nRespelling:\n"
val () = print ("  enharmonics of C#4: " ^ named (M.enharmonics (p "C#4")) ^ "\n")
val () = print ("  simplify Dbb4, B#3, F##4: "
                ^ named (List.map (M.simplify o p) ["Dbb4", "B#3", "F##4"]) ^ "\n")
val () = print ("  C#4 and Db4: same spelling " ^ Bool.toString (M.eq (p "C#4", p "Db4"))
                ^ ", same key on the piano " ^ Bool.toString (M.enharmonic (p "C#4", p "Db4")) ^ "\n")
val () = print ("  chromatic run in Eb major: "
                ^ classes (List.tabulate (12, fn i => M.fromMidiInKey ~3 (63 + i))) ^ "\n")

val () = print "\nChord symbols:\n"
val () =
  List.app
    (fn s =>
       case M.chordFromSymbol 4 s of
           SOME notes =>
             print ("  " ^ s ^ "  ->  " ^ named notes ^ "  ->  "
                    ^ (case M.chordSymbol notes of SOME t => t | NONE => "?") ^ "\n")
         | NONE => print ("  " ^ s ^ "  ->  not a chord symbol\n"))
    ["Cmaj7", "F#m7b5", "Bb13", "Eb7b9", "Asus4", "D69", "C/E", "C/F#", "C9/D", "G7#9", "Cmaj7x"]
val () = print "  readings of C E G A:\n"
val () =
  List.app
    (fn { root, kind, inversion } =>
       print ("    " ^ M.pitchClassName root ^ " " ^ M.chordTypeName kind
              ^ ", inversion " ^ Int.toString inversion ^ "\n"))
    (M.identifyAll (List.map p ["C4", "E4", "G4", "A4"]))

val () = print "\nMore scales:\n"
val () =
  List.app
    (fn (root, st) =>
       print ("  " ^ M.pitchClassName (p root) ^ " " ^ M.scaleTypeName st ^ ": "
              ^ classes (M.scale (p root) st) ^ "\n"))
    [ ("A3", M.Blues), ("C4", M.Altered), ("E4", M.PhrygianDominant)
    , ("C4", M.DiminishedHalfWhole), ("Bb3", M.BebopDominant) ]
val () = print ("  C major, degrees 1 5 8 10: "
                ^ named (List.map (M.scaleDegree (p "C4") M.Major) [1, 5, 8, 10]) ^ "\n")
val () = print ("  C D Eb F G A B is: "
                ^ String.concatWith ", "
                    (List.map (fn (t, st) => M.pitchClassName t ^ " " ^ M.scaleTypeName st)
                              (M.identifyScale (M.scale (p "C4") M.MelodicMinor))) ^ "\n")

val () = print "\nKeys:\n"
val () =
  List.app
    (fn sg =>
       let
         val maj = valOf (M.keyFromSignature sg M.MajorKey)
         val min = valOf (M.keyFromSignature sg M.MinorKey)
       in
         print ("  " ^ fmtInt sg ^ ": "
                ^ M.pitchClassName maj ^ " major / " ^ M.pitchClassName min ^ " minor  ["
                ^ String.concatWith " " (M.keyAccidentals sg) ^ "]\n")
       end)
    [~3, ~1, 0, 2, 5]
fun chordWords chs =
  String.concatWith " "
    (List.map (fn ch => case M.chordSymbol ch of SOME t => t | NONE => "?") chs)
val () = print ("  triads of Eb major: " ^ chordWords (M.diatonicTriads (p "Eb4", M.MajorKey)) ^ "\n")
val () = print ("  sevenths of A harmonic minor: "
                ^ chordWords (M.scaleSevenths (p "A3") M.HarmonicMinor) ^ "\n")

val () = print "\nFrequencies:\n"
val () =
  List.app
    (fn f =>
       case M.fromFrequency f of
           SOME (pt, cents) =>
             print ("  " ^ fmtReal 2 f ^ " Hz is " ^ M.noteName pt
                    ^ (if cents < 0.0 then " - " else " + ") ^ fmtReal 2 (Real.abs cents)
                    ^ " cents\n")
         | NONE => print ("  " ^ fmtReal 2 f ^ " Hz is not a pitch\n"))
    [440.0, 450.0, 261.63, 1000.0, 0.0]
val () = print ("  A4 tuned to 432: C5 = " ^ fmtReal 4 (M.freqEqualAt 432.0 (p "C5")) ^ " Hz\n")
val () =
  let val (n, d) = M.justRatio (p "C4") (p "E5")
  in print ("  just ratio C4 to E5: " ^ Int.toString n ^ "/" ^ Int.toString d
            ^ " = " ^ fmtReal 2 (M.centsOfRatio (n, d)) ^ " cents (equal: "
            ^ fmtReal 2 (M.centsBetweenExact (p "C4") (p "E5")) ^ ")\n")
  end
