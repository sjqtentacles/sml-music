(* test_ext.sml - further tests for sml-music: fuller coverage of the original
   API, then the pitch, interval, respelling, chord, chord-symbol, scale, key
   and frequency additions.

   Expected values were worked out by hand from ordinary music theory (letter
   names of scales and chords, key signatures) or, for frequencies and cents,
   computed separately from the definitions f = 440 * 2^((m - 69) / 12) and
   cents = 1200 * log2 ratio. Reals are compared with tolerances and never
   printed. *)

structure ExtTests =
struct
  open Harness
  structure M = Music

  fun P s =
    case M.parseNote s of
        SOME p => p
      | NONE => raise Fail ("could not parse " ^ s)

  fun names ps = List.map M.noteName ps
  fun classes ps = List.map M.pitchClassName ps
  fun midis ps = List.map M.toMidi ps
  fun upto (a, b) = List.tabulate (b - a + 1, fn i => a + i)
  fun mkp (l, a, oct) = valOf (M.make { letter = l, accidental = a, octave = oct })
  fun words s = String.tokens (fn c => c = #" ") s
  fun close tol (a, b) = Real.abs (a - b) <= tol
  (* no exception of any kind, and the predicate holds *)
  fun safely f = (f ()) handle _ => false

  val letters = [#"C", #"D", #"E", #"F", #"G", #"A", #"B"]

  (* 105 spelled pitches over three octaves, up to double accidentals *)
  val spelled =
    List.concat
      (List.map (fn oct =>
         List.concat (List.map (fn l => List.map (fn a => mkp (l, a, oct)) [~2, ~1, 0, 1, 2])
                               letters))
         [3, 4, 5])

  (* 21 roots: every letter flat, natural and sharp *)
  val roots21 =
    List.concat (List.map (fn l => List.map (fn a => mkp (l, a, 4)) [~1, 0, 1]) letters)

  val c4 = P "C4"
  val a4 = P "A4"

  (* ------------------------------------------------------------------ *)
  fun originalApi () =
    let
      val () = section "original API: octave, intervals, parser"
      val () = checkIntList "octave of C4, C-1, Bb5, B#3"
                 ([4, ~1, 5, 3], List.map (M.octave o P) ["C4", "C-1", "Bb5", "B#3"])
      val () = checkIntList "thirteen named intervals are 0..12"
                 (upto (0, 12),
                  [ M.unison, M.minorSecond, M.majorSecond, M.minorThird, M.majorThird
                  , M.perfectFourth, M.tritone, M.perfectFifth, M.minorSixth
                  , M.majorSixth, M.minorSeventh, M.majorSeventh, M.octaveInterval ])
      val () = check "parser rejects lower case, missing letter, bare sign, spaces"
                 (List.all (fn s => not (isSome (M.parseNote s)))
                    ["c4", "4", "#4", "C-", "C~", "Cb", "C 4", "C4 ", " C4", "C+4", "C4.0", "b4"])
      val () = checkString "tilde is accepted as the octave's minus sign"
                 ("C-1", M.noteName (P "C~1"))
      val () = checkIntList "spelled extremes keep their MIDI numbers"
                 ([60, 59, 11, 0], [M.toMidi (P "B#3"), M.toMidi (P "Cb4"),
                                    M.pitchClass (P "Cb4"), M.pitchClass (P "B#3")])
      val () = checkStringList "fromMidi below zero"
                 (["B-2", "C-1", "C-2", "A#-2"], names (List.map M.fromMidi [~1, 0, ~12, ~2]))
      val () = check "fromMidi / toMidi round trip over -24..151"
                 (List.all (fn m => M.toMidi (M.fromMidi m) = m) (upto (~24, 151)))
      val () = checkString "transpose by 0 respells in sharps (documented)"
                 ("A#4", M.noteName (M.transpose (P "Bb4") 0))
      val () = checkStringList "octaveUp and octaveDown keep the spelling"
                 (["Bb5", "Bb3", "F##2"],
                  names [M.octaveUp (P "Bb4"), M.octaveDown (P "Bb4"), M.octaveUp (P "F##1")])

      val () = section "original API: frequencies"
      val tol = 1.0E~6
      val () = checkRealTol tol "E4" (329.6275569, M.freqEqual (P "E4"))
      val () = checkRealTol tol "C-1 (MIDI 0)" (8.1757989, M.freqEqual (P "C-1"))
      val () = checkRealTol 1.0E~5 "G9 (MIDI 127)" (12543.8539514, M.freqEqual (P "G9"))
      val () = checkRealTol tol "C8 (MIDI 108)" (4186.0090448, M.freqEqual (P "C8"))
      val () = check "frequency and freqEqual agree bit for bit"
                 (List.all (fn p => Real.== (M.frequency p, M.freqEqual p)) spelled)
      val ratios = [ (1, 1), (16, 15), (9, 8), (6, 5), (5, 4), (4, 3), (45, 32)
                   , (3, 2), (8, 5), (5, 3), (9, 5), (15, 8) ]
      val () = check "freqJust uses the twelve 5-limit ratios"
                 (List.all (fn (i, (n, d)) =>
                    close tol (M.freqEqual c4 * real n / real d,
                               M.freqJust c4 (M.fromMidi (60 + i))))
                    (ListPair.zip (upto (0, 11), ratios)))
      val () = checkRealTol tol "freqJust a fourth below the tonic is 3/4"
                 (M.freqEqual c4 * 0.75, M.freqJust c4 (P "G3"))
      val () = checkRealTol tol "freqJust a semitone below the tonic is 15/16"
                 (M.freqEqual c4 * 15.0 / 16.0, M.freqJust c4 (P "B3"))
      val () = checkRealTol tol "freqJust two octaves and a third above is 5"
                 (M.freqEqual c4 * 5.0, M.freqJust c4 (P "E6"))
      val () = checkRealTol tol "centsBetween downward is negative"
                 (~700.0, M.centsBetween (P "G4") c4)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun originalScalesChords () =
    let
      val () = section "original API: remaining scales and chords"
      fun sc (r, st) = String.concatWith " " (classes (M.scale (P r) st))
      val () = checkString "Bb melodic minor" ("Bb C Db Eb F G A", sc ("Bb3", M.MelodicMinor))
      val () = checkString "F# melodic minor" ("F# G# A B C# D# E#", sc ("F#3", M.MelodicMinor))
      val () = checkString "Eb ionian" ("Eb F G Ab Bb C D", sc ("Eb4", M.Ionian))
      val () = checkString "E ionian" ("E F# G# A B C# D#", sc ("E4", M.Ionian))
      val () = checkString "F phrygian" ("F Gb Ab Bb C Db Eb", sc ("F4", M.Phrygian))
      val () = checkString "B phrygian" ("B C D E F# G A", sc ("B3", M.Phrygian))
      val () = checkString "Ab lydian" ("Ab Bb C D Eb F G", sc ("Ab3", M.Lydian))
      val () = checkString "A lydian" ("A B C# D# E F# G#", sc ("A3", M.Lydian))
      val () = checkString "Bb mixolydian" ("Bb C D Eb F G Ab", sc ("Bb3", M.Mixolydian))
      val () = checkString "D mixolydian" ("D E F# G A B C", sc ("D4", M.Mixolydian))
      val () = checkString "G aeolian" ("G A Bb C D Eb F", sc ("G3", M.Aeolian))
      val () = checkString "C# aeolian" ("C# D# E F# G# A B", sc ("C#4", M.Aeolian))
      val () = checkString "Bb locrian" ("Bb Cb Db Eb Fb Gb Ab", sc ("Bb3", M.Locrian))
      val () = checkString "F# locrian" ("F# G A B C D E", sc ("F#3", M.Locrian))
      val () = checkStringList "C chromatic, by value"
                 (words "C4 C#4 D4 D#4 E4 F4 F#4 G4 G#4 A4 A#4 B4", names (M.scale c4 M.Chromatic))
      val () = checkStringList "B half-diminished seventh"
                 (words "B3 D4 F4 A4", names (M.chord (P "B3") M.HalfDim7))
      val () = checkStringList "C half-diminished seventh"
                 (words "C Eb Gb Bb", classes (M.chord c4 M.HalfDim7))

      val () = section "original API: chordName over every root and inversion"
      val old = [ (M.MajorTriad, "major", false), (M.MinorTriad, "minor", false)
                , (M.DimTriad, "diminished", false), (M.AugTriad, "augmented", true)
                , (M.Maj7, "major7", false), (M.Min7, "minor7", false)
                , (M.Dom7, "dominant7", false), (M.Dim7, "diminished7", true)
                , (M.HalfDim7, "half-diminished7", false) ]
      val () =
        List.app
          (fn (ct, word, symmetric) =>
             check ("chordName " ^ word ^ ", 12 roots, every inversion"
                    ^ (if symmetric then " (named after the first note)" else ""))
               (List.all (fn m =>
                  let
                    val root = M.fromMidi m
                    val ch = M.chord root ct
                  in
                    List.all (fn k =>
                      let
                        val inv = M.invert ch k
                        val namer = if symmetric then List.hd inv else root
                      in
                        M.chordName inv = SOME (M.pitchClassName namer ^ " " ^ word)
                      end) (upto (0, List.length ch - 1))
                  end) (upto (60, 71))))
          old

      val () = section "original API: invert laws"
      val chords = [M.chord c4 M.MajorTriad, M.chord (P "Eb3") M.Dim7, M.chord (P "F#4") M.Maj7]
      val () = check "invert takes k modulo the number of notes"
                 (List.all (fn ch =>
                    let val n = List.length ch
                    in List.all (fn k => names (M.invert ch k) = names (M.invert ch (k mod n)))
                                (upto (~9, 9))
                    end) chords)
      val () = check "n single inversions raise every note an octave"
                 (List.all (fn ch =>
                    let fun rep (0, x) = x
                          | rep (k, x) = rep (k - 1, M.invert x 1)
                    in names (rep (List.length ch, ch)) = names (List.map M.octaveUp ch) end)
                    chords)
      val () = checkInt "invert of no notes is no notes" (0, List.length (M.invert [] 3))
      val () = checkStringList "third inversion of a seventh chord"
                 (words "Bb4 C5 E5 G5", names (M.invert (M.chord c4 M.Dom7) 3))

      val () = section "original API: all major key signatures"
      val () = checkIntList "C# F# B E A D G C F Bb Eb Ab Db Gb Cb"
                 ([7, 6, 5, 4, 3, 2, 1, 0, ~1, ~2, ~3, ~4, ~5, ~6, ~7],
                  List.map (M.keySignature o P)
                    (words "C#4 F#4 B4 E4 A4 D4 G4 C4 F4 Bb4 Eb4 Ab4 Db4 Gb4 Cb4"))
      val () = checkIntList "theoretical keys leave -7..7 (G# 8, Fb -8, D# 9)"
                 ([8, ~8, 9], List.map (M.keySignature o P) ["G#4", "Fb4", "D#4"])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun pitchApi () =
    let
      val () = section "make / letter / accidental"
      val big = ref (valOf Int.maxInt)
      val small = ref (valOf Int.minInt)
      fun mk (l, a, oct) = M.make { letter = l, accidental = a, octave = oct }
      val () = checkStringList "make builds the spelled pitch"
                 (["Bb4", "F##2", "C-1", "G0"],
                  names (List.map (valOf o mk) [(#"B", ~1, 4), (#"F", 2, 2), (#"C", 0, ~1), (#"G", 0, 0)]))
      val () = check "make rejects other letters"
                 (List.all (fn l => not (isSome (mk (l, 0, 4)))) [#"H", #"c", #"@", #" ", #"1"])
      val () = check "make accepts fields up to 999 either way"
                 (List.all (isSome o mk) [(#"C", 999, 0), (#"C", ~999, 0), (#"C", 0, 999), (#"C", 0, ~999)])
      val () = check "make rejects fields beyond 999"
                 (List.all (not o isSome o mk)
                    [(#"C", 1000, 0), (#"C", ~1000, 0), (#"C", 0, 1000), (#"C", 0, ~1000)])
      val () = check "make with extreme ints gives NONE and raises nothing"
                 (safely (fn () =>
                    List.all (not o isSome o mk)
                      [ (#"C", !big, 0), (#"C", 0, !big), (#"C", !small, 0), (#"C", 0, !small)
                      , (#"B", !big, !big) ]))
      val () = check "letter, accidental and octave read back what make was given"
                 (List.all (fn l =>
                    List.all (fn a =>
                      List.all (fn oct =>
                        let val p = mkp (l, a, oct)
                        in M.letter p = l andalso M.accidental p = a andalso M.octave p = oct end)
                        [~2, 0, 4, 11])
                      [~3, ~1, 0, 1, 2])
                    letters)
      val () = check "make agrees with parseNote"
                 (List.all (fn p => M.noteName p = M.noteName (P (M.noteName p))) spelled)
      val () = checkInt "extreme pitch still has a MIDI number"
                 (12 * 1000 + 11 + 999, M.toMidi (mkp (#"B", 999, 999)))

      val () = section "eq / enharmonic / compare"
      val () = checkBool "eq on the same spelling" (true, M.eq (P "C#4", P "C#4"))
      val () = checkBool "eq tells C#4 from Db4" (false, M.eq (P "C#4", P "Db4"))
      val () = checkBool "eq tells C4 from C5" (false, M.eq (c4, P "C5"))
      val () = checkBool "enharmonic C#4 Db4" (true, M.enharmonic (P "C#4", P "Db4"))
      val () = checkBool "enharmonic B#3 C4" (true, M.enharmonic (P "B#3", c4))
      val () = checkBool "not enharmonic C4 C5" (false, M.enharmonic (c4, P "C5"))
      val () = check "compare orders by MIDI number first"
                 (M.compare (P "B3", c4) = LESS andalso M.compare (P "Db4", c4) = GREATER
                  andalso M.compare (P "Cb5", P "A#4") = GREATER)
      val () = check "compare breaks ties by letter position: B#3 < C4 < Dbb4"
                 (M.compare (P "B#3", c4) = LESS andalso M.compare (c4, P "Dbb4") = LESS
                  andalso M.compare (P "Dbb4", P "B#3") = GREATER)
      val () = check "compare is EQUAL exactly when eq"
                 (List.all (fn a =>
                    List.all (fn b => (M.compare (a, b) = EQUAL) = M.eq (a, b)) spelled) spelled)
      fun flip LESS = GREATER | flip GREATER = LESS | flip EQUAL = EQUAL
      val () = check "compare is antisymmetric"
                 (List.all (fn a =>
                    List.all (fn b => M.compare (a, b) = flip (M.compare (b, a))) spelled) spelled)
      val () = check "eq needs letter, accidental and octave to agree"
                 (List.all (fn a =>
                    List.all (fn b => M.eq (a, b) = (M.noteName a = M.noteName b)) spelled) spelled)

      val () = section "MIDI range"
      val () = checkEq "inMidiRange at both ends"
                 ([true, false, true, false],
                  List.map (M.inMidiRange o P) ["C-1", "B-2", "G9", "G#9"])
      val () = checkEq "toMidiOpt"
                 ([SOME 0, NONE, SOME 127, NONE, SOME 60],
                  List.map (M.toMidiOpt o P) ["C-1", "Cb-1", "G9", "Ab9", "B#3"])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun iv s =
    case M.ivlFromString s of
        SOME x => x
      | NONE => raise Fail ("could not parse interval " ^ s)

  fun intervals () =
    let
      val () = section "spelled intervals: construction"
      val big = ref (valOf Int.maxInt)
      val () = check "quality must fit the number"
                 (List.all (not o isSome o M.ivl)
                    [ (M.Perfect, 3), (M.Perfect, 2), (M.Perfect, 6), (M.Perfect, 7), (M.Perfect, 9)
                    , (M.Maj, 1), (M.Maj, 4), (M.Maj, 5), (M.Maj, 8), (M.Min, 4), (M.Min, 11)
                    , (M.Min, ~5) ])
      val () = check "zero, empty counts and the diminished unison are rejected"
                 (List.all (not o isSome o M.ivl)
                    [ (M.Perfect, 0), (M.Maj, 0), (M.Augmented 0, 4), (M.Diminished 0, 5)
                    , (M.Augmented ~1, 2), (M.Diminished 1, 1), (M.Diminished 2, ~1) ])
      val () = check "limits at 100000, with no exception beyond"
                 (safely (fn () =>
                    isSome (M.ivl (M.Perfect, 100000)) andalso isSome (M.ivl (M.Min, ~99998)) andalso isSome (M.ivl (M.Augmented 100000, 2))
                    andalso List.all (not o isSome o M.ivl)
                      [ (M.Maj, 100001), (M.Maj, ~100001), (M.Augmented 100001, 2)
                      , (M.Diminished 100001, 2), (M.Maj, !big), (M.Augmented (!big), 4)
                      , (M.Diminished (!big), !big), (M.Perfect, ~(!big)) ]))
      val table =
        [ ("P1", 0), ("m2", 1), ("M2", 2), ("m3", 3), ("M3", 4), ("P4", 5), ("A4", 6)
        , ("d5", 6), ("P5", 7), ("m6", 8), ("M6", 9), ("m7", 10), ("M7", 11), ("P8", 12)
        , ("d2", 0), ("A1", 1), ("d3", 2), ("A2", 3), ("d4", 4), ("A3", 5), ("d6", 7)
        , ("A5", 8), ("d7", 9), ("A6", 10), ("d8", 11), ("A7", 12), ("A8", 13)
        , ("M9", 14), ("m10", 15), ("P11", 17), ("P12", 19), ("M13", 21), ("P15", 24)
        , ("dd5", 5), ("AA4", 7), ("dd2", ~1), ("ddd7", 7), ("AAA1", 3)
        , ("-M2", ~2), ("-P5", ~7), ("-m10", ~15), ("-A1", ~1), ("-d2", 0) ]
      val () = checkIntList "semitones of named intervals"
                 (List.map #2 table, List.map (M.ivlSemitones o iv o #1) table)
      val () = checkStringList "ivlToString gives the name back"
                 (List.map #1 table, List.map (M.ivlToString o iv o #1) table)
      val () = checkIntList "ivlNumber is signed"
                 ([1, 3, 9, ~2, ~10, 15], List.map (M.ivlNumber o iv) ["P1", "m3", "M9", "-M2", "-m10", "P15"])
      val () = checkEq "ivlQuality"
                 ([M.Perfect, M.Maj, M.Min, M.Augmented 1, M.Diminished 1, M.Augmented 2,
                   M.Diminished 3, M.Diminished 1, M.Min],
                  List.map (M.ivlQuality o iv) ["P5", "M3", "m3", "A4", "d5", "AA4", "ddd7", "d3", "-m6"])
      val () = checkEq "ivl agrees with the parsed names"
                 ([SOME (iv "m3"), SOME (iv "A4"), SOME (iv "-M2"), SOME (iv "d7"), SOME (iv "P12")],
                  List.map M.ivl [(M.Min, 3), (M.Augmented 1, 4), (M.Maj, ~2), (M.Diminished 1, 7),
                                  (M.Perfect, 12)])
      val () = checkEq "a descending perfect unison is the perfect unison"
                 ((SOME (iv "P1"), "P1"), (M.ivl (M.Perfect, ~1), M.ivlToString (iv "-P1")))
      val () = check "ivlFromString rejects malformed text"
                 (List.all (not o isSome o M.ivlFromString)
                    [ "", "M", "3", "-", "P3", "M5", "M0", "M03", "d1", "x3", "M3x", "--M3", "+M3"
                    , "M1234567", "m 3", "P-5", "p5", "D5", "a4", "MM3", "Pm3", "Ad4", "M3 ", "-d1" ])
      val () = checkEq "ivlNegate"
                 ([iv "-M3", iv "M3", iv "P1", iv "-A1"],
                  List.map (M.ivlNegate o iv) ["M3", "-M3", "P1", "A1"])

      val () = section "spelled intervals: between pitches"
      fun between (a, b) = M.ivlToString (M.intervalBetween (P a, P b))
      val () = checkStringList "intervalBetween by letter names"
                 ([ "M3", "m3", "d4", "A2", "-M3", "P8", "P12", "m2", "-m2", "A1", "-A1", "P1"
                  , "d2", "-d2", "A4", "d5", "AA7", "M9", "-P5", "m7", "AA1", "-m13" ],
                  List.map between
                    [ ("C4", "E4"), ("C4", "Eb4"), ("C4", "Fb4"), ("C4", "D#4"), ("E4", "C4")
                    , ("C4", "C5"), ("C4", "G5"), ("B3", "C4"), ("C4", "B3"), ("C4", "C#4")
                    , ("C#4", "C4"), ("C4", "C4"), ("B#3", "C4"), ("C4", "B#3"), ("F4", "B4")
                    , ("B3", "F4"), ("Cb4", "B#4"), ("Bb3", "C5"), ("C4", "F3"), ("Eb4", "Db5")
                    , ("Cb4", "C#4"), ("C5", "E3") ])
      fun up (a, i) = M.noteName (M.transposeBy (P a) (iv i))
      val () = checkStringList "transposeBy keeps the letter arithmetic"
                 ([ "D5", "F#4", "Gb4", "D#4", "Db5", "F3", "C5", "Cb5", "B#4", "Ebb4", "Bb3"
                  , "C4", "E##4", "A3", "D6", "Fb4" ],
                  List.map up
                    [ ("Bb4", "M3"), ("C4", "A4"), ("C4", "d5"), ("F#4", "-m3"), ("Eb4", "m7")
                    , ("C4", "-P5"), ("B4", "m2"), ("Cb4", "P8"), ("G#4", "M3"), ("C4", "d3")
                    , ("C4", "-M2"), ("C4", "P1"), ("C#4", "A3"), ("C5", "-m10"), ("C4", "M16")
                    , ("Gb4", "-M2") ])
      val pairs = List.concat (List.map (fn a => List.map (fn b => (a, b)) spelled) spelled)
      val () = checkInt "pairs under test" (11025, List.length pairs)
      val () = check "transposeBy a (intervalBetween (a, b)) = b, all pairs"
                 (List.all (fn (a, b) => M.eq (M.transposeBy a (M.intervalBetween (a, b)), b)) pairs)
      val () = check "ivlSemitones (intervalBetween (a, b)) = interval (a, b), all pairs"
                 (List.all (fn (a, b) => M.ivlSemitones (M.intervalBetween (a, b)) = M.interval (a, b))
                           pairs)
      val () = check "swapping the pitches negates the interval, all pairs"
                 (List.all (fn (a, b) =>
                    M.intervalBetween (b, a) = M.ivlNegate (M.intervalBetween (a, b))) pairs)
      val () = check "text round trip, all pairs"
                 (List.all (fn (a, b) =>
                    let val x = M.intervalBetween (a, b)
                    in M.ivlFromString (M.ivlToString x) = SOME x end) pairs)
      val () = check "quality and number rebuild the interval, all pairs"
                 (List.all (fn (a, b) =>
                    let val x = M.intervalBetween (a, b)
                    in M.ivl (M.ivlQuality x, M.ivlNumber x) = SOME x end) pairs)
      val () = check "transposing there and back, all pairs"
                 (List.all (fn (a, b) =>
                    let val x = M.intervalBetween (a, b)
                    in M.eq (M.transposeBy (M.transposeBy a x) (M.ivlNegate x), a) end) pairs)

      val () = section "spelled intervals: simple form and inversion"
      fun simple s = M.ivlToString (M.ivlSimple (iv s))
      fun inverted s = M.ivlToString (M.ivlInvert (iv s))
      val () = checkStringList "ivlSimple"
                 (["M2", "P5", "P8", "P8", "A1", "d8", "d8", "A1", "-M3", "m2", "P1", "M7", "P8", "AA1"],
                  List.map simple ["M9", "P12", "P8", "P15", "A8", "d8", "d15", "A15", "-M10", "m2",
                                   "P1", "M14", "P22", "AA8"])
      val () = checkStringList "ivlInvert"
                 (["m6", "M6", "d5", "A4", "P8", "P1", "P4", "m2", "d8", "A1", "-m6", "m7", "dd7", "P1"],
                  List.map inverted ["M3", "m3", "A4", "d5", "P1", "P8", "P5", "M7", "A1", "d8",
                                     "-M3", "M9", "AA2", "P15"])
      val () = checkStringList "a descending octave inverts to the unison, which has no direction"
                 (["P1", "P8"], [inverted "-P8", inverted "P1"])
      (* every simple interval but that one *)
      val simples =
        List.filter (fn x => M.ivlSimple x = x andalso x <> iv "-P8")
                    (List.map M.intervalBetween pairs)
      val () = check "a fair number of simple intervals were found"
                 (List.length simples > 3000)
      val () = check "inverting twice gives a simple interval back"
                 (List.all (fn x => M.ivlInvert (M.ivlInvert x) = x) simples)
      val () = check "an interval and its inversion make an octave"
                 (List.all (fn x =>
                    (if M.ivlNumber x < 0 then ~1 else 1)
                      * (M.ivlSemitones x + M.ivlSemitones (M.ivlInvert x)) = 12
                    andalso abs (M.ivlNumber x) + abs (M.ivlNumber (M.ivlInvert x)) = 9
                    andalso (M.ivlNumber x < 0) = (M.ivlNumber (M.ivlInvert x) < 0))
                    simples)
      val () = check "ivlSimple is idempotent and keeps the pitch class moved"
                 (List.all (fn (a, b) =>
                    let val x = M.intervalBetween (a, b)
                        val s = M.ivlSimple x
                    in M.ivlSimple s = s
                       andalso (M.ivlSemitones x - M.ivlSemitones s) mod 12 = 0
                       andalso abs (M.ivlNumber s) <= 8
                    end) pairs)

      val () = section "spelled intervals: long input"
      val longA = CharVector.tabulate (100000, fn _ => #"A")
      val () = check "100000 augmentations parse and print back"
                 (safely (fn () =>
                    case M.ivlFromString (longA ^ "4") of
                        SOME x => M.ivlSemitones x = 100005 andalso M.ivlToString x = longA ^ "4"
                                  andalso M.ivlQuality x = M.Augmented 100000
                      | NONE => false))
      val () = check "one more is refused, quietly"
                 (safely (fn () => not (isSome (M.ivlFromString (longA ^ "A4")))))
      val () = check "a long run of digits is refused, quietly"
                 (safely (fn () =>
                    not (isSome (M.ivlFromString ("M" ^ CharVector.tabulate (100000, fn _ => #"9"))))))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun respelling () =
    let
      val () = section "enharmonic respelling"
      fun via f xs = names (List.map (f o P) xs)
      val () = checkStringList "simplify"
                 (words "C4 C4 B3 G4 F4 E4 C#4 Db4 C4 Db4 C#4 A4",
                  via M.simplify (words "Dbb4 B#3 Cb4 F##4 E#4 Fb4 C#4 Db4 C4 Ebbb4 B##3 Bbb4"))
      val () = checkStringList "respellSharp"
                 (words "C#4 E4 C4 A#4 B3", via M.respellSharp (words "Db4 Fb4 C4 Bb4 Cb4"))
      val () = checkStringList "respellFlat"
                 (words "Db4 C4 Bb4 E4 Gb2", via M.respellFlat (words "C#4 B#3 A#4 Fb4 F#2"))
      val () = checkStringList "fromMidiFlat"
                 (words "Db4 Bb4 C4 B-2 Eb-1 Gb9",
                  names (List.map M.fromMidiFlat [61, 70, 60, ~1, 3, 126]))
      fun enh s = names (M.enharmonics (P s))
      val () = checkStringList "enharmonics of C4" (words "B#3 C4 Dbb4", enh "C4")
      val () = checkStringList "enharmonics of Db4" (words "B##3 C#4 Db4", enh "Db4")
      val () = checkStringList "enharmonics of G#4 (only two)" (words "G#4 Ab4", enh "G#4")
      val () = checkStringList "enharmonics of D4" (words "C##4 D4 Ebb4", enh "D4")
      val () = checkStringList "enharmonics of B4 cross the octave line" (words "A##4 B4 Cb5", enh "B4")
      val () = checkStringList "a triple flat is not listed among its own enharmonics"
                 (words "C#4 Db4", List.filter (fn s => s <> "B##3") (enh "Ebbb4"))
      val range = upto (~24, 151)
      val () = check "every respelling keeps the MIDI number"
                 (List.all (fn m =>
                    let val p = M.fromMidi m
                    in List.all (fn q => M.toMidi q = m)
                         ([M.simplify p, M.respellSharp p, M.respellFlat p, M.fromMidiFlat m]
                          @ M.enharmonics p)
                    end) range
                  andalso List.all (fn p =>
                    M.enharmonic (M.simplify p, p) andalso M.enharmonic (M.respellFlat p, p)
                    andalso M.enharmonic (M.respellSharp p, p)) spelled)
      val () = check "simplify leaves at most one accidental and is idempotent"
                 (List.all (fn p =>
                    let val s = M.simplify p
                    in abs (M.accidental s) <= 1 andalso M.eq (M.simplify s, s) end) spelled)
      val () = check "enharmonics: two accidentals at most, rising letter order, 3 or 2 names"
                 (List.all (fn m =>
                    let
                      val es = M.enharmonics (M.fromMidi m)
                      fun rising (a :: b :: t) = M.compare (a, b) = LESS andalso rising (b :: t)
                        | rising _ = true
                    in
                      List.all (fn q => abs (M.accidental q) <= 2) es andalso rising es
                      andalso List.length es = (if m mod 12 = 8 then 2 else 3)
                    end) range)
      val () = check "enharmonics contains the pitch itself up to double accidentals"
                 (List.all (fn p => List.exists (fn q => M.eq (p, q)) (M.enharmonics p)) spelled)

      val () = section "spelling in a key"
      fun inKey sg = String.concatWith " " (classes (List.map (M.fromMidiInKey sg) (upto (60, 71))))
      val () = checkString "C major" ("C C# D Eb E F F# G G# A Bb B", inKey 0)
      val () = checkString "Eb major" ("C Db D Eb E F Gb G Ab A Bb B", inKey ~3)
      val () = checkString "E major" ("B# C# D D# E E# F# G G# A A# B", inKey 4)
      val () = checkString "F major" ("C C# D Eb E F F# G Ab A Bb B", inKey ~1)
      val () = checkString "C# major" ("B# C# C## D# E E# F# F## G# G## A# B", inKey 7)
      val () = checkString "Cb major" ("C Db Ebb Eb Fb F Gb G Ab Bbb Bb Cb", inKey ~7)
      val () = checkStringList "octave follows the letter (B#3 and Cb5)"
                 (["B#3", "Cb5"], names [M.fromMidiInKey 4 60, M.fromMidiInKey ~7 71])
      val sigs = upto (~7, 7)
      val () = check "fromMidiInKey keeps the MIDI number, two accidentals at most"
                 (List.all (fn sg =>
                    List.all (fn m =>
                      let val p = M.fromMidiInKey sg m
                      in M.toMidi p = m andalso abs (M.accidental p) <= 2 end) range) sigs)
      val () = check "notes of the key are spelled as the key's scale spells them"
                 (List.all (fn sg =>
                    let val tonic = valOf (M.keyFromSignature sg M.MajorKey)
                    in List.all (fn p => M.eq (M.fromMidiInKey sg (M.toMidi p), p))
                                (M.scale tonic M.Major)
                    end) sigs)
      val big = ref (valOf Int.maxInt)
      val () = check "signatures beyond seven count as seven"
                 (safely (fn () =>
                    List.all (fn m =>
                      M.eq (M.fromMidiInKey 99 m, M.fromMidiInKey 7 m)
                      andalso M.eq (M.fromMidiInKey (!big) m, M.fromMidiInKey 7 m)
                      andalso M.eq (M.fromMidiInKey (~(!big)) m, M.fromMidiInKey ~7 m)) range))
      val () = checkStringList "transposeInKey"
                 (words "Bb4 F#4 Ab4 D4 Eb4",
                  names [ M.transposeInKey ~1 (P "F4") 5, M.transposeInKey 2 (P "D4") 4
                        , M.transposeInKey ~4 (P "C4") 8, M.transposeInKey 0 (P "C#4") 1
                        , M.transposeInKey 0 (P "D#4") 0 ])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* written out again here on purpose, as a check on the library's tables *)
  val chordSpecs =
    [ (M.MajorTriad, "", [0,4,7]), (M.MinorTriad, "m", [0,3,7]), (M.DimTriad, "dim", [0,3,6])
    , (M.AugTriad, "aug", [0,4,8]), (M.Maj7, "maj7", [0,4,7,11]), (M.Min7, "m7", [0,3,7,10])
    , (M.Dom7, "7", [0,4,7,10]), (M.Dim7, "dim7", [0,3,6,9]), (M.HalfDim7, "m7b5", [0,3,6,10])
    , (M.Sus2, "sus2", [0,2,7]), (M.Sus4, "sus4", [0,5,7]), (M.Maj6, "6", [0,4,7,9])
    , (M.Min6, "m6", [0,3,7,9]), (M.MinMaj7, "mmaj7", [0,3,7,11]), (M.Aug7, "7#5", [0,4,8,10])
    , (M.AugMaj7, "maj7#5", [0,4,8,11]), (M.Dom9, "9", [0,4,7,10,14])
    , (M.Maj9, "maj9", [0,4,7,11,14]), (M.Min9, "m9", [0,3,7,10,14])
    , (M.Dom11, "11", [0,4,7,10,14,17]), (M.Min11, "m11", [0,3,7,10,14,17])
    , (M.Dom13, "13", [0,4,7,10,14,21]), (M.Maj13, "maj13", [0,4,7,11,14,21])
    , (M.Add9, "add9", [0,4,7,14]), (M.SixNine, "69", [0,4,7,9,14])
    , (M.Dom7b5, "7b5", [0,4,6,10]), (M.Dom7b9, "7b9", [0,4,7,10,13])
    , (M.Dom7Sharp9, "7#9", [0,4,7,10,15]), (M.Dom7Sharp11, "7#11", [0,4,7,10,18])
    , (M.Power, "5", [0,7]) ]

  fun showReading { root, kind, inversion } =
    M.noteName root ^ " " ^ M.chordTypeName kind ^ " " ^ Int.toString inversion

  fun lowestOf ps =
    List.foldl (fn (p, b) => if M.toMidi p < M.toMidi b then p else b) (List.hd ps) ps

  fun indexOfPc (pc, ps) =
    let fun go (i, []) = ~1
          | go (i, q :: t) = if M.pitchClass q = pc then i else go (i + 1, t)
    in go (0, ps) end

  val powers = Vector.fromList [1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048]

  fun chords () =
    let
      val () = section "chord vocabulary"
      fun ch (r, ct) = String.concatWith " " (names (M.chord (P r) ct))
      val () = checkString "Csus2" ("C4 D4 G4", ch ("C4", M.Sus2))
      val () = checkString "Csus4" ("C4 F4 G4", ch ("C4", M.Sus4))
      val () = checkString "C6" ("C4 E4 G4 A4", ch ("C4", M.Maj6))
      val () = checkString "Cm6" ("C4 Eb4 G4 A4", ch ("C4", M.Min6))
      val () = checkString "C minor-major 7" ("C4 Eb4 G4 B4", ch ("C4", M.MinMaj7))
      val () = checkString "C7#5" ("C4 E4 G#4 Bb4", ch ("C4", M.Aug7))
      val () = checkString "Cmaj7#5" ("C4 E4 G#4 B4", ch ("C4", M.AugMaj7))
      val () = checkString "C9" ("C4 E4 G4 Bb4 D5", ch ("C4", M.Dom9))
      val () = checkString "Cmaj9" ("C4 E4 G4 B4 D5", ch ("C4", M.Maj9))
      val () = checkString "Cm9" ("C4 Eb4 G4 Bb4 D5", ch ("C4", M.Min9))
      val () = checkString "C11" ("C4 E4 G4 Bb4 D5 F5", ch ("C4", M.Dom11))
      val () = checkString "Cm11" ("C4 Eb4 G4 Bb4 D5 F5", ch ("C4", M.Min11))
      val () = checkString "C13 (no eleventh)" ("C4 E4 G4 Bb4 D5 A5", ch ("C4", M.Dom13))
      val () = checkString "Cmaj13 (no eleventh)" ("C4 E4 G4 B4 D5 A5", ch ("C4", M.Maj13))
      val () = checkString "Cadd9" ("C4 E4 G4 D5", ch ("C4", M.Add9))
      val () = checkString "C69" ("C4 E4 G4 A4 D5", ch ("C4", M.SixNine))
      val () = checkString "C7b5" ("C4 E4 Gb4 Bb4", ch ("C4", M.Dom7b5))
      val () = checkString "C7b9" ("C4 E4 G4 Bb4 Db5", ch ("C4", M.Dom7b9))
      val () = checkString "C7#9" ("C4 E4 G4 Bb4 D#5", ch ("C4", M.Dom7Sharp9))
      val () = checkString "C7#11" ("C4 E4 G4 Bb4 F#5", ch ("C4", M.Dom7Sharp11))
      val () = checkString "C5" ("C4 G4", ch ("C4", M.Power))
      val () = checkString "Eb7b9 has Fb, not E" ("Eb3 G3 Bb3 Db4 Fb4", ch ("Eb3", M.Dom7b9))
      val () = checkString "F#m6 has D#" ("F#3 A3 C#4 D#4", ch ("F#3", M.Min6))
      val () = checkString "Bbsus4" ("Bb3 Eb4 F4", ch ("Bb3", M.Sus4))
      val () = checkString "Dbmaj13" ("Db4 F4 Ab4 C5 Eb5 Bb5", ch ("Db4", M.Maj13))
      val () = checkString "B7#11 has E#" ("B3 D#4 F#4 A4 E#5", ch ("B3", M.Dom7Sharp11))
      val () = checkString "Absus2" ("Ab3 Bb3 Eb4", ch ("Ab3", M.Sus2))
      val () = checkString "A69" ("A3 C#4 E4 F#4 B4", ch ("A3", M.SixNine))
      val () = checkInt "thirty chord types" (30, List.length M.chordTypes)
      val () = checkEq "chordTypes is in the documented order"
                 (List.map #1 chordSpecs, M.chordTypes)
      val () = check "every chord sits on its root at the listed semitones"
                 (List.all (fn (ct, _, offs) =>
                    List.all (fn r =>
                      let val notes = M.chord r ct
                      in M.eq (List.hd notes, r)
                         andalso midis notes = List.map (fn n => M.toMidi r + n) offs
                      end) roots21) chordSpecs)
      val () = check "no chord note needs more than three accidentals on these roots"
                 (List.all (fn (ct, _, _) =>
                    List.all (fn r => List.all (fn p => abs (M.accidental p) <= 3) (M.chord r ct))
                             roots21) chordSpecs)
      val () = checkStringList "chordTypeName"
                 ([ "major", "half-diminished7", "sus4", "minor-major7", "augmented7", "six-nine"
                  , "dominant7#11", "power" ],
                  List.map M.chordTypeName [ M.MajorTriad, M.HalfDim7, M.Sus4, M.MinMaj7, M.Aug7
                                           , M.SixNine, M.Dom7Sharp11, M.Power ])
      val () = check "chordTypeName uses chordName's words for the first nine types"
                 (List.all (fn ct =>
                    M.chordName (M.chord c4 ct) = SOME ("C " ^ M.chordTypeName ct))
                    (List.take (M.chordTypes, 9)))
      fun distinct [] = true
        | distinct (x :: t) = not (List.exists (fn y => y = x) t) andalso distinct t
      val () = check "chord type names are all different"
                 (distinct (List.map M.chordTypeName M.chordTypes))

      val () = section "chord identification"
      val () = check "every chord type is identified in root position on every root"
                 (List.all (fn (ct, _, _) =>
                    List.all (fn r =>
                      case M.identify (M.chord r ct) of
                          SOME { root, kind, inversion } =>
                            M.eq (root, r) andalso kind = ct andalso inversion = 0
                        | NONE => false) roots21) chordSpecs)
      val () = check "every inversion is among the readings, with its bass counted"
                 (List.all (fn (ct, _, _) =>
                    List.all (fn r =>
                      let val notes = M.chord r ct
                      in
                        List.all (fn k =>
                          let
                            val inv = M.invert notes k
                            val want = indexOfPc (M.pitchClass (lowestOf inv), notes)
                          in
                            List.exists (fn { root, kind, inversion } =>
                              M.pitchClass root = M.pitchClass r andalso kind = ct
                              andalso inversion = want) (M.identifyAll inv)
                          end) (upto (0, List.length notes - 1))
                      end) roots21) chordSpecs)
      fun readings xs = List.map showReading (M.identifyAll (List.map P xs))
      val () = checkStringList "C E G A: the sixth chord first, then A minor 7"
                 (["C4 major6 0", "A4 minor7 1"], readings (words "C4 E4 G4 A4"))
      val () = checkStringList "A C E G: A minor 7 first"
                 (["A3 minor7 0", "C4 major6 3"], readings (words "A3 C4 E4 G4"))
      val () = checkStringList "a diminished seventh has four readings"
                 (["C4 diminished7 0", "Bbb4 diminished7 1", "Gb4 diminished7 2", "Eb4 diminished7 3"],
                  List.map showReading (M.identifyAll (M.chord c4 M.Dim7)))
      val () = checkStringList "an augmented triad has three"
                 (["C5 augmented 0", "G#4 augmented 1", "E4 augmented 2"], readings (words "E4 G#4 C5 C4"))
      val () = checkStringList "C D G is Csus2 or Gsus4"
                 (["C4 sus2 0", "G4 sus4 1"], readings (words "C4 D4 G4"))
      val () = checkStringList "C Eb G A is Cm6 or A half-diminished"
                 (["C4 minor6 0", "A4 half-diminished7 1"], readings (words "C4 Eb4 G4 A4"))
      val () = checkStringList "a 7b5 chord is also one a tritone away"
                 (["C4 dominant7b5 0", "Gb4 dominant7b5 2"], readings (words "C4 E4 Gb4 Bb4"))
      val () = checkStringList "octaves, doublings and order do not matter; the lowest note is the bass"
                 (["C4 major 2"], readings (words "C4 E4 G2 C5 E6"))
      val () = checkStringList "the root keeps its spelling"
                 (["Db4 major 0"], readings (words "Db4 F4 Ab4"))
      val () = checkStringList "first listed of two equally low notes is the bass"
                 (["E4 minor 0"], readings (words "E4 Fb4 G4 B4"))
      val () = checkStringList "a ninth chord with the ninth in the bass"
                 (["C4 dominant9 4"], readings (words "D3 C4 E4 G4 Bb4"))
      val () = check "nothing for no notes, one note, a cluster"
                 (List.null (M.identifyAll []) andalso not (isSome (M.identify []))
                  andalso not (isSome (M.identify [c4]))
                  andalso not (isSome (M.identify (List.map P ["C4", "C#4", "D4"]))))
      val () = check "identify is the head of identifyAll"
                 (List.all (fn (ct, _, _) =>
                    List.all (fn k =>
                      let val notes = M.invert (M.chord a4 ct) k
                      in Option.map showReading (M.identify notes)
                         = SOME (showReading (List.hd (M.identifyAll notes))) end) [0, 1])
                    chordSpecs)
      (* all 4095 sets of pitch classes, over each of their notes as the bass *)
      fun noteSets f =
        List.all (fn set =>
          let
            val members = List.filter (fn i => (set div Vector.sub (powers, i)) mod 2 = 1) (upto (0, 11))
            val upper = List.map (fn i => M.fromMidi (60 + i)) members
          in
            List.all (fn b => f (M.fromMidi (48 + b) :: upper)) members
          end) (upto (1, 4095))
      val () = check "no two readings of any set of notes share an inversion; they come in that order"
                 (noteSets (fn notes =>
                    let
                      fun rising (a :: b :: t) = #inversion a < #inversion b andalso rising (b :: t)
                        | rising (_ : { root : M.pitch, kind : M.chordType, inversion : int } list) = true
                    in
                      rising (M.identifyAll notes)
                    end))
      val many = List.tabulate (120000, fn i => M.fromMidi (36 + 12 * (i mod 5) + List.nth ([0, 4, 7], i mod 3)))
      val () = checkStringList "120000 notes of one chord"
                 (["C2 major 0"], List.map showReading (M.identifyAll many))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun symbols () =
    let
      val () = section "chord symbols: reading"
      fun from s =
        case M.chordFromSymbol 4 s of
            SOME ps => String.concatWith " " (names ps)
          | NONE => "none"
      val () = checkString "Cmaj7" ("C4 E4 G4 B4", from "Cmaj7")
      val () = checkString "F#m7b5" ("F#4 A4 C5 E5", from "F#m7b5")
      val () = checkString "Bb" ("Bb4 D5 F5", from "Bb")
      val () = checkString "Cb5 is a Cb power chord" ("Cb4 Gb4", from "Cb5")
      val () = checkString "C7b5" ("C4 E4 Gb4 Bb4", from "C7b5")
      val () = checkString "Ebm" ("Eb4 Gb4 Bb4", from "Ebm")
      val () = checkString "G7#9" ("G4 B4 D5 F5 A#5", from "G7#9")
      val () = checkString "Dbb7" ("Dbb4 Fb4 Abb4 Cbb5", from "Dbb7")
      val () = checkString "C/E" ("E4 G4 C5", from "C/E")
      val () = checkString "C/G" ("G4 C5 E5", from "C/G")
      val () = checkString "Am7/G" ("G5 A5 C6 E6", from "Am7/G")
      val () = checkString "C7/Bb" ("Bb4 C5 E5 G5", from "C7/Bb")
      val () = checkString "C/F# puts the foreign bass under the root" ("F#3 C4 E4 G4", from "C/F#")
      val () = checkString "C/Bb" ("Bb3 C4 E4 G4", from "C/Bb")
      val () = checkString "C/B" ("B3 C4 E4 G4", from "C/B")
      val () = checkString "C/Cb" ("Cb4 C4 E4 G4", from "C/Cb")
      val () = checkString "Dm/C#" ("C#4 D4 F4 A4", from "Dm/C#")
      val () = checkString "C6/9 and C69 agree" (from "C69", from "C6/9")
      val () = checkString "C69" ("C4 E4 G4 A4 D5", from "C69")
      val () = checkString "C69/E" ("E4 G4 A4 D5 C5", from "C69/E")
      val () = checkString "C6/9/E" ("E4 G4 A4 D5 C5", from "C6/9/E")
      val aliases =
        [ ("Cmaj", "C"), ("CM", "C"), ("Cmin", "Cm"), ("C-", "Cm"), ("C+", "Caug"), ("CM7", "Cmaj7")
        , ("Cmin7", "Cm7"), ("C-7", "Cm7"), ("Cmin7b5", "Cm7b5"), ("Csus", "Csus4"), ("Cmaj6", "C6")
        , ("Cmin6", "Cm6"), ("CmMaj7", "Cmmaj7"), ("CmM7", "Cmmaj7"), ("Cminmaj7", "Cmmaj7")
        , ("Caug7", "C7#5"), ("C+7", "C7#5"), ("Caugmaj7", "Cmaj7#5"), ("C+maj7", "Cmaj7#5")
        , ("CM9", "Cmaj9"), ("Cmin9", "Cm9"), ("Cmin11", "Cm11"), ("CM13", "Cmaj13") ]
      val () = check "alternative spellings of the suffix"
                 (List.all (fn (a, b) => from a = from b andalso from a <> "none") aliases)
      val () = check "malformed symbols give NONE"
                 (List.all (fn s => from s = "none")
                    [ "", "H", "c", "Cx", "C/", "C/H", "C//E", "/E", "Cm/", "C7b", "C maj7", "Cmaj7 "
                    , "m7", "C#/9", "C/e", "C/E4", "4", "#", "Cmaj7/", "C/E/G", "Csus3", "C7#", "Cdim9" ])
      val big = ref (valOf Int.maxInt)
      val () = check "octave is limited to -999..999, with no exception beyond"
                 (safely (fn () =>
                    isSome (M.chordFromSymbol 999 "C13") andalso isSome (M.chordFromSymbol ~999 "C/B")
                    andalso List.all (fn oct => not (isSome (M.chordFromSymbol oct "C")))
                                     [1000, ~1000, !big, ~(!big)]))
      val () = checkIntList "the octave argument places the root"
                 ([24, 28, 31], midis (valOf (M.chordFromSymbol 1 "C")))
      fun run (n, c) = CharVector.tabulate (n, fn _ => c)
      val () = check "root and bass accidentals are limited to -999..999, like make"
                 (safely (fn () =>
                    List.all (fn s => isSome (M.chordFromSymbol 4 s))
                      [ "C" ^ run (999, #"#") ^ "m7", "C" ^ run (999, #"b"), "C/D" ^ run (999, #"#")
                      , "C/D" ^ run (999, #"b"), "C" ^ run (1000, #"#") ^ "b" ]
                    andalso List.all (fn s => not (isSome (M.chordFromSymbol 4 s)))
                      [ "C" ^ run (1000, #"#") ^ "m7", "C" ^ run (1000, #"b"), "C/D" ^ run (1000, #"#")
                      , "C/D" ^ run (1000, #"b"), "C" ^ run (1000, #"#") ^ "/E" ]))
      val () = check "a symbol with 100000 sharps is refused without trouble"
                 (safely (fn () => not (isSome (M.chordFromSymbol 4 ("C" ^ run (100000, #"#") ^ "m7")))
                                   andalso not (isSome (M.chordFromSymbol 4 ("C/F" ^ run (100000, #"b"))))))

      val () = section "chord symbols: the bass is the lowest note"
      val () = checkString "C9/D" ("D3 C4 E4 G4 Bb4", from "C9/D")
      val () = checkString "Cadd9/D" ("D3 C4 E4 G4", from "Cadd9/D")
      val () = checkString "C11/F" ("F3 C4 E4 G4 Bb4 D5", from "C11/F")
      val () = checkString "C11/D" ("D3 C4 E4 G4 Bb4 F5", from "C11/D")
      val () = checkString "C13/A" ("A3 C4 E4 G4 Bb4 D5", from "C13/A")
      val () = checkString "C7b9/Db" ("Db3 C4 E4 G4 Bb4", from "C7b9/Db")
      val () = checkString "C7#9/D#" ("D#3 C4 E4 G4 Bb4", from "C7#9/D#")
      val () = checkString "C7#11/F#" ("F#3 C4 E4 G4 Bb4", from "C7#11/F#")
      val () = checkString "Bb13/G" ("G4 Bb4 D5 F5 Ab5 C6", from "Bb13/G")
      val () = checkString "a seventh in the bass of a ninth chord still inverts"
                 ("Bb4 D5 C5 E5 G5", from "C9/Bb")
      val () = checkString "a chord tone under another name is still that tone, spelled as written"
                 ("Fb4 G4 C5", from "C/Fb")
      val () = checkString "the root under another name is the root" ("C4 E4 G4", from "C/B#")
      val () = checkString "a ninth under another name" ("Ebb3 C4 E4 G4 Bb4", from "C9/Ebb")

      fun pcs ps =
        List.filter (fn i => List.exists (fn p => M.pitchClass p = i) ps) (upto (0, 11))
      fun sameSound (xs, ys) =
        pcs xs = pcs ys andalso M.pitchClass (lowestOf xs) = M.pitchClass (lowestOf ys)
      (* the symbol printed for the notes, and whether reading it back gives the
         same pitch classes over the same bass and then the same symbol again *)
      fun printed notes =
        case M.chordSymbol notes of
            NONE => NONE
          | SOME s =>
              (case M.chordFromSymbol 4 s of
                   NONE => NONE
                 | SOME again =>
                     if sameSound (notes, again) andalso M.chordSymbol again = SOME s
                     then SOME s else NONE)
      val () = check "every chord tone as the bass: lowest, same notes, and the symbol comes back"
                 (List.all (fn (ct, suffix, _) =>
                    List.all (fn r =>
                      let
                        val plain = M.chord r ct
                        val name = M.pitchClassName r ^ suffix
                        (* the tone under each of its names; the root only as itself *)
                        fun ok (i, t) =
                          List.all (fn b => named (i, b)) (if i = 0 then [t] else M.enharmonics t)
                        and named (i, t) =
                          let
                            val s = name ^ "/" ^ M.pitchClassName t
                            val notes = valOf (M.chordFromSymbol 4 s)
                            val low = lowestOf notes
                          in
                            M.pitchClassName low = M.pitchClassName t
                            andalso M.eq (low, hd notes)
                            andalso List.length notes = List.length plain
                            andalso pcs notes = pcs plain
                            andalso List.exists (fn { kind, inversion, ... } => kind = ct andalso inversion = i)
                                                (M.identifyAll notes)
                            andalso
                              (case (printed notes, M.identifyAll notes) of
                                   (SOME back, [_]) => back = (if i = 0 then name else s)
                                 | (SOME _, _) => true
                                 | (NONE, _) => false)
                          end
                      in
                        List.all ok (ListPair.zip (upto (0, List.length plain - 1), plain))
                      end) roots21) chordSpecs)
      val () = check "every other note as the bass: below the root as written, and the symbol comes back"
                 (List.all (fn (ct, suffix, _) =>
                    List.all (fn r =>
                      let
                        val plain = M.chord r ct
                        val name = M.pitchClassName r ^ suffix
                        fun ok b =
                          M.pitchClass b = M.pitchClass r
                          orelse indexOfPc (M.pitchClass b, plain) >= 0
                          orelse
                          let
                            val s = name ^ "/" ^ M.pitchClassName b
                            val notes = valOf (M.chordFromSymbol 4 s)
                            val low = hd notes
                            val gap = M.interval (low, r)
                          in
                            names (tl notes) = names plain
                            andalso M.pitchClassName low = M.pitchClassName b
                            andalso gap >= 1 andalso gap <= 12
                            andalso M.eq (low, lowestOf notes)
                            andalso
                              (case (printed notes, M.identifyAll notes, M.identifyAll plain) of
                                   (SOME back, [], [_]) => back = s
                                 | (SOME _, _, _) => true
                                 | (NONE, _, _) => false)
                          end
                      in
                        List.all ok roots21
                      end) roots21) chordSpecs)

      val () = section "chord symbols: writing"
      fun sym xs = M.chordSymbol (List.map P xs)
      val () = checkEq "C/E" (SOME "C/E", sym (words "E4 G4 C5"))
      val () = checkEq "Cmaj7" (SOME "Cmaj7", sym (words "C4 E4 G4 B4"))
      val () = checkEq "F#m7b5" (SOME "F#m7b5", sym (words "F#3 A3 C4 E4"))
      val () = checkEq "C/F#" (SOME "C/F#", sym (words "F#3 C4 E4 G4"))
      val () = checkEq "C7/Bb" (SOME "C7/Bb", sym (words "Bb3 C4 E4 G4"))
      val () = checkEq "Am7" (SOME "Am7", sym (words "A3 C4 E4 G4"))
      val () = checkEq "C6/E" (SOME "C6/E", sym (words "E4 G4 A4 C5"))
      val () = checkEq "Ebm/Gb" (SOME "Ebm/Gb", sym (words "Gb3 Bb3 Eb4"))
      val () = checkEq "Dm/Eb (a bass foreign to the chord)" (SOME "Dm/Eb", sym (words "Eb3 D4 F4 A4"))
      val () = checkEq "a bass that completes another chord is read as that chord"
                 (SOME "Dmmaj7/C#", sym (words "C#4 D4 F4 A4"))
      val () = checkEq "Cm7 over Eb is written Eb6"
                 (SOME "Eb6", M.chordSymbol (valOf (M.chordFromSymbol 4 "Cm7/Eb")))
      val () = checkEq "C over D is written Cadd9/D"
                 (SOME "Cadd9/D", M.chordSymbol (valOf (M.chordFromSymbol 4 "C/D")))
      val () = checkEq "Cdim7 over Eb is written Ebdim7"
                 (SOME "Ebdim7", M.chordSymbol (valOf (M.chordFromSymbol 4 "Cdim7/Eb")))
      val () = checkEq "C9/D, C13/A and C7b9/Db come back with the slash"
                 ([SOME "C9/D", SOME "C13/A", SOME "C7b9/Db"],
                  List.map (fn s => M.chordSymbol (valOf (M.chordFromSymbol 4 s))) ["C9/D", "C13/A", "C7b9/Db"])
      val () = checkEq "G5" (SOME "G5", sym (words "G2 D3 G3"))
      val () = checkEq "a cluster has no symbol" (NONE, sym (words "C4 C#4 D4"))
      val () = checkEq "a cluster over a bass has none either" (NONE, sym (words "A2 C4 C#4 D4"))
      val () = checkEq "no notes, no symbol" (NONE, M.chordSymbol [])
      val many = List.tabulate (120000, fn i => M.fromMidi (48 + 16 * (i mod 4) - (i mod 4) div 2))
      val () = checkEq "120000 notes of one chord" (SOME "Cmaj7", M.chordSymbol many)
      val () = checkEq "120000 notes over a foreign bass"
                 (SOME "Cmaj7/F#", M.chordSymbol (many @ [P "F#1"]))
      val () = check "symbol, chord, symbol: every type on every root"
                 (List.all (fn (_, suffix, _) =>
                    List.all (fn r =>
                      let val s = M.pitchClassName r ^ suffix
                      in
                        case M.chordFromSymbol 4 s of
                            SOME notes => M.chordSymbol notes = SOME s
                          | NONE => false
                      end) roots21) chordSpecs)
      val () = check "chordFromSymbol gives exactly chord root kind"
                 (List.all (fn (ct, suffix, _) =>
                    List.all (fn r =>
                      Option.map names (M.chordFromSymbol 4 (M.pitchClassName r ^ suffix))
                      = SOME (names (M.chord r ct))) roots21) chordSpecs)
      val () = check "first inversions round trip through the slash form"
                 (List.all (fn ct =>
                    List.all (fn r =>
                      let
                        val notes = M.chord r ct
                        val s = valOf (M.chordSymbol notes) ^ "/"
                                ^ M.pitchClassName (List.nth (notes, 1))
                        val built = valOf (M.chordFromSymbol 4 s)
                      in
                        names built = names (M.invert notes 1) andalso M.chordSymbol built = SOME s
                      end) roots21)
                    [M.MajorTriad, M.MinorTriad, M.DimTriad, M.Maj7, M.Dom7, M.Dom9])

      val () = section "pitch class names"
      val () = checkEq "parsePitchClass"
                 ([SOME (#"F", 1), SOME (#"B", ~2), SOME (#"C", 0), SOME (#"E", 0), NONE, NONE, NONE, NONE],
                  List.map M.parsePitchClass ["F#", "Bbb", "C", "E#b", "", "F#4", "f", "#"])
      val () = checkEq "parsePitchClass limits the accidental to -999..999"
                 ([SOME (#"C", 999), SOME (#"C", ~999), NONE, NONE, NONE],
                  List.map (fn (n, c) => M.parsePitchClass ("C" ^ run (n, c)))
                           [(999, #"#"), (999, #"b"), (1000, #"#"), (1000, #"b"), (100000, #"#")])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun scales () =
    let
      val () = section "scale vocabulary"
      fun sc (r, st) = String.concatWith " " (classes (M.scale (P r) st))
      val () = checkString "C blues" ("C Eb F Gb G Bb", sc ("C4", M.Blues))
      val () = checkString "A blues" ("A C D Eb E G", sc ("A3", M.Blues))
      val () = checkString "C harmonic major" ("C D E F G Ab B", sc ("C4", M.HarmonicMajor))
      val () = checkString "C altered" ("C Db Eb Fb Gb Ab Bb", sc ("C4", M.Altered))
      val () = checkString "F lydian dominant" ("F G A B C D Eb", sc ("F4", M.LydianDominant))
      val () = checkString "E phrygian dominant" ("E F G# A B C D", sc ("E4", M.PhrygianDominant))
      val () = checkString "A hungarian minor" ("A B C D# E F G#", sc ("A3", M.HungarianMinor))
      val () = checkString "C diminished whole-half" ("C D Eb F Gb Ab A B", sc ("C4", M.DiminishedWholeHalf))
      val () = checkString "C diminished half-whole" ("C Db Eb E F# G A Bb", sc ("C4", M.DiminishedHalfWhole))
      val () = checkString "Bb bebop dominant" ("Bb C D Eb F G Ab A", sc ("Bb3", M.BebopDominant))
      val () = checkString "C bebop major" ("C D E F G Ab A B", sc ("C4", M.BebopMajor))
      val () = checkStringList "octaves inside a scale" (words "A3 C4 D4 Eb4 E4 G4", names (M.scale (P "A3") M.Blues))
      val () = checkInt "twenty-five scale types" (25, List.length M.scaleTypes)
      val sizes = [7,7,7,7,7,7,7,7,7,7,7,5,5,12,6,6,7,7,7,7,7,8,8,8,8]
      val () = checkIntList "sizes of the scales, in order"
                 (sizes, List.map (fn st => List.length (M.scale c4 st)) M.scaleTypes)
      val () = check "every scale starts on its root and rises within one octave"
                 (List.all (fn st =>
                    List.all (fn r =>
                      let
                        val ns = M.scale r st
                        fun rising (a :: b :: t) = a < b andalso rising (b :: t)
                          | rising _ = true
                        val ms = midis ns
                      in
                        M.eq (List.hd ns, r) andalso rising ms
                        andalso List.last ms < M.toMidi r + 12
                      end) roots21) M.scaleTypes)
      val () = checkStringList "scaleTypeName"
                 ([ "major", "natural minor", "melodic minor", "major pentatonic", "whole tone"
                  , "blues", "lydian dominant", "diminished half-whole", "bebop major" ],
                  List.map M.scaleTypeName
                    [ M.Major, M.NaturalMinor, M.MelodicMinor, M.MajorPentatonic, M.WholeTone
                    , M.Blues, M.LydianDominant, M.DiminishedHalfWhole, M.BebopMajor ])
      fun distinct [] = true
        | distinct (x :: t) = not (List.exists (fn y => y = x) t) andalso distinct t
      val () = check "scale type names are all different"
                 (distinct (List.map M.scaleTypeName M.scaleTypes))

      val () = section "scale queries"
      val () = checkStringList "scaleDegree of C major at 1 5 7 8 9 15 0 -6 -7"
                 (words "C4 G4 B4 C5 D5 C6 B3 C3 B2",
                  names (List.map (M.scaleDegree c4 M.Major) [1, 5, 7, 8, 9, 15, 0, ~6, ~7]))
      val () = checkStringList "scaleDegree of a pentatonic wraps after five"
                 (words "A4 C5 D5 G3", names (List.map (M.scaleDegree c4 M.MajorPentatonic) [5, 6, 7, ~1]))
      val () = checkStringList "scaleDegree keeps the scale's spelling"
                 (words "Gb4 Gb5 Fb4", names [ M.scaleDegree (P "Db4") M.Major 4
                                             , M.scaleDegree (P "Db4") M.Major 11
                                             , M.scaleDegree (P "Db4") M.NaturalMinor 3 ])
      val () = checkStringList "scaleRange, two octaves"
                 (words "C4 D4 E4 F4 G4 A4 B4 C5 D5 E5 F5 G5 A5 B5 C6", names (M.scaleRange c4 M.Major 2))
      val () = checkStringList "scaleRange, one pentatonic octave"
                 (words "A3 C4 D4 E4 G4 A4", names (M.scaleRange (P "A3") M.MinorPentatonic 1))
      val () = checkStringList "scaleRange of no octaves is the root"
                 (["Eb4", "Eb4"], names (M.scaleRange (P "Eb4") M.Major 0 @ M.scaleRange (P "Eb4") M.Major ~3))
      val () = check "scaleRange agrees with scaleDegree"
                 (List.all (fn st =>
                    names (M.scaleRange (P "F#3") st 3)
                    = names (List.tabulate (3 * List.length (M.scale c4 st) + 1,
                                            fn i => M.scaleDegree (P "F#3") st (i + 1))))
                    M.scaleTypes)
      val long = M.scaleRange c4 M.Major 20000
      val () = checkInt "20000 octaves make 140001 notes" (140001, List.length long)
      val () = checkString "and end on the tonic" ("C20004", M.noteName (List.last long))
      val () = checkEq "scaleContains goes by pitch class"
                 ([true, false, true, true, false, true],
                  [ M.scaleContains c4 M.Major (P "E7"), M.scaleContains c4 M.Major (P "F#4")
                  , M.scaleContains c4 M.Major (P "Fb2"), M.scaleContains c4 M.Major (P "B#3")
                  , M.scaleContains (P "A3") M.MinorPentatonic (P "B3")
                  , M.scaleContains (P "A3") M.Blues (P "D#9") ])
      val () = check "a scale contains exactly its own pitch classes"
                 (List.all (fn st =>
                    let val ns = M.scale (P "Bb3") st
                    in List.all (fn m =>
                         M.scaleContains (P "Bb3") st (M.fromMidi m)
                         = List.exists (fn q => M.pitchClass q = m mod 12) ns) (upto (0, 23))
                    end) M.scaleTypes)

      val () = section "scale identification"
      fun show (p, st) = M.pitchClassName p ^ " " ^ M.scaleTypeName st
      fun ids ps = List.map show (M.identifyScale ps)
      val () = checkStringList "the white keys"
                 ([ "C major", "C ionian", "D dorian", "E phrygian", "F lydian", "G mixolydian"
                  , "A natural minor", "A aeolian", "B locrian" ], ids (M.scale c4 M.Major))
      val () = checkStringList "tonics are tried in the order given"
                 ([ "A natural minor", "A aeolian", "B locrian", "C major", "C ionian", "D dorian"
                  , "E phrygian", "F lydian", "G mixolydian" ], ids (M.scale (P "A3") M.NaturalMinor))
      val () = checkStringList "five notes" (["C major pentatonic", "A minor pentatonic"],
                                            ids (List.map P (words "C4 D4 E4 G4 A4")))
      val () = checkStringList "melodic minor and its modes"
                 (["C melodic minor", "F lydian dominant", "B altered"], ids (M.scale c4 M.MelodicMinor))
      val () = checkStringList "harmonic minor and the phrygian dominant"
                 (["A harmonic minor", "E phrygian dominant"], ids (M.scale (P "A3") M.HarmonicMinor))
      val () = checkStringList "the diminished scale reads eight ways"
                 ([ "C diminished whole-half", "D diminished half-whole", "Eb diminished whole-half"
                  , "F diminished half-whole", "Gb diminished whole-half", "Ab diminished half-whole"
                  , "A diminished whole-half", "B diminished half-whole" ],
                  ids (M.scale c4 M.DiminishedWholeHalf))
      val () = checkInt "whole tone: six readings" (6, List.length (ids (M.scale c4 M.WholeTone)))
      val () = checkInt "chromatic: twelve readings" (12, List.length (ids (M.scale c4 M.Chromatic)))
      val () = checkStringList "blues" (["C blues"], ids (M.scale c4 M.Blues))
      val () = checkStringList "spelling and octave do not matter"
                 (["B# major pentatonic", "A minor pentatonic"], ids (List.map P (words "B#2 D7 Fb4 G4 A1 D2")))
      val () = check "nothing for no notes or an unknown set"
                 (List.null (M.identifyScale []) andalso List.null (ids (List.map P (words "C4 C#4 D4"))))
      val () = check "every scale is identified on its own root"
                 (List.all (fn st =>
                    List.all (fn r =>
                      List.exists (fn (p, k) => M.eq (p, r) andalso k = st)
                                  (M.identifyScale (M.scale r st))) roots21) M.scaleTypes)
      val () = checkInt "140001 notes: still the nine readings" (9, List.length (M.identifyScale long))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun keys () =
    let
      val () = section "keys: signatures"
      val sigs = upto (~7, 7)
      val () = checkStringList "major tonics from seven flats to seven sharps"
                 (words "Cb4 Gb4 Db4 Ab4 Eb4 Bb4 F4 C4 G4 D4 A4 E4 B4 F#4 C#4",
                  names (List.map (fn s => valOf (M.keyFromSignature s M.MajorKey)) sigs))
      val () = checkStringList "minor tonics from seven flats to seven sharps"
                 (words "Ab4 Eb4 Bb4 F4 C4 G4 D4 A4 E4 B4 F#4 C#4 G#4 D#4 A#4",
                  names (List.map (fn s => valOf (M.keyFromSignature s M.MinorKey)) sigs))
      val () = check "keySignatureOf undoes keyFromSignature, all 30 keys"
                 (List.all (fn s =>
                    List.all (fn md => M.keySignatureOf (valOf (M.keyFromSignature s md), md) = s)
                             [M.MajorKey, M.MinorKey]) sigs)
      val () = checkIntList "minor key signatures: A E D C F# Bb G#"
                 ([0, 1, ~1, ~3, 3, ~5, 5],
                  List.map (fn s => M.keySignatureOf (P s, M.MinorKey)) (words "A3 E4 D4 C4 F#4 Bb3 G#3"))
      val () = check "a minor key's signature counts the accidentals of its scale"
                 (List.all (fn r =>
                    M.keySignatureOf (r, M.MinorKey)
                    = List.foldl (fn (p, a) => a + M.accidental p) 0 (M.scale r M.NaturalMinor))
                    roots21)
      val () = check "no key beyond seven accidentals"
                 (List.all (fn (s, md) => not (isSome (M.keyFromSignature s md)))
                    [(8, M.MajorKey), (~8, M.MajorKey), (8, M.MinorKey), (~8, M.MinorKey), (100, M.MajorKey)])
      val () = checkStringList "two sharps" (["F#", "C#"], M.keyAccidentals 2)
      val () = checkStringList "three flats" (["Bb", "Eb", "Ab"], M.keyAccidentals ~3)
      val () = checkStringList "none" ([], M.keyAccidentals 0)
      val () = checkStringList "seven sharps" (words "F# C# G# D# A# E# B#", M.keyAccidentals 7)
      val () = checkStringList "seven flats" (words "Bb Eb Ab Db Gb Cb Fb", M.keyAccidentals ~7)
      val () = checkStringList "eight sharps start doubling" (words "F## C# G# D# A# E# B#", M.keyAccidentals 8)
      val () = checkStringList "nine flats" (words "Bbb Ebb Ab Db Gb Cb Fb", M.keyAccidentals ~9)
      val () = checkStringList "fourteen and beyond"
                 (words "F## C## G## D## A## E## B##", M.keyAccidentals 14)
      val big = ref (valOf Int.maxInt)
      val () = check "beyond fourteen counts as fourteen"
                 (safely (fn () => M.keyAccidentals 15 = M.keyAccidentals 14
                                   andalso M.keyAccidentals (!big) = M.keyAccidentals 14
                                   andalso M.keyAccidentals (~(!big)) = M.keyAccidentals ~14))
      val () = check "the accidentals are the altered notes of the scale, all 15 major keys"
                 (List.all (fn s =>
                    let
                      val sc = M.scale (valOf (M.keyFromSignature s M.MajorKey)) M.Major
                      val altered = List.filter (fn p => M.accidental p <> 0) sc
                      val listed = M.keyAccidentals s
                    in
                      List.length altered = List.length listed
                      andalso List.all (fn p => List.exists (fn n => n = M.pitchClassName p) listed) altered
                    end) sigs)

      val () = section "keys: relations and diatonic chords"
      fun showKey (p, md) = M.noteName p ^ (case md of M.MajorKey => " major" | M.MinorKey => " minor")
      val () = checkStringList "parallel keys"
                 (["C4 minor", "F#3 major"],
                  [showKey (M.parallelKey (c4, M.MajorKey)), showKey (M.parallelKey (P "F#3", M.MinorKey))])
      val () = checkStringList "relative keys"
                 (["A3 minor", "C5 major", "Bb3 minor", "Eb4 major"],
                  List.map (showKey o M.relativeKey)
                    [(c4, M.MajorKey), (a4, M.MinorKey), (P "Db4", M.MajorKey), (c4, M.MinorKey)])
      val () = check "relative keys share a signature, parallel keys differ by three"
                 (List.all (fn r =>
                    List.all (fn md =>
                      M.keySignatureOf (M.relativeKey (r, md)) = M.keySignatureOf (r, md)
                      andalso abs (M.keySignatureOf (M.parallelKey (r, md)) - M.keySignatureOf (r, md)) = 3)
                      [M.MajorKey, M.MinorKey]) roots21)
      val () = checkStringList "keyScale of A minor"
                 (words "A3 B3 C4 D4 E4 F4 G4", names (M.keyScale (P "A3", M.MinorKey)))
      fun kinds chs =
        List.map (fn ch => case M.identify ch of
                               SOME { kind, inversion = 0, ... } => M.chordTypeName kind
                             | _ => "?") chs
      val () = checkStringList "triads of C major"
                 (words "major minor minor major major minor diminished",
                  kinds (M.diatonicTriads (c4, M.MajorKey)))
      val () = checkStringList "triads of A minor (natural)"
                 (words "minor diminished major minor minor major major",
                  kinds (M.diatonicTriads (P "A3", M.MinorKey)))
      val () = checkStringList "triads of A harmonic minor"
                 (words "minor diminished augmented minor major major diminished",
                  kinds (M.scaleTriads (P "A3") M.HarmonicMinor))
      val () = checkStringList "sevenths of C major"
                 (words "major7 minor7 minor7 major7 dominant7 minor7 half-diminished7",
                  kinds (M.diatonicSevenths (c4, M.MajorKey)))
      val () = checkStringList "sevenths of A harmonic minor"
                 (words "minor-major7 half-diminished7 augmented-major7 minor7 dominant7 major7 diminished7",
                  kinds (M.scaleSevenths (P "A3") M.HarmonicMinor))
      val () = checkStringList "first, fifth and seventh triad of Eb major, by name"
                 (words "Eb4 G4 Bb4 | Bb4 D5 F5 | D5 F5 Ab5",
                  let val t = M.diatonicTriads (P "Eb4", M.MajorKey)
                  in names (List.nth (t, 0)) @ ["|"] @ names (List.nth (t, 4)) @ ["|"] @ names (List.nth (t, 6)) end)
      val () = checkStringList "seventh on the leading note of G# harmonic minor"
                 (words "F##4 A#4 C#5 E5", names (List.nth (M.scaleSevenths (P "G#3") M.HarmonicMinor, 6)))
      val () = checkIntList "scales that are not seven notes have no such chords"
                 ([0, 0, 0, 0], List.map (fn st => List.length (M.scaleTriads c4 st))
                                         [M.MajorPentatonic, M.Chromatic, M.Blues, M.BebopMajor])
      val () = check "each diatonic chord is rooted on its scale degree, all 30 keys"
                 (List.all (fn s =>
                    List.all (fn md =>
                      let
                        val key = (valOf (M.keyFromSignature s md), md)
                        val sc = M.keyScale key
                      in
                        ListPair.all (fn (deg, ch) => M.eq (List.hd ch, deg)) (sc, M.diatonicTriads key)
                        andalso ListPair.all (fn (deg, ch) => M.eq (List.hd ch, deg) andalso List.length ch = 4)
                                             (sc, M.diatonicSevenths key)
                        andalso List.all (fn ch => List.all (fn p => M.scaleContains (#1 key)
                                            (case md of M.MajorKey => M.Major | M.MinorKey => M.NaturalMinor) p) ch)
                                         (M.diatonicSevenths key)
                      end) [M.MajorKey, M.MinorKey]) sigs)
      val () = checkEq "degreeOf"
                 ([SOME 5, NONE, SOME 3, SOME 1, SOME 7, NONE, SOME 6],
                  [ M.degreeOf (c4, M.MajorKey) (P "G2"), M.degreeOf (c4, M.MajorKey) (P "F#4")
                  , M.degreeOf (P "A3", M.MinorKey) (P "C4"), M.degreeOf (c4, M.MajorKey) (P "B#6")
                  , M.degreeOf (P "Eb4", M.MajorKey) (P "D4"), M.degreeOf (P "A3", M.MinorKey) (P "G#4")
                  , M.degreeOf (c4, M.MinorKey) (P "Ab4") ])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun frequencies () =
    let
      val () = section "frequency tools"
      val tol = 1.0E~6
      val range = upto (~30, 160)
      val () = check "freqEqualAt 440 is freqEqual, bit for bit"
                 (List.all (fn m => Real.== (M.freqEqualAt 440.0 (M.fromMidi m), M.freqEqual (M.fromMidi m)))
                           range)
      val () = check "midiToFreq is freqEqual of the pitch, bit for bit"
                 (List.all (fn m => Real.== (M.midiToFreq m, M.freqEqual (M.fromMidi m))) range)
      val () = checkRealTol tol "A4 at 432" (432.0, M.freqEqualAt 432.0 a4)
      val () = checkRealTol tol "A5 at 432" (864.0, M.freqEqualAt 432.0 (P "A5"))
      val () = checkRealTol tol "A3 at 415" (207.5, M.freqEqualAt 415.0 (P "A3"))
      val () = checkRealTol tol "C4 at 442" (261.625565301 * 442.0 / 440.0, M.freqEqualAt 442.0 c4)
      val () = checkRealTol tol "midiToFreq 69" (440.0, M.midiToFreq 69)
      val () = checkRealTol tol "midiToFreq 21" (27.5, M.midiToFreq 21)
      val () = checkRealTol tol "midiToFreq 64" (329.6275569, M.midiToFreq 64)

      fun nearest f =
        case M.fromFrequency f of
            SOME (p, c) => (M.noteName p, c)
          | NONE => ("none", 0.0)
      fun checkNearest label (f, wantName, wantCents) =
        let val (n, c) = nearest f
        in check label (n = wantName andalso close 1.0E~4 (c, wantCents)) end
      val () = checkNearest "440 Hz is A4 exactly" (440.0, "A4", 0.0)
      val () = checkNearest "450 Hz is A4 + 38.9058 cents" (450.0, "A4", 38.905773)
      val () = checkNearest "430 Hz is A4 - 39.8002 cents" (430.0, "A4", ~39.800237)
      val () = checkNearest "261.63 Hz is C4" (261.63, "C4", 0.029345)
      val () = checkNearest "466.16 Hz is A#4 (sharp spelling)" (466.16, "A#4", ~0.013970)
      val () = checkNearest "27.5 Hz is A0" (27.5, "A0", 0.0)
      val () = checkNearest "1000 Hz is B5 + 21.3095 cents" (1000.0, "B5", 21.309485)
      val () = checkNearest "8 Hz is C-1 - 37.6317 cents" (8.0, "C-1", ~37.631656)
      val () = checkNearest "20 kHz is D#10, outside MIDI" (20000.0, "D#10", 7.623199)
      val () = checkBool "and inMidiRange says so"
                 (false, M.inMidiRange (#1 (valOf (M.fromFrequency 20000.0))))
      val nan = 0.0 / 0.0
      val () = check "no pitch for zero, negative, NaN or infinite input"
                 (safely (fn () =>
                    List.all (not o isSome o M.fromFrequency)
                      [0.0, ~0.0, ~1.0, ~440.0, nan, Real.posInf, Real.negInf]))
      val () = check "the smallest and largest reals get a pitch, and nothing is raised"
                 (safely (fn () =>
                    List.all (fn f =>
                      case M.fromFrequency f of
                          SOME (_, c) => c >= ~50.0 andalso c <= 50.0
                        | NONE => false)
                      [Real.minPos, Real.minNormalPos, Real.maxFinite, 1.0E~300, 1.0E300]))
      val () = check "fromFrequency undoes midiToFreq"
                 (List.all (fn m =>
                    case M.fromFrequency (M.midiToFreq m) of
                        SOME (p, c) => M.toMidi p = m andalso Real.abs c < 1.0E~6
                      | NONE => false) range)
      val () = check "a pitch 20 cents sharp or flat is heard as such"
                 (List.all (fn m =>
                    List.all (fn off =>
                      case M.fromFrequency (M.midiToFreq m * Math.pow (2.0, off / 1200.0)) of
                          SOME (p, c) => M.toMidi p = m andalso close 1.0E~6 (c, off)
                        | NONE => false) [20.0, ~20.0, 49.0, ~49.0]) range)
      val () = check "fromFrequencyAt moves the reference"
                 (case (M.fromFrequencyAt 432.0 432.0, M.fromFrequencyAt 415.0 440.0) of
                      (SOME (p, c), SOME (q, d)) =>
                        M.noteName p = "A4" andalso Real.abs c < 1.0E~9
                        andalso M.noteName q = "A#4" andalso close 1.0E~4 (d, 1.270569)
                    | _ => false)
      (* With the reference at 1 Hz its logarithm is exactly 0, so the reals next
         to 2^(k/24), k odd, include some that come out exactly half way
         between two pitches; those belong to the upper one, at -50 cents. *)
      fun around k =
        let
          val f = Math.pow (2.0, real k / 24.0)
          val ulp = Math.pow (2.0, ~52.0)
        in
          List.map (fn i => f + real i * ulp) (upto (~40, 40))
        end
      fun halfway k =
        let
          val upper = 69 + (k + 1) div 2
          val got = List.map (fn f => valOf (M.fromFrequencyAt 1.0 f)) (around k)
        in
          List.exists (fn (_, c) => Real.== (c, ~50.0)) got
          andalso List.all (fn (p, c) =>
                    if c < 0.0 then M.toMidi p = upper andalso c >= ~50.0
                    else M.toMidi p = upper - 1 andalso c < 50.0) got
        end
      val () = check "exactly half way between two pitches is the upper one at -50 cents"
                 (List.all halfway [1, 3, 5, 7, 9, 11])
      val () = check "fromFrequencyAt needs a positive finite reference"
                 (safely (fn () =>
                    List.all (fn r => not (isSome (M.fromFrequencyAt r 440.0)))
                             [0.0, ~440.0, nan, Real.posInf]
                    andalso isSome (M.fromFrequencyAt Real.minPos Real.maxFinite)
                    andalso isSome (M.fromFrequencyAt Real.maxFinite Real.minPos)))

      val () = section "just ratios and cents"
      val ratios = [ (1, 1), (16, 15), (9, 8), (6, 5), (5, 4), (4, 3), (45, 32)
                   , (3, 2), (8, 5), (5, 3), (9, 5), (15, 8) ]
      val () = checkEq "justRatio within the octave"
                 (ratios, List.map (fn i => M.justRatio c4 (M.fromMidi (60 + i))) (upto (0, 11)))
      val () = checkEq "justRatio across octaves, in lowest terms"
                 ([(3, 4), (5, 2), (4, 1), (1, 4), (8, 3), (15, 16), (8, 15), (45, 16), (45, 64), (2, 1)],
                  List.map (fn s => M.justRatio c4 (P s))
                           ["G3", "E5", "C6", "C2", "F5", "B3", "Db3", "F#5", "F#3", "B#4"])
      val () = check "freqJust is the tonic's frequency times justRatio"
                 (List.all (fn t =>
                    List.all (fn m =>
                      let val p = M.fromMidi m
                          val (n, d) = M.justRatio t p
                          val want = M.freqEqual t * real n / real d
                      in Real.abs (M.freqJust t p - want) <= 1.0E~9 * want end) (upto (12, 115)))
                    [c4, P "Eb2", P "F#5"])
      val () = checkEq "24 octaves still fit"
                 ([(16777216, 1), (1, 16777216)], [M.justRatio (P "C0") (P "C24"), M.justRatio (P "C24") (P "C0")])
      val () = checkRaises "more than 24 octaves up raises Overflow"
                 (fn () => M.justRatio (P "C0") (P "C25"))
      val () = checkRaises "more than 24 octaves down raises Overflow"
                 (fn () => M.justRatio (P "C25") (P "B-1"))
      val () = check "the exception is Overflow itself"
                 ((ignore (M.justRatio (P "C-999") (P "C999")); false) handle Overflow => true | _ => false)
      val () = checkRealTol tol "a just fifth is 701.955 cents" (701.9550009, M.centsOfRatio (3, 2))
      val () = checkRealTol tol "a just major third is 386.3137 cents" (386.3137139, M.centsOfRatio (5, 4))
      val () = checkRealTol tol "the syntonic comma is 21.5063 cents" (21.5062896, M.centsOfRatio (81, 80))
      val () = checkRealTol tol "an octave is 1200 cents" (1200.0, M.centsOfRatio (2, 1))
      val () = checkRealTol tol "a unison is 0 cents" (0.0, M.centsOfRatio (7, 7))
      val () = checkRealTol tol "downward ratios are negative" (~701.9550009, M.centsOfRatio (2, 3))
      val () = check "NaN for ratios that are not positive"
                 (List.all (Real.isNan o M.centsOfRatio) [(0, 1), (1, 0), (~3, 2), (3, ~2), (0, 0)])
      val () = check "centsBetweenExact is exactly 100 per semitone"
                 (Real.== (700.0, M.centsBetweenExact c4 (P "G4"))
                  andalso Real.== (~1200.0, M.centsBetweenExact (P "C5") c4)
                  andalso Real.== (0.0, M.centsBetweenExact (P "B#3") c4))
      val () = check "centsBetweenExact agrees with centsBetween to a millionth of a cent"
                 (List.all (fn a =>
                    List.all (fn m => close 1.0E~6 (M.centsBetween a (M.fromMidi m),
                                                   M.centsBetweenExact a (M.fromMidi m))) (upto (0, 127)))
                    [c4, P "Eb1", P "F#7"])
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* Arguments at the ends of a 32-bit int. Expected values are written out, so
     that a compiler with wider ints has to give the same ones. *)
  fun extremes () =
    let
      val () = section "arguments at the ends of a 32-bit int"
      val big = ref 2147483647
      val small = ref ~2147483648
      fun show f = M.noteName (f ()) handle e => exnName e
      val () = checkStringList "fromMidiInKey"
                 (["E-178956972", "F-178956972", "G178956969", "F#178956969", "Fb-178956972"],
                  List.map show
                    [ fn () => M.fromMidiInKey 0 (!small), fn () => M.fromMidiInKey 0 (!small + 1)
                    , fn () => M.fromMidiInKey 0 (!big), fn () => M.fromMidiInKey 0 (!big - 1)
                    , fn () => M.fromMidiInKey (!small) (!small) ])
      val () = checkStringList "transposeInKey, past the end of int as well"
                 (["G178956974", "F#178956974", "E-178956967", "F-178956967", "B178957052"],
                  List.map show
                    [ fn () => M.transposeInKey 0 c4 (!big), fn () => M.transposeInKey 0 c4 (!big - 1)
                    , fn () => M.transposeInKey 0 c4 (!small), fn () => M.transposeInKey 0 c4 (!small + 1)
                    , fn () => M.transposeInKey 0 (P "E82") (!big) ])
      val () = checkStringList "scaleDegree"
                 (["G-306783375", "A-306783375", "C306783382", "B306783381"],
                  List.map show
                    [ fn () => M.scaleDegree c4 M.Major (!small), fn () => M.scaleDegree c4 M.Major (!small + 1)
                    , fn () => M.scaleDegree c4 M.Major (!big), fn () => M.scaleDegree c4 M.Major (!big - 1) ])
      val () = check "scaleDegree with every scale type"
                 (safely (fn () =>
                    List.all (fn st =>
                      let
                        (* the same degree, a whole number of octaves nearer *)
                        val len = List.length (M.scale c4 st)
                        fun near n = M.pitchClassName (M.scaleDegree c4 st (n mod len))
                        fun far n = M.pitchClassName (M.scaleDegree c4 st n)
                      in
                        near (!big) = far (!big) andalso near (!small) = far (!small)
                      end) M.scaleTypes))
      val () = check "midiToFreq goes to zero and to infinity"
                 (safely (fn () =>
                    Real.== (M.midiToFreq (!small), 0.0) andalso Real.== (M.midiToFreq (!small + 68), 0.0)
                    andalso Real.== (M.midiToFreq (!big), Real.posInf)))
      fun raisesSize n = (ignore (M.scaleRange c4 M.Major n); false) handle Size => true | _ => false
      val () = check "scaleRange raises Size beyond 1000000 octaves"
                 (raisesSize 1000001 andalso raisesSize 306783379 andalso raisesSize (!big))
      val () = checkStringList "scaleRange of a hugely negative count is the root"
                 (["C4"], names (M.scaleRange c4 M.Major (!small)))
      val widest = valOf (M.ivl (M.Augmented 100000, 100000))
      (* how many times the interval can be added before Overflow *)
      fun climb (p, iv, n) =
        if n > 10000 then ~1
        else case (SOME (M.transposeBy p iv) handle Overflow => NONE) of
                 NONE => n
               | SOME q => climb (q, iv, n + 1)
      val () = checkIntList "adding a huge interval over and over overflows at a fixed step"
                 ([1842, 1842], [climb (c4, widest, 0), climb (c4, M.ivlNegate widest, 0)])
      val far = List.map (fn (l, a, oct) => mkp (l, a, oct))
                  [(#"C", ~999, ~999), (#"B", 999, 999), (#"C", 999, ~999), (#"B", ~999, 999)]
      val () = check "the laws of intervals hold at the limits of make"
                 (safely (fn () =>
                    List.all (fn a =>
                      List.all (fn b =>
                        M.eq (M.transposeBy a (M.intervalBetween (a, b)), b)
                        andalso M.ivlSemitones (M.intervalBetween (a, b)) = M.interval (a, b)) far) far))
      val () = check "enharmonics of the highest MIDI numbers"
                 (safely (fn () =>
                    List.exists (fn p => M.eq (p, M.fromMidi (!big))) (M.enharmonics (M.fromMidi (!big)))))
    in
      ()
    end

  fun runAll () =
    ( originalApi ()
    ; originalScalesChords ()
    ; pitchApi ()
    ; intervals ()
    ; respelling ()
    ; chords ()
    ; symbols ()
    ; scales ()
    ; keys ()
    ; frequencies ()
    ; extremes () )
end
