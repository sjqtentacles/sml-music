(* Tests for sml-music. Reference vectors verified by hand against standard
   music theory: C4 = MIDI 60, A4 = 69, A4 = 440 Hz, C major = C D E F G A B,
   A minor = A B C D E F G, C major triad = C E G, perfect fifth = 7 semitones,
   canonical equal-tempered frequencies (compared with an epsilon). *)

structure Tests =
struct
  open Harness
  structure M = Music

  val eps = 1.0E~4
  fun checkReal name (expected, actual) =
    if Real.abs (expected - actual) < eps then
      check name true
    else
      (check name false;
       print ("       expected ~" ^ Real.toString expected
              ^ " got ~" ^ Real.toString actual ^ "\n"))

  fun names ps = List.map M.noteName ps
  fun classes ps = List.map M.pitchClassName ps
  fun midis ps = List.map M.toMidi ps

  (* unwrap a pitch option, failing loudly if NONE *)
  fun mustParse s =
    case M.parseNote s of
        SOME p => p
      | NONE => raise Fail ("could not parse " ^ s)

  fun runAll () =
    let
      val c4 = mustParse "C4"
      val a4 = mustParse "A4"

      val () = section "parse / name round-trip"
      val () = checkString "C4" ("C4", M.noteName (mustParse "C4"))
      val () = checkString "F#3" ("F#3", M.noteName (mustParse "F#3"))
      val () = checkString "Bb5" ("Bb5", M.noteName (mustParse "Bb5"))
      val () = checkString "C-1 (negative octave)" ("C-1", M.noteName (mustParse "C-1"))
      val () = checkString "Dbb0 (double flat)" ("Dbb0", M.noteName (mustParse "Dbb0"))
      val () = checkBool "parse junk -> NONE" (true, not (isSome (M.parseNote "H4")))
      val () = checkBool "parse empty -> NONE" (true, not (isSome (M.parseNote "")))
      val () = checkBool "parse no octave -> NONE" (true, not (isSome (M.parseNote "C")))
      val () = checkBool "parse trailing junk -> NONE" (true, not (isSome (M.parseNote "C4x")))
      fun parsesToNone s = not (isSome (M.parseNote s)) handle _ => false
      val () = check "parse huge octave -> NONE, not Overflow"
                 (List.all parsesToNone ["C9999999999", "C-9999999999", "C999999999", "C1000"])
      val () = checkString "three-digit octave still parses" ("C-999", M.noteName (mustParse "C-999"))
      val () = checkString "leading zeros still parse" ("C4", M.noteName (mustParse "C0004"))

      val () = section "MIDI conversion"
      val () = checkInt "toMidi C4 = 60" (60, M.toMidi c4)
      val () = checkInt "toMidi A4 = 69" (69, M.toMidi a4)
      val () = checkInt "toMidi C-1 = 0" (0, M.toMidi (mustParse "C-1"))
      val () = checkInt "toMidi G9 = 127" (127, M.toMidi (mustParse "G9"))
      val () = checkString "fromMidi 60 = C4" ("C4", M.noteName (M.fromMidi 60))
      val () = checkString "fromMidi 69 = A4" ("A4", M.noteName (M.fromMidi 69))
      val () = checkString "fromMidi 61 = C#4" ("C#4", M.noteName (M.fromMidi 61))
      val () = checkString "fromMidi 70 = A#4" ("A#4", M.noteName (M.fromMidi 70))
      val () = checkInt "pitchClass A4 = 9" (9, M.pitchClass a4)
      val () = checkInt "pitchClass C4 = 0" (0, M.pitchClass c4)
      val () = check "round-trip 0..127"
                 (List.all (fn m => M.toMidi (M.fromMidi m) = m)
                           (List.tabulate (128, fn i => i)))

      val () = section "frequencies (epsilon)"
      val () = checkReal "A4 = 440.0" (440.0, M.frequency a4)
      val () = checkReal "A5 = 880.0" (880.0, M.frequency (mustParse "A5"))
      val () = checkReal "A3 = 220.0" (220.0, M.frequency (mustParse "A3"))
      val () = checkReal "C4 ~ 261.6256" (261.625565, M.frequency c4)
      val () = checkReal "C5 ~ 523.2511" (523.251131, M.frequency (mustParse "C5"))
      val () = checkReal "freqEqual = frequency" (M.frequency c4, M.freqEqual c4)
      val () = checkReal "just fifth above C4 = 3/2 of C4"
                 (M.freqEqual c4 * 3.0 / 2.0, M.freqJust c4 (mustParse "G4"))
      val () = checkReal "just octave above C4 = 2x"
                 (M.freqEqual c4 * 2.0, M.freqJust c4 (mustParse "C5"))
      val () = checkReal "just unison" (M.freqEqual c4, M.freqJust c4 c4)
      val () = checkReal "cents C4->G4 = 700" (700.0, M.centsBetween c4 (mustParse "G4"))
      val () = checkReal "cents octave = 1200" (1200.0, M.centsBetween c4 (mustParse "C5"))
      val () = checkReal "cents semitone = 100" (100.0, M.centsBetween c4 (mustParse "C#4"))

      val () = section "intervals / transpose"
      val () = checkInt "interval C4->G4 = 7" (7, M.interval (c4, mustParse "G4"))
      val () = checkInt "interval C4->C5 = 12" (12, M.interval (c4, mustParse "C5"))
      val () = checkInt "interval down (G4->C4) = -7" (~7, M.interval (mustParse "G4", c4))
      val () = checkInt "perfectFifth = 7" (7, M.perfectFifth)
      val () = checkInt "minorThird = 3" (3, M.minorThird)
      val () = checkInt "octaveInterval = 12" (12, M.octaveInterval)
      val () = checkString "transpose C4 up 7 = G4" ("G4", M.noteName (M.transpose c4 7))
      val () = checkString "transpose C4 up 12 = C5" ("C5", M.noteName (M.transpose c4 12))
      val () = checkString "transpose C4 down 1 = B3" ("B3", M.noteName (M.transpose c4 (~1)))
      val () = checkString "octaveUp C4 = C5" ("C5", M.noteName (M.octaveUp c4))
      val () = checkString "octaveDown C4 = C3" ("C3", M.noteName (M.octaveDown c4))

      val () = section "scales"
      val () = checkStringList "C major = C D E F G A B"
                 (["C","D","E","F","G","A","B"], classes (M.scale c4 M.Major))
      val () = checkStringList "A minor = A B C D E F G"
                 (["A","B","C","D","E","F","G"], classes (M.scale a4 M.NaturalMinor))
      val () = checkStringList "G major = G A B C D E F#"
                 (["G","A","B","C","D","E","F#"], classes (M.scale (mustParse "G4") M.Major))
      val () = checkStringList "F major = F G A Bb C D E (flat spelling)"
                 (["F","G","A","Bb","C","D","E"], classes (M.scale (mustParse "F4") M.Major))
      val () = checkStringList "D harmonic minor = D E F G A Bb C#"
                 (["D","E","F","G","A","Bb","C#"],
                  classes (M.scale (mustParse "D4") M.HarmonicMinor))
      fun scaleOf s st = names (M.scale (mustParse s) st)
      val () = checkStringList "Bb major pentatonic keeps its root"
                 (["Bb4","C5","D5","F5","G5"], scaleOf "Bb4" M.MajorPentatonic)
      val () = checkStringList "Eb minor pentatonic in flats"
                 (["Eb4","Gb4","Ab4","Bb4","Db5"], scaleOf "Eb4" M.MinorPentatonic)
      val () = checkStringList "C# major pentatonic by letters"
                 (["C#4","D#4","E#4","G#4","A#4"], scaleOf "C#4" M.MajorPentatonic)
      val () = checkStringList "Bb whole tone in flats"
                 (["Bb4","C5","D5","E5","Gb5","Ab5"], scaleOf "Bb4" M.WholeTone)
      val () = checkStringList "Cb chromatic keeps its root"
                 (["Cb4","C4","Db4","D4","Eb4","E4","F4","Gb4","G4","Ab4","A4","Bb4"],
                  scaleOf "Cb4" M.Chromatic)
      val () = checkStringList "E# chromatic keeps its root"
                 (["E#4","F#4","G4","G#4","A4","A#4","B4","C5","C#5","D5","D#5","E5"],
                  scaleOf "E#4" M.Chromatic)
      val () = check "every scale starts on the given root, with unchanged pitches"
                 (List.all (fn r =>
                    List.all (fn (st, offs) =>
                      let val s = M.scale (mustParse r) st
                      in M.noteName (List.hd s) = r
                         andalso midis s = List.map (fn n => M.toMidi (mustParse r) + n) offs
                      end)
                      [ (M.MajorPentatonic, [0,2,4,7,9]), (M.MinorPentatonic, [0,3,5,7,10])
                      , (M.WholeTone, [0,2,4,6,8,10])
                      , (M.Chromatic, List.tabulate (12, fn i => i)) ])
                    ["C4","Bb3","B#3","Fb4","Dbb0","F##2","Cb-1"])
      val () = checkStringList "C dorian = C D Eb F G A Bb"
                 (["C","D","Eb","F","G","A","Bb"], classes (M.scale c4 M.Dorian))
      val () = checkStringList "C major pentatonic = C D E G A"
                 (["C","D","E","G","A"], classes (M.scale c4 M.MajorPentatonic))
      val () = checkStringList "A minor pentatonic = A C D E G"
                 (["A","C","D","E","G"], classes (M.scale a4 M.MinorPentatonic))
      val () = checkStringList "C whole tone = C D E F# G# A#"
                 (["C","D","E","F#","G#","A#"], classes (M.scale c4 M.WholeTone))
      val () = checkInt "chromatic has 12 notes" (12, List.length (M.scale c4 M.Chromatic))
      val () = checkIntList "C major midis"
                 ([60,62,64,65,67,69,71], midis (M.scale c4 M.Major))

      val () = section "chords"
      val () = checkStringList "C major triad = C E G"
                 (["C","E","G"], classes (M.chord c4 M.MajorTriad))
      val () = checkStringList "C minor triad = C Eb G"
                 (["C","Eb","G"], classes (M.chord c4 M.MinorTriad))
      val () = checkStringList "C dim triad = C Eb Gb"
                 (["C","Eb","Gb"], classes (M.chord c4 M.DimTriad))
      val () = checkStringList "C aug triad = C E G#"
                 (["C","E","G#"], classes (M.chord c4 M.AugTriad))
      val () = checkStringList "C maj7 = C E G B"
                 (["C","E","G","B"], classes (M.chord c4 M.Maj7))
      val () = checkStringList "C dom7 = C E G Bb"
                 (["C","E","G","Bb"], classes (M.chord c4 M.Dom7))
      val () = checkStringList "C min7 = C Eb G Bb"
                 (["C","Eb","G","Bb"], classes (M.chord c4 M.Min7))
      val () = checkStringList "C dim7 = C Eb Gb Bbb"
                 (["C","Eb","Gb","Bbb"], classes (M.chord c4 M.Dim7))
      val () = checkStringList "A major triad = A C# E"
                 (["A","C#","E"], classes (M.chord a4 M.MajorTriad))
      val () = checkStringList "C major triad midis (root pos)"
                 (["C4","E4","G4"], names (M.chord c4 M.MajorTriad))
      val () = checkStringList "first inversion C major = E G C"
                 (["E4","G4","C5"], names (M.invert (M.chord c4 M.MajorTriad) 1))
      val () = checkStringList "second inversion C major = G C E"
                 (["G4","C5","E5"], names (M.invert (M.chord c4 M.MajorTriad) 2))

      val () = section "chord identification"
      val () = checkString "identify C major" ("C major",
                 valOf (M.chordName (M.chord c4 M.MajorTriad)))
      val () = checkString "identify A minor" ("A minor",
                 valOf (M.chordName (M.chord a4 M.MinorTriad)))
      val () = checkString "identify G dominant7" ("G dominant7",
                 valOf (M.chordName (M.chord (mustParse "G4") M.Dom7)))
      val () = checkString "identify inverted C major" ("C major",
                 valOf (M.chordName (M.invert (M.chord c4 M.MajorTriad) 1)))
      val () = checkBool "unknown cluster -> NONE"
                 (true, not (isSome (M.chordName [c4, mustParse "C#4", mustParse "D4"])))

      val () = section "keys"
      val () = checkInt "C major sig = 0" (0, M.keySignature c4)
      val () = checkInt "G major sig = +1" (1, M.keySignature (mustParse "G4"))
      val () = checkInt "D major sig = +2" (2, M.keySignature (mustParse "D4"))
      val () = checkInt "F major sig = -1" (~1, M.keySignature (mustParse "F4"))
      val () = checkInt "Bb major sig = -2" (~2, M.keySignature (mustParse "Bb4"))
      val () = checkInt "B major sig = +5" (5, M.keySignature (mustParse "B4"))
      val () = checkString "relative minor of C major = A" ("A",
                 M.pitchClassName (M.relativeMinor c4))
      val () = checkString "relative major of A minor = C" ("C",
                 M.pitchClassName (M.relativeMajor a4))
      val () = checkStringList "relative minors are a third below by letter"
                 (["Bb3","A3","D#4","Ab3"],
                  names (List.map (M.relativeMinor o mustParse) ["Db4","C4","F#4","Cb4"]))
      val () = checkStringList "relative majors are a third above by letter"
                 (["Eb4","E4","Db5","D4"],
                  names (List.map (M.relativeMajor o mustParse) ["C4","C#4","Bb4","B3"]))
      val () = checkInt "C minor has the signature of Eb major" (~3,
                 M.keySignature (M.relativeMajor c4))
      val () = checkInt "circle of fifths has 12" (12, List.length (M.circleOfFifths c4))
      val () = checkIntList "circle of fifths pitch classes"
                 ([0,7,2,9,4,11,6,1,8,3,10,5],
                  List.map M.pitchClass (M.circleOfFifths c4))
      fun circle s = M.circleOfFifths (mustParse s)
      val () = checkStringList "circle from C is spelled by key"
                 (["C","G","D","A","E","B","F#","Db","Ab","Eb","Bb","F"], classes (circle "C4"))
      val () = checkStringList "circle from Bb keeps its root"
                 (["Bb","F","C","G","D","A","E","B","F#","Db","Ab","Eb"], classes (circle "Bb4"))
      val () = checkStringList "circle from Cb"
                 (["Cb","Gb","Db","Ab","Eb","Bb","F","C","G","D","A","E"], classes (circle "Cb4"))
      val () = checkStringList "circle from C#"
                 (["C#","Ab","Eb","Bb","F","C","G","D","A","E","B","F#"], classes (circle "C#4"))
      val () = check "circle rises by 7 semitones from the root"
                 (List.all (fn r => midis (circle r)
                              = List.tabulate (12, fn i => M.toMidi (mustParse r) + 7 * i))
                           ["C4","Bb4","Cb4","B#3","Gb2","Dbb0","G##5"])
      val () = checkIntList "circle signatures climb by one, then wrap"
                 ([0,1,2,3,4,5,6,~5,~4,~3,~2,~1], List.map M.keySignature (circle "C4"))
      val () = ExtTests.runAll ()
    in
      Harness.run ()
    end

  val run = runAll
end
