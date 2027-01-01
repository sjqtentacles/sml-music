# sml-music

[![CI](https://github.com/sjqtentacles/sml-music/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-music/actions/workflows/ci.yml)

Music theory in pure Standard ML: spelled pitches in scientific pitch
notation, MIDI conversion, equal-tempered and just-intonation frequencies,
intervals (by semitone count and by quality and number), enharmonic
respelling, 25 scale types, 30 chord types with inversions, identification
and chord symbols, and major and minor keys with their diatonic chords.

No dependencies, no FFI, no threads, no clock, no randomness: the same inputs
always produce the same outputs under **MLton** and **Poly/ML**. Real-valued
results (frequencies, cents) use 12-TET equal temperament with A4 = 440 Hz and
are compared with an epsilon, never `=`.

A `pitch` is a *spelled* note — a letter (`C`..`B`), a signed accidental
(positive sharps, negative flats, so `+2` is a double-sharp) and an octave —
so `Bb5` stays `Bb5` rather than collapsing to `A#5`. Middle C is `C4` =
MIDI 60 and A4 = MIDI 69. Diatonic scales and chords are spelled with
consecutive letters, so F major contains `Bb` (not `A#`) and a C diminished
7th is `C Eb Gb Bbb`.

## API

```sml
structure Music : sig
  type pitch

  val parseNote      : string -> pitch option   (* "C4", "F#3", "Bb5", "C-1" *)
  val noteName       : pitch -> string           (* round-trips parseNote *)
  val pitchClassName : pitch -> string           (* name without octave *)
  val toMidi         : pitch -> int               (* C4 = 60, A4 = 69 *)
  val fromMidi       : int -> pitch
  val pitchClass     : pitch -> int               (* 0..11, C = 0 *)
  val octave         : pitch -> int

  val frequency    : pitch -> real                (* = freqEqual, A4 = 440 *)
  val freqEqual    : pitch -> real
  val freqJust     : pitch -> pitch -> real        (* freqJust tonic p, 5-limit *)
  val centsBetween : pitch -> pitch -> real

  val interval   : pitch * pitch -> int            (* signed semitones *)
  val transpose  : pitch -> int -> pitch
  val octaveUp   : pitch -> pitch
  val octaveDown : pitch -> pitch
  (* unison, minorSecond, ... perfectFifth = 7, ... octaveInterval = 12 : int *)

  datatype scaleType =
      Major | NaturalMinor | HarmonicMinor | MelodicMinor
    | Ionian | Dorian | Phrygian | Lydian | Mixolydian | Aeolian | Locrian
    | MajorPentatonic | MinorPentatonic | Chromatic | WholeTone
    | Blues | HarmonicMajor | Altered | LydianDominant | PhrygianDominant
    | HungarianMinor | DiminishedWholeHalf | DiminishedHalfWhole
    | BebopDominant | BebopMajor
  val scale : pitch -> scaleType -> pitch list

  datatype chordType =
      MajorTriad | MinorTriad | DimTriad | AugTriad
    | Maj7 | Min7 | Dom7 | Dim7 | HalfDim7
    | Sus2 | Sus4 | Maj6 | Min6 | MinMaj7 | Aug7 | AugMaj7
    | Dom9 | Maj9 | Min9 | Dom11 | Min11 | Dom13 | Maj13
    | Add9 | SixNine | Dom7b5 | Dom7b9 | Dom7Sharp9 | Dom7Sharp11 | Power
  val chord     : pitch -> chordType -> pitch list
  val invert    : pitch list -> int -> pitch list
  val chordName : pitch list -> string option      (* first nine types, any inversion *)

  val keySignature   : pitch -> int                (* major key: +sharps/-flats *)
  val relativeMinor  : pitch -> pitch
  val relativeMajor  : pitch -> pitch
  val circleOfFifths : pitch -> pitch list

  (* ---- pitches without strings ---- *)
  val make       : { letter : char, accidental : int, octave : int } -> pitch option
  val letter     : pitch -> char
  val accidental : pitch -> int
  val eq         : pitch * pitch -> bool            (* same spelling *)
  val enharmonic : pitch * pitch -> bool            (* same MIDI number *)
  val compare    : pitch * pitch -> order           (* MIDI number, then letter position *)
  val inMidiRange : pitch -> bool
  val toMidiOpt   : pitch -> int option             (* NONE outside 0..127 *)

  (* ---- spelled intervals ---- *)
  datatype quality = Perfect | Maj | Min | Augmented of int | Diminished of int
  eqtype ivl
  val ivl             : quality * int -> ivl option (* (Min, 3), (Perfect, ~5), (Maj, 9) *)
  val ivlQuality      : ivl -> quality
  val ivlNumber       : ivl -> int                  (* signed, never 0 *)
  val ivlSemitones    : ivl -> int
  val ivlNegate       : ivl -> ivl
  val intervalBetween : pitch * pitch -> ivl        (* C4, Fb4 -> d4 *)
  val transposeBy     : pitch -> ivl -> pitch       (* letter-correct *)
  val ivlSimple       : ivl -> ivl                  (* M9 -> M2 *)
  val ivlInvert       : ivl -> ivl                  (* M3 -> m6 *)
  val ivlToString     : ivl -> string               (* "m3", "A4", "d5", "-M2", "M9" *)
  val ivlFromString   : string -> ivl option

  (* ---- enharmonic respelling ---- *)
  val fromMidiFlat   : int -> pitch
  val respellSharp   : pitch -> pitch
  val respellFlat    : pitch -> pitch
  val simplify       : pitch -> pitch               (* Dbb4 -> C4, B#3 -> C4 *)
  val enharmonics    : pitch -> pitch list          (* up to double accidentals *)
  val fromMidiInKey  : int -> int -> pitch          (* signature, MIDI number *)
  val transposeInKey : int -> pitch -> int -> pitch

  (* ---- chord identification and symbols ---- *)
  val chordTypes      : chordType list
  val chordTypeName   : chordType -> string
  val identify        : pitch list -> { root : pitch, kind : chordType, inversion : int } option
  val identifyAll     : pitch list -> { root : pitch, kind : chordType, inversion : int } list
  val chordFromSymbol : int -> string -> pitch list option  (* octave, "F#m7b5", "C/E" *)
  val chordSymbol     : pitch list -> string option
  val parsePitchClass : string -> (char * int) option

  (* ---- scale queries ---- *)
  val scaleTypes    : scaleType list
  val scaleTypeName : scaleType -> string
  val scaleDegree   : pitch -> scaleType -> int -> pitch       (* 1-based, any int *)
  val scaleRange    : pitch -> scaleType -> int -> pitch list  (* n octaves + top tonic *)
  val scaleContains : pitch -> scaleType -> pitch -> bool      (* by pitch class *)
  val identifyScale : pitch list -> (pitch * scaleType) list
  val scaleTriads   : pitch -> scaleType -> pitch list list
  val scaleSevenths : pitch -> scaleType -> pitch list list

  (* ---- major and minor keys ---- *)
  datatype mode = MajorKey | MinorKey
  val keySignatureOf   : pitch * mode -> int
  val keyFromSignature : int -> mode -> pitch option           (* -7..7 *)
  val keyAccidentals   : int -> string list                    (* 2 -> ["F#", "C#"] *)
  val parallelKey      : pitch * mode -> pitch * mode
  val relativeKey      : pitch * mode -> pitch * mode
  val keyScale         : pitch * mode -> pitch list
  val diatonicTriads   : pitch * mode -> pitch list list
  val diatonicSevenths : pitch * mode -> pitch list list
  val degreeOf         : pitch * mode -> pitch -> int option

  (* ---- frequency tools ---- *)
  val freqEqualAt       : real -> pitch -> real                (* A4 reference first *)
  val midiToFreq        : int -> real
  val fromFrequency     : real -> (pitch * real) option        (* nearest pitch, cents off *)
  val fromFrequencyAt   : real -> real -> (pitch * real) option
  val justRatio         : pitch -> pitch -> int * int          (* tonic, pitch *)
  val centsOfRatio      : int * int -> real
  val centsBetweenExact : pitch -> pitch -> real
end
```

## Example

```sml
val c4 = valOf (Music.parseNote "C4")
val 60   = Music.toMidi c4
val true = Real.abs (Music.frequency c4 - 261.6256) < 1.0E~3
val "G4" = Music.noteName (Music.transpose c4 Music.perfectFifth)

(* C D E F G A B *)
val cmaj = Music.scale c4 Music.Major
(* C E G ; identify back as "C major" *)
val triad = Music.chord c4 Music.MajorTriad
val SOME "C major" = Music.chordName triad
val 0 = Music.keySignature c4                     (* C major: no accidentals *)

(* intervals with a quality and a number keep the spelling right *)
val db4 = valOf (Music.make { letter = #"D", accidental = ~1, octave = 4 })
val m3 = valOf (Music.ivlFromString "m3")
val "Fb4" = Music.noteName (Music.transposeBy db4 m3)      (* transpose gives E4 *)
val "d4" = Music.ivlToString (Music.intervalBetween (c4, valOf (Music.parseNote "Fb4")))

(* chord symbols in, chord symbols out *)
val SOME notes = Music.chordFromSymbol 4 "F#m7b5"           (* F#4 A4 C5 E5 *)
val SOME "F#m7b5" = Music.chordSymbol notes
val SOME { kind = Music.Maj6, inversion = 0, ... } =
  Music.identify (List.mapPartial Music.parseNote ["C4", "E4", "G4", "A4"])

(* keys *)
val ~3 = Music.keySignatureOf (c4, Music.MinorKey)
val ["Bb", "Eb", "Ab"] = Music.keyAccidentals ~3
val SOME 5 = Music.degreeOf (c4, Music.MajorKey) (valOf (Music.parseNote "G2"))

(* the nearest pitch to a frequency, and how far off it is *)
val SOME (a4, cents) = Music.fromFrequency 450.0            (* A4, about +38.9 cents *)
```

### Notes on behaviour

- `transpose` always answers in sharps and forgets the input spelling (even
  for 0 semitones). `transposeBy` moves by a spelled interval and
  `transposeInKey` spells for a key signature.
- `chordName` knows the first nine chord types and names the chord after the
  first listed note that fits as a root, so a diminished seventh or an
  augmented triad is named after its first note. `identify` knows all 30
  types, takes the lowest note as the bass, and reports the inversion;
  `identifyAll` lists every reading (C E G A is C6 and also Am7).
- The bass of a slash chord symbol is always the lowest note. A root, third,
  fifth, sixth or seventh in the bass inverts the chord (`C/E` is E4 G4 C5); a
  ninth, eleventh or thirteenth, or a note outside the chord, goes below the
  root (`C9/D` is D3 C4 E4 G4 Bb4). The bass keeps the spelling it is
  written with (`C/Fb` is Fb4 G4 C5). `chordSymbol` sees only
  the notes: where they have two names it prints the first reading, so
  `Cm7/Eb` comes back as `Eb6` and `C/D` as `Cadd9/D`.
- `Dom13` and `Maj13` leave the eleventh out; `Dom11` and `Min11` keep the
  third. `Aug7` is the chord usually written `7#5`.
- Spelling conventions: `BebopMajor` spells its added note as a lowered sixth
  (Ab in C, not G#), and `fromMidiInKey` spells the five notes outside the key
  as lowered 3rd and 7th and raised 1st, 4th and 5th (in C: Eb Bb C# F# G#).
- `MelodicMinor` is the ascending form. A minor key's diatonic chords come
  from the natural minor scale; use `scaleTriads tonic HarmonicMinor` for the
  harmonic form.
- `invert` takes its count modulo the number of notes, so inverting a triad
  three times over gives the root position, not the chord an octave up.
- `keySignature` gives values beyond 7 for theoretical keys (G# major is 8).
- `parseNote` and `make` accept octaves from -999 to 999; functions that
  return an `option` return `NONE` on bad input and raise nothing. `make`,
  `chordFromSymbol` and `parsePitchClass` limit accidentals to -999..999 too.
- The functions after `circleOfFifths` take any 32-bit int and give the same
  answer under both compilers. Three of them raise: `justRatio` raises
  `Overflow` for pitches more than 24 octaves apart, `transposeBy` raises
  `Overflow` for a result more than 500,000,000 semitones or letters away, and
  `scaleRange` raises `Size` for more than 1,000,000 octaves. Older functions
  such as `toMidi` and `transpose` still overflow at the ends of MLton's
  32-bit int.
- Frequencies and cents are reals: compare them with a tolerance. Values that
  come straight out of `Math.pow` and `Math.ln` can differ in the last bit
  between platforms; `centsBetweenExact` involves neither.

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Pitches and MIDI:
  C4  MIDI 60  261.6256 Hz
  A4  MIDI 69  440.0000 Hz
  A5  MIDI 81  880.0000 Hz
  F#3  MIDI 54  184.9972 Hz
  Bb5  MIDI 82  932.3275 Hz

Intervals from C4:
  +7 semis (perfect fifth) -> G4
  +12 semis (octave) -> C5

Scales:
  C major          C D E F G A B
  A natural minor  A B C D E F G
  F major          F G A Bb C D E
  C dorian         C D Eb F G A Bb
  C major pent.    C D E G A

Chords (root position):
  C major triad    C E G
  C dom7           C E G Bb
  C dim7           C Eb Gb Bbb
  1st inversion    E4 G4 C5
  identify [E4,G4,C5] -> C major

Keys / circle of fifths:
  C4 major: 0
  G4 major: +1 sharps
  D4 major: +2 sharps
  F4 major: 1 flats
  Bb4 major: 2 flats
  circle of fifths from C: C G D A E B F# Db Ab Eb Bb F

just vs equal (G above C4): 392.4383 Hz just, 391.9954 Hz equal

Spelled intervals:
  C4 to E4: M3 (4 semitones), inverts to m6
  C4 to Fb4: d4 (4 semitones), inverts to A5
  F4 to B4: A4 (6 semitones), inverts to d5
  B3 to F4: d5 (6 semitones), inverts to A4
  E4 to C4: -M3 (-4 semitones), inverts to -m6
  C4 to D5: M9 (14 semitones), inverts to m7
  Db4 up a minor third: Fb4   (transpose by 3 semitones: E4)
  C4 up A4 / d5: F#4 / Gb4

Respelling:
  enharmonics of C#4: B##3 C#4 Db4
  simplify Dbb4, B#3, F##4: C4 C4 G4
  C#4 and Db4: same spelling false, same key on the piano true
  chromatic run in Eb major: Eb E F Gb G Ab A Bb B C Db D

Chord symbols:
  Cmaj7  ->  C4 E4 G4 B4  ->  Cmaj7
  F#m7b5  ->  F#4 A4 C5 E5  ->  F#m7b5
  Bb13  ->  Bb4 D5 F5 Ab5 C6 G6  ->  Bb13
  Eb7b9  ->  Eb4 G4 Bb4 Db5 Fb5  ->  Eb7b9
  Asus4  ->  A4 D5 E5  ->  Asus4
  D69  ->  D4 F#4 A4 B4 E5  ->  D69
  C/E  ->  E4 G4 C5  ->  C/E
  C/F#  ->  F#3 C4 E4 G4  ->  C/F#
  C9/D  ->  D3 C4 E4 G4 Bb4  ->  C9/D
  G7#9  ->  G4 B4 D5 F5 A#5  ->  G7#9
  Cmaj7x  ->  not a chord symbol
  readings of C E G A:
    C major6, inversion 0
    A minor7, inversion 1

More scales:
  A blues: A C D Eb E G
  C altered: C Db Eb Fb Gb Ab Bb
  E phrygian dominant: E F G# A B C D
  C diminished half-whole: C Db Eb E F# G A Bb
  Bb bebop dominant: Bb C D Eb F G Ab A
  C major, degrees 1 5 8 10: C4 G4 C5 E5
  C D Eb F G A B is: C melodic minor, F lydian dominant, B altered

Keys:
  -3: Eb major / C minor  [Bb Eb Ab]
  -1: F major / D minor  [Bb]
  0: C major / A minor  []
  2: D major / B minor  [F# C#]
  5: B major / G# minor  [F# C# G# D# A#]
  triads of Eb major: Eb Fm Gm Ab Bb Cm Ddim
  sevenths of A harmonic minor: Ammaj7 Bm7b5 Cmaj7#5 Dm7 E7 Fmaj7 G#dim7

Frequencies:
  440.00 Hz is A4 + 0.00 cents
  450.00 Hz is A4 + 38.91 cents
  261.63 Hz is C4 + 0.03 cents
  1000.00 Hz is B5 + 21.31 cents
  0.00 Hz is not a pitch
  A4 tuned to 432: C5 = 513.7375 Hz
  just ratio C4 to E5: 5/2 = 1586.31 cents (equal: 1600.00)
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-music
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-music/music.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-music/
  music.sig    MUSIC signature
  music.sml    Music implementation
  sources.mlb  ordered source list
  music.mlb    public basis
examples/
  demo.sml     pitches / scales / chords / keys walkthrough
test/
  harness.sml  shared assertion harness
  test.sml     reference-vector suite (100 checks)
  test_ext.sml fuller coverage and the newer API (369 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

100 deterministic checks against standard music-theory reference vectors:
`parseNote`/`noteName` round-trips (including double-flats and negative
octaves), MIDI conversion (`C4 = 60`, `A4 = 69`, full `0..127` round-trip),
equal-tempered frequencies (`A4 = 440`, `A5 = 880`, `C4 ≈ 261.6256`,
epsilon-compared) plus just-intonation ratios and cents, intervals and
transposition (perfect fifth = 7 semitones, `C4 + 7 = G4`), diatonic/modal/
pentatonic/whole-tone/chromatic scales with correct enharmonic spelling
(`C major = C D E F G A B`, `A minor = A B C D E F G`, `F major` with `Bb`),
chords and inversions (`C major triad = C E G`, `C dim7 = C Eb Gb Bbb`),
chord identification, and key signatures / circle of fifths. Run
`make all-tests` to verify identical output under both compilers.

A further 369 checks in `test/test_ext.sml` cover the rest of the original
API (all 15 major key signatures, every scale type from a flat and a sharp
root, `chordName` over every root and inversion) and everything listed after
`circleOfFifths` above: laws over all 11,025 pairs of 105 spelled pitches
(`transposeBy a (intervalBetween (a, b)) = b` and others), every chord type
on 21 roots through `chord`, `identify`, `chordFromSymbol` and `chordSymbol`,
with every chord tone and every foreign note as the slash bass,
all 30 key signatures, frequency round trips, inputs of more than 100,000
notes or characters, and out-of-range arguments that must give `NONE` rather
than an exception, and ints at both ends of the 32-bit range.

## License

MIT. See [LICENSE](LICENSE).
