# sml-music

[![CI](https://github.com/sjqtentacles/sml-music/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-music/actions/workflows/ci.yml)

Music theory in pure Standard ML: spelled pitches in scientific pitch
notation, MIDI conversion, equal-tempered and just-intonation frequencies,
intervals, scales, chords (with inversions and identification), and key
signatures.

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
  val scale : pitch -> scaleType -> pitch list

  datatype chordType =
      MajorTriad | MinorTriad | DimTriad | AugTriad
    | Maj7 | Min7 | Dom7 | Dim7 | HalfDim7
  val chord     : pitch -> chordType -> pitch list
  val invert    : pitch list -> int -> pitch list
  val chordName : pitch list -> string option      (* identify, any inversion *)

  val keySignature   : pitch -> int                (* major key: +sharps/-flats *)
  val relativeMinor  : pitch -> pitch
  val relativeMajor  : pitch -> pitch
  val circleOfFifths : pitch -> pitch list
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
```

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

just vs equal (G above C4): equal 392.4383 Hz just, 391.9954 Hz equal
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

## License

MIT. See [LICENSE](LICENSE).
