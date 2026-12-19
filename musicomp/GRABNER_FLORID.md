# Grabner: mixed-values counterpoint and florid figures

Working notes from the supplied `florid1.png`–`florid7.png` scans. These notes
separate the mixed-values exercise against a whole-note line from the later
section on freer writing and moving voices. The page scans are sideways as
stored; rotate them 90 degrees clockwise. Page numbers below refer to the printed pages. The explanatory prose
was read with German OCR. Except for the tie-duration examples below, the
notation has not yet been transcribed note by note, so exact pitches, durations,
voices, and example numbers should be checked against the scans before becoming
regression fixtures. These notes are an implementation guide, not a claim to
reproduce every Grabner rule.

## Mixed values against a whole-note line

- **Breaks in syncopation.** The passage preceding the mixed-values assignment
  permits interrupting syncopations with ordinary half notes to avoid monotony
  or complications in the line. Grabner points to measure 9 of example 35 as
  avoiding a monotonous descent of syncopations toward the ending.
  ([florid1.png](florid1.png), printed p. 22.)
  The referenced example 35 itself has not been located in these seven scans;
  the written reference alone is insufficient to transcribe its ninth measure.
- **Combine earlier material.** The mixed-values assignment brings together
  possibilities from exercises 3–7 in a freely invented two-voice setting.
  The scan is not a complete restatement of those earlier exercises; consult
  their pages before declaring a comprehensive rule set.
  ([florid1.png](florid1.png), pp. 22–23 in [florid2.png](florid2.png).)
- **Use syncopation substantially, without making it continuous.** Grabner
  recommends ample syncopation to displace accents and avoid symmetrical
  accent patterns. This is a musical preference, not a numerical minimum.
  ([florid2.png](florid2.png), printed p. 23.)
- **Duration at a tie.** The text says the value of the note tied over should
  be no greater than that of the preceding note. The user's reading of the
  three illustrations is: eighth tied to half, rejected ("nicht"); half tied
  to quarter, permitted ("sondern"); quarter tied to quarter, permitted
  ("oder"). These compare the written fragments on either side of the tie,
  not the total sounding duration. ([florid2.png](florid2.png), p. 23.) The
  `grabner_tie_duration/2` and `tests/grabner_florid_tests.pl` cover the
  examples. `fifth_species/4` now checks every tie against this rule; the
  existing diminution generators do not use it. The current fifth-species
  skeleton produces half-to-half and half-to-quarter ties, so its existing
  tie patterns already satisfied this rule.
- **Eighth notes.** They may enliven the rhythm in limited quantity; Grabner
  recommends at most two in succession. This is phrased as a preference, not
  an absolute ban. He refers back to §4(b) for rhythmic distribution, so
  eighth-note placement needs to be reconciled with that earlier section and
  its notation. ([florid2.png](florid2.png), p. 23.)

## Later section: moving voices and occasional liberties

Section 7 starts with rules for two lines that both have rhythmic subdivisions.
These are relevant to a future moving-cantus or additional-voice feature, not
all automatically applicable to the current fixed whole-note cantus.

- Apply the earlier equal-note rules to half against half, quarter against
  quarter, and eighth against eighth; apply the earlier two-against-one rules
  to quarters against halves and eighths against quarters. Likewise, quarter
  syncopations against halves and eighth syncopations against quarters follow
  the earlier half-syncopation-against-whole-note rules.
  ([florid3.png](florid3.png), printed p. 24.)
- The discussion then permits **exceptional** freedoms when justified by the
  natural direction of the lines. These include particular freer dissonance
  entries and resolutions, including a descending passing dissonance on the
  third part of the measure under the stated rhythmic conditions, dissonant
  preparation of a syncopation, ornamented suspension resolution, and a
  suspension resolution while the other voice also moves.
  ([florid4.png](florid4.png), printed p. 25; [florid5.png](florid5.png),
  printed p. 26.) These should not be switched on indiscriminately as standard
  dissonance rules for the current generator.
- The text says a dissonant neighbor, previously allowed only in eighths, may
  occasionally be used in quarters; it prefers the lower neighbor. It also
  notes varied uses of the *nota cambiata* in older music.
  ([florid5.png](florid5.png), p. 26.) Most figures and their contexts still
  need musical transcription.
  The user corrected and completed the first figure in example 50: the lower
  counterpoint is A–G–E–F in quarter notes, continuing to G in the following
  measure; the upper whole-note cantus moves from C to B. The opening is a
  third, so one matching register is A4–G4–E4–F4–G4 beneath C5–B4. The G
  against C forms a dissonant fourth; E and F against C and the following G
  against B are consonant. The user further described the third-measure
  figure as quarter rest–G–C–B, followed by G–A–B–C from the first G's
  register; all the counterpoint notes are quarters. The lower cantus moves
  from C to E in whole notes, and the first G is a fifth above C. The
  implementation supports this complete figure and its transpositions.
  For the measure-5 figure, the user described the lower counterpoint as
  quarter G, quarter F, half D, then whole C. The upper cantus is a dotted-half
  B, the same B reattacked as a quarter, then whole C. The opening interval is
  a third. `grabner_examples:grabner_50_cadence/2` records this transcription
  in a convenient register. `write_event_counterpoint_xml/4` can export it
  with the reattack intact. This is a score example, not yet a figure
  generated by `fifth_species/4`, which still takes a whole-note cantus. The
  newer `fifth_species_rhythmic/4` accepts the B reattack as input but does
  not yet generate this particular cadence figure.
  The first figure is tested and implemented as a narrow descending cambiata
  spanning an untied measure and the next newly attacked downbeat; additional
  variants beyond these two remain unimplemented.
- Other occasional freedoms include freer approaches to a unison ending,
  endings on a third, and more than two successive eighth notes. Grabner warns
  that such liberties are exceptions, not general permission to abandon the
  rules. ([florid6.png](florid6.png), printed p. 27.) In particular, a final
  third should not silently replace the current fifth-species cadence rule.
- A following exercise adds another moving counterpoint. It recommends
  complementary rhythms and attending to the separate placement of the voices'
  high points. ([florid6.png](florid6.png), p. 27;
  [florid7.png](florid7.png), start of p. 28.) The imitation exercises that
  follow are a further topic, not part of the immediate fifth-species scope.

## Comparison with Musicomp

`fifth_species/4` currently starts from a fourth-species-style skeleton, with
optional half-note breaks, an attacked opening, and an untied cadence.
Quarter-note figures include a consonant ornament after a tie, stepwise
passing notes on the second quarter or third beat of an untied measure, a
consonant quarter-note neighbor and return, and the narrow cambiata described
above. Dissonant quarter-note neighbors
are not enabled. An
eighth-note pair may form a stepwise neighbor and return or two passing notes,
limited to one such pair per line as a conservative program choice. It does not generate free
mixtures of species or the other freer §7 dissonance figures. It
therefore represents only a subset of the mixed-values exercise. See the
fifth-species sections of README.md and DEVELOPMENT.md for its exact current
scope and output limitations.

## Candidate checks and examples

The following are **test-design targets**, not yet transcriptions of the
engraved examples:

1. In a valid mixed line, a syncopated passage can break into ordinary half
   notes and later resume. Compare the musical effect with example 35, measure 9.
2. Support mixed whole, half, and quarter durations while validating the
   duration of each measure, ties, voice leading, and the cadence.
3. Preserve syncopation as a preference; do not reject a line solely because it
   has fewer than an arbitrary number of ties.
4. The p. 23 permitted and rejected tie-duration patterns have isolated tests,
   and fifth-species measures are checked for matching ties and durations.
   Add complete, transcribed score examples when their pitches and barlines
   have been verified.
5. After checking §4(b), test permitted eighth-note placement and distinguish
   a preference for two or fewer consecutive eighths from any optional
   stricter profile.
6. Transcribe the score examples for passing dissonance, suspension entry and
   ornamented resolution as separate accepted cases, along with nearby invalid
   variants. Record which examples require both voices to move.
7. Keep a separate set of exceptional-profile examples for quarter-note
   dissonant neighbors, other *cambiata* variants, freer endings, and longer eighth runs;
   derive precise conditions from notation and prior chapters before enabling
   any of them.

Open decisions include the exact rhythmic grid and allowed measure patterns,
how the tie-duration rule interacts with other rhythm rules, which optional §7 freedoms belong in the first
profile, and how to represent cadences, spelling, and moving voices. Musical
review of the transcriptions and exported scores is necessary before treating
these notes as a complete rule specification.
