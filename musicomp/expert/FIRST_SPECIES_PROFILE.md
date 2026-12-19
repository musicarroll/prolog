# Existing first-species profile: semantics and boundaries

Status: documented implementation profile for the expert-system experiment;
not a claim that these are universal counterpoint rules. This describes the
current `first_species/3–4` behavior in a normal search context and the
`existing_first_species` expert profile. See `counterpoint.pl`, `musicomp.pl`,
and the tests for executable definitions. Different historical or instructional
styles may choose different rules; no additional authority is implied here.

## Inputs and representation

- The input consists of a scale, a cantus of at least three notes, and the
  counterpoint position `above` or `below`. Each generated counterpoint has
  one note per cantus note. Available scales are `major`, `minor` (natural
  minor), `harmonic_minor`, and `melodic_minor`.
- Notes use `[Name, Accidental, Octave]` and must lie within the existing
  A0–C8 piano range. The engine's `note_value/2` uses `12*Octave` plus the
  pitch-class offset (so its C4 value is 48, not a MIDI note number).
- Pitch comparisons below use sounding semitone values. Generator-created
  counterpoint uses canonical pitch-class spellings. The analyzer accepts
  valid enharmonic spellings and compares their sounding values; a supplied
  enharmonic spelling therefore need not unify with the generator's canonical
  output even when it has the same pitch.
- The cantus begins and ends at the same **sounding pitch**, and its
  penultimate pitch is one or two semitones from its final pitch. Cantus notes
  must be in the selected scale. For natural `minor`, the raised seventh is
  also allowed in the penultimate measure, in either voice. For
  `melodic_minor`, the existing direction-of-approach rule applies separately
  to each voice; see the main README for its turning-note and repetition
  behavior. Scale membership and direction are distinct checks.
- These cantus preconditions are not a complete validation of cantus melody:
  the species generator does not apply all isometric phrase rules to it.

## Vertical intervals and position

Distances are absolute sounding semitones. At the opening the normal allowed
distances are 0, 7, and 12, for either position. At the final they are 0, 7,
and 12 above, and 0 or 12 below. Thus a final upper fifth is supported, while
a final lower fifth is not. Opening and final candidates must also satisfy the
scale and other applicable rules.

At interior measures, the candidate distance list is 3, 4, 7, 8, 9, 12, 15,
16, and 19. A separate `Distance =< 16` condition means 19 is never admitted
by `species_candidate/6`; the effective set is 3, 4, 7, 8, 9, 12, 15, and 16.
Interior unisons are therefore prohibited. The counterpoint must remain on
the requested side of the cantus; unison is only a candidate at the opening
or final. The separate measure-span check limits the two voices to 16
semitones. The analyzer reports consonance, boundary intervals, crossing,
unison, and spacing separately, so an invalid interval can generate more than
one finding.

A cantus note one semitone below the tonic may not be doubled by the
counterpoint at a unison or octave. The check is by sounding pitch class,
including in minor; it is not conditional on the nominal scale spelling.

The internal `musicomp_forced_opening` search state can override the opening
candidate distance. It is an implementation mechanism, not a user-facing
profile setting. The expert generation wrapper clears and restores known
search state, so its normal profile uses the standard opening distances.

## Counterpoint motion and cadence

- Consecutive counterpoint motions must have absolute sizes 1, 2, 3, 4, 5, 7,
  8, or 12 semitones; repetitions are excluded. An eight-semitone minor sixth
  is allowed only upward.
- After a leap larger than four semitones, the next counterpoint motion must
  be a one- or two-semitone step in the opposite direction.
- The existing `mostly_steps/1` requires **more than half** of the melodic
  intervals to be no larger than two semitones. Its numerical count includes
  zero, although another hard rule excludes a repeated counterpoint note.
- The counterpoint's overall sounding range must be at most 16 semitones. Its
  highest and lowest pitches must each occur once, except that an extreme may
  occur at both endpoints if it occurs nowhere else.
- The two voices must not have the same highest sounding pitch or the same
  lowest sounding pitch. This condition is imposed by the public generator's
  cross-voice extreme check, not by `first_species_base/4` alone.
- At a transition, neither voice may move beyond the other voice's previous
  pitch according to `species_transition/6`. The implementation selects the
  at-or-above branch when the previous pitches are equal, even for a requested
  lower counterpoint. This is recorded as current behavior, not a judgment
  that the convention is ideal.
- Similar motion into a perfect fifth or octave/unison is rejected, whether
  or not the preceding interval was also perfect. The analyzer distinguishes
  parallel perfect intervals from other direct approaches, but does not
  duplicate a parallel as a separate direct-perfect finding.
- The final two notes must meet `second_cadence/5`: the counterpoint moves by
  one or two semitones in contrary motion to the cantus, and the semitone
  classes relative to the cantus's starting tonic must be `[2,11,0]`,
  `[11,2,0]`, or `[2,5,7]` for `[penultimate cantus, penultimate
  counterpoint, final counterpoint]`. The final-distance rule independently
  determines whether the third pattern's final fifth is usable in a given
  position. The cantus's tonic endpoint and final-step checks are separate.

## Preferences and selection

These do not change the hard-rule profile:

- The public generator rejects shared high/low **pitches** across voices, and
  prefers different **measures** for corresponding extremes when possible.
  Shared extreme measures are still allowed. The analyzer reports them as
  informational `shared_extreme_measure` findings, provided the hard
  different-pitch condition is met.
- The existing parallel-imperfect preference counts additional similar-motion
  thirds, sixths, or tenths after the third in a run, treating the three
  interval kinds separately. An identical repeated sounding pair neither
  breaks nor extends a run. The analyzer reproduces this count.
- The existing preference machinery also contains recent-cantus-overlap and
  interior-unison penalties. Interior unisons are already unavailable to
  valid first-species generation. Their availability as preference predicates
  does not make them permitted in this hard profile.
- Randomized search draws an opening interval, contour direction, and target;
  bounded trials and an ordered fallback influence which candidate appears.
  A draw is not the probability of a completed line, and the result of
  `first_species/4` does not expose a complete per-candidate search trace.
  The opt-in expert wrapper records selected provenance as candidates return;
  it does not record every rejected branch or unrecorded fallback target.
- The experimental `expert_generate/2` wrapper ranks a bounded sample by its
  explicitly configured contrary-motion and parallel-imperfect contributions.
  Its numeric score does not include `shared_extreme_measure`; the returned
  `unscored_preferences` field makes this explicit. Existing search ordering
  can still affect which candidates enter the sample.

## Analyzer contract and evidence

`expert_analyze/5` accepts the scale explicitly; the older `/4` form leaves
scale membership and direction unevaluated. Findings identify violated hard
checks and observed preferences with one-based measure references. Their
absence is not currently exposed as a complete validity certification.
`coverage:partial` and `not_evaluated` must remain meaningful. A user-proposed
replacement is analyzed in the whole passage, but that is not evidence that a
generator searched for or rejected it.

`expert_validate/5` separately checks a fully specified passage using the
first-species base predicate and the public generator's cross-voice extreme
condition. It reports sounding-pitch compatibility and exact canonical
counterpoint spelling independently. This is a check of the existing profile,
not a certification against every first-species tradition or the separate
cantus melody rules. Its accompanying location-aware analyzer remains partial.

`tests/expert_profile_audit_tests.pl` compares the scale-aware analyzer with
`first_species_base/4` plus the cross-voice hard-extreme check over finite
fixtures and verifies the extreme-measure classification. It is a differential
regression test, not a proof that every possible input or profile context is
covered. `tests/expert_profile_semantics_tests.pl` records selected boundary
semantics. Run the focused suites from the repository root:

```sh
swipl -q -s tests/expert_profile_audit_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/expert_profile_semantics_tests.pl -g run_tests,halt -t 'halt(1)'
```
