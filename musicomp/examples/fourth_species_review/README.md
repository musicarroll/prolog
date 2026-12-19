# Fourth-species listening review

Open the MusicXML files in MuseScore. Each starts with a half rest in the
counterpoint, followed by tied half notes and a sustained whole-note ending.

- **01 and 02:** Upper and lower counterpoint against the same seven-measure
  cantus: C4 E4 D4 F4 E4 D4 C4.
- **03 and 04:** Upper and lower counterpoint against the same six-measure
  cantus: C4 E4 F4 E4 D4 C4.
- **05 and 06:** A new upper/lower pair using the revised rule against
  consecutive perfect intervals on weak beats, with cantus C4 D4 F4 E4 D4 C4.
- **07:** An upper line with no interior unison, using cantus
  C4 B3 C4 D4 E4 D4 C4. This replaces 05 for that listening comparison.

For comparison, listen to the held dissonances and their resolutions:

- In 01, measures 5 and 6 have upper seventh-to-sixth suspensions.
- In 02, measures 5 and 6 have lower ninth-to-tenth suspensions.
- In 03, measures 3–5 have upper seventh-to-sixth suspensions.
- In 04, measures 4 and 5 have lower second-to-third suspensions.

The generator currently uses continuous syncopation until the penultimate
measure, with limited options for breaking the tie there. Its rule set is a
conservative profile, not a complete account of every fourth-species practice.
The earlier eight-measure cantus did not yield a lower solution under the
current profile, so these pairs use different cantus melodies for comparison.

Examples 01–04 are the original review scores. After review, the generator was
corrected to prohibit repeated fifths or octaves on successive weak beats.
Example 01 contains three weak-beat fifths in measures 1–3; example 03 has two
weak-beat octaves in measures 1–2. Those two original examples no longer pass
the revised fourth-species profile. Examples 02 and 04 remain valid under the
new check.

Example 05 has a tied F4 in unison with the cantus F4 in measure 3; 06 has no
interior unison. The fourth-species generator now prefers to avoid interior
unisons in bounded randomized trials but can still return them as a fallback.
The 05 cantus has no upper solution without an interior unison under the
current rules, so 07 uses a different cantus.
