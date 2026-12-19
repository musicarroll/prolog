# Third-species listening review

Open the four MusicXML files in MuseScore. Each uses the same eight-measure
C-major cantus as the second-species review. Examples 01 and 02 place the
counterpoint above it; 03 and 04 place it below. There are four quarter notes
against each whole-note cantus until the final sustained note. Example 01 ends
with an upper fifth; the other examples end with octaves.

These are seeded samples from the existing conservative generator, not a
complete implementation of every third-species tradition. Its current profile
includes passing and neighboring dissonances but does not implement opening
rests, double neighbors, or the cambiata. It rejects repeated perfect intervals on consecutive downbeats and from beat
3 to the following downbeat. Similar motion between nonadjacent downbeats into
a perfect interval can be allowed when the actual barline approach is valid.
These files were generated before that accent check was added: example 01
has fifths and example 04 has octaves from beat 3 of measure 7 to measure 8.
They remain the original listening examples, but no longer satisfy the current
generator profile.

For review, listen for melodic independence, the shape and recovery of leaps,
the treatment of dissonances, and the cadence. The generator uses sounding
pitch rather than full interval spelling for its checks.
