:- module(grabner_examples, [grabner_50_cadence/2]).

% Example 50, fifth-measure figure, transcribed with the user's help.
% The opening third fixes the relative register; this octave is a convenient
% choice for the existing guitar layout, not a claim about the printed clef.
grabner_50_cadence(
    [[note([b,0,4],dotted_half,none),note([b,0,4],quarter,none)],
     [note([c,0,5],whole,none)]],
    [[note([g,0,4],quarter,none),note([f,0,4],quarter,none),note([d,0,4],half,none)],
     [note([c,0,4],whole,none)]]).
