:- begin_tests(grabner_florid).
:- use_module('../florid_rules.pl').

% Grabner p. 23, as read by the user: "nicht".
test(eighth_tied_to_half_is_not_allowed, [fail]) :-
    grabner_tie_duration(eighth, half).

% Grabner p. 23: "sondern".
test(half_tied_to_quarter_is_allowed) :-
    grabner_tie_duration(half, quarter).

% Grabner p. 23: "oder".
test(quarter_tied_to_quarter_is_allowed) :-
    grabner_tie_duration(quarter, quarter).

% Additional boundary cases follow from the text, rather than the illustrations.
test(shorter_continuation_is_allowed) :-
    grabner_tie_duration(whole, eighth).
test(longer_continuation_is_not_allowed, [fail]) :-
    grabner_tie_duration(quarter, half).
test(unknown_duration_is_not_allowed, [fail]) :-
    grabner_tie_duration(quarter, dotted_half).

test(tied_eighth_to_half_is_rejected_in_measures, [fail]) :-
    grabner_ties_valid([[note([c,0,4],eighth,start)],
                        [note([c,0,4],half,stop)]]).
test(tied_half_to_quarter_is_accepted_in_measures) :-
    grabner_ties_valid([[note([c,0,4],half,start)],
                        [note([c,0,4],quarter,stop)]]).
test(tied_quarters_are_accepted_in_measures) :-
    grabner_ties_valid([[note([c,0,4],quarter,start)],
                        [note([c,0,4],quarter,stop)]]).
test(mismatched_tied_pitch_is_rejected, [fail]) :-
    grabner_ties_valid([[note([c,0,4],half,start)],
                        [note([d,0,4],quarter,stop)]]).
test(unmatched_tie_is_rejected, [fail]) :-
    grabner_ties_valid([[note([c,0,4],half,start)]]).

:- end_tests(grabner_florid).
