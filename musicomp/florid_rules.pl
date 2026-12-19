:- module(florid_rules, [grabner_tie_duration/2, grabner_ties_valid/1]).

% A continuation across a tie may be no longer than the preceding note.
% These values describe the written fragments, not the total sounding duration.
grabner_tie_duration(Previous, Continuation) :-
    florid_duration_units(Previous, Before),
    florid_duration_units(Continuation, After),
    After =< Before.

% Check adjacent tied fragments in a list of measures; reject broken ties.
grabner_ties_valid(Measures) :-
    once((append(Measures, Events), grabner_tie_events(Events))).

grabner_tie_events([]).
grabner_tie_events([note(Pitch,Before,start),note(Pitch,After,stop)|Events]) :-
    grabner_tie_duration(Before, After),
    grabner_tie_events(Events).
grabner_tie_events([note(_,_,none)|Events]) :- grabner_tie_events(Events).
grabner_tie_events([rest(_)|Events]) :- grabner_tie_events(Events).

florid_duration_units(eighth, 1).
florid_duration_units(quarter, 2).
florid_duration_units(dotted_quarter, 3).
florid_duration_units(half, 4).
florid_duration_units(whole, 8).
