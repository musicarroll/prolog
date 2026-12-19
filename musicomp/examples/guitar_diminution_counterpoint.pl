:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main,main).

% A restrained florid diminution: one passing figure that continues into the
% next measure, plus a passing or neighbor figure, with held anchors elsewhere. The last two measures hold their anchor, as
% required by the moving-cantus counterpoint generator.
main :-
    make_directory_path('examples/florid_review'),
    Specs = [peak_f4-up-[f,0,4]-4, peak_g4-up-[g,0,4]-5],
    maplist(example,Specs).

example(Name-Direction-Extreme-Measure) :-
    format('Searching ~w...~n',[Name]),
    once((length(Line,8),
          isometric_phrase_extreme_guitar(major,[c,0,4],Direction,Extreme,Measure,Line,standard),
          florid_cantus(Line,Cantus),
          member(Opening,[12,7,0]),
          setup_call_cleanup(
              (nb_setval(musicomp_forced_opening,Opening),
               nb_setval(musicomp_rhythmic_cantus,Cantus)),
              call_with_inference_limit(
                  once((fifth_species_base(major,Line,above,Counterpoint),
                        rhythmic_counterpoint_valid(Cantus,Counterpoint,above),
                        rhythmic_interior_unison_penalty(Cantus,Counterpoint,0),
                        forall((member(Bar,Counterpoint),member(note(P,_,_),Bar)),
                               fifth_pitch_in_range(40,88,P)))),
                  200000,Status),
              (nb_delete(musicomp_forced_opening),nb_delete(musicomp_rhythmic_cantus))),
          Status \== inference_limit_exceeded)),
    maplist(whole_bar,Line,Isometric),
    format(atom(Base),'examples/florid_review/guitar_pipeline_~w',[Name]),
    atom_concat(Base,'_1_isometric.xml',F1),
    atom_concat(Base,'_2_diminution.xml',F2),
    atom_concat(Base,'_3_counterpoint.xml',F3),
    write_diminution_xml(Isometric,F1,guitar,'Isometric source'),
    write_diminution_xml(Cantus,F2,guitar,'Florid diminution'),
    write_fifth_species_rhythmic_xml(Cantus,Counterpoint,above,F3,guitar),
    format('Wrote ~w, ~w, ~w~nSource: ~w~nDiminution: ~w~nCounterpoint: ~w~n',
           [F1,F2,F3,Line,Cantus,Counterpoint]).

whole_bar(P,[note(P,whole,none)]).
florid_cantus(Line,Cantus) :-
    length(Line,Length), Max is Length-2,
    between(2,Max,I), between(2,Max,J), I =\= J,
    nth1(I,Line,A), NextIndex is I+1, nth1(NextIndex,Line,Next), nth1(J,Line,B),
    passing_figure(A,Next,First), figure(B,Second),
    findall(Bar,(nth1(N,Line,P),
                 (N=:=I -> Bar=First ; N=:=J -> Bar=Second ; whole_bar(P,Bar))),Cantus),
    rhythmic_cantus_input(major,Cantus,_).
figure(A,[note(A,quarter,none),note(B,quarter,none),note(C,half,none)]) :-
    member(D,[-2,-1,1,2]), note_value(A,V), W is V+D,
    candidate_note([c,0,4],major,B), B=[_,0,_], note_value(B,W),
    ( C=A ; member(D2,[-2,-1,1,2]), D*D2 > 0,
      X is W+D2, candidate_note([c,0,4],major,C), C=[_,0,_], note_value(C,X) ),
    fifth_pitch_in_range(40,88,B), fifth_pitch_in_range(40,88,C).

% Three stepwise motions in the same direction connect two source anchors.
passing_figure(A,Next,[note(A,quarter,none),note(B,quarter,none),note(C,half,none)]) :-
    note_value(A,AV), note_value(Next,NV),
    figure(A,[note(A,quarter,none),note(B,quarter,none),note(C,half,none)]),
    note_value(B,BV), note_value(C,CV),
    D1 is BV-AV, D2 is CV-BV, D3 is NV-CV,
    memberchk(D1,[-2,-1,1,2]), memberchk(D2,[-2,-1,1,2]),
    memberchk(D3,[-2,-1,1,2]), D1*D2 > 0, D2*D3 > 0.

passing_figure(A,Next,[note(A,dotted_half,none),note(B,quarter,none)]) :-
    note_value(A,AV), note_value(Next,NV),
    candidate_note([c,0,4],major,B), B=[_,0,_], fifth_pitch_in_range(40,88,B),
    note_value(B,BV), D1 is BV-AV, D2 is NV-BV,
    memberchk(D1,[-2,-1,1,2]), memberchk(D2,[-2,-1,1,2]), D1*D2 > 0.
