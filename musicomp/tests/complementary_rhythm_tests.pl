:- begin_tests(complementary_rhythm).
:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('../complementary_rhythm.pl').

test(one_voice_moves_while_other_sustains) :-
    C = [[note([c,0,4],whole,none)]],
    P = [[note([e,0,4],quarter,none),note([f,0,4],quarter,none),
          note([g,0,4],quarter,none),note([a,0,4],quarter,none)]],
    complementary_rhythm_score(C,P,Score), assertion(Score =:= 3).

test(simultaneous_attacks_are_penalized) :-
    C = [[note([c,0,4],quarter,none),note([d,0,4],quarter,none),
          note([e,0,4],quarter,none),note([f,0,4],quarter,none)]],
    P = [[note([e,0,4],quarter,none),note([f,0,4],quarter,none),
          note([g,0,4],quarter,none),note([a,0,4],quarter,none)]],
    complementary_rhythm_score(C,P,Score), assertion(Score =:= -3).

test(attacks_during_rest_do_not_count) :-
    C = [[note([c,0,4],quarter,none),note([d,0,4],quarter,none),
          note([e,0,4],half,none)]],
    P = [[rest(half),note([g,0,4],half,none)]],
    complementary_rhythm_score(C,P,Score), assertion(Score =:= -1).

test(tie_continuation_is_not_an_attack) :-
    C = [[note([c,0,4],whole,none)],
         [note([d,0,4],quarter,none),note([e,0,4],quarter,none),
          note([f,0,4],half,none)]],
    P = [[note([g,0,4],half,none),note([a,0,4],half,start)],
         [note([a,0,4],half,stop),note([b,0,4],half,none)]],
    complementary_rhythm_score(C,P,Score), assertion(Score =:= 1).

:- end_tests(complementary_rhythm).
