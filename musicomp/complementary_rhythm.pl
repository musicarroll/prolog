% Score offbeat attacks made while the other voice sustains: +1 for one
% active voice, -1 for simultaneous attacks. Barlines and attacks against
% rests are excluded. Higher scores indicate more complementary activity.
complementary_rhythm_score(Cantus,Counterpoint,Score) :-
    same_length(Cantus,Counterpoint),
    maplist(rhythmic_frames,Cantus,Counterpoint,Bars), append(Bars,Frames),
    append(Cantus,CantusEvents), append(Counterpoint,CounterEvents),
    rhythmic_attack_offsets(CantusEvents,0,CantusAttacks),
    rhythmic_attack_offsets(CounterEvents,0,CounterAttacks),
    findall(Value,
            (nth0(Index,Frames,frame(_,Voice,_)), Index mod 8 =\= 0,
             Voice \== rest,
             attack_flag(Index,CantusAttacks,A), attack_flag(Index,CounterAttacks,B),
             complementary_attack_value(A,B,Value)),Values),
    sum_list(Values,Score).

attack_flag(Index,Attacks,1) :- memberchk(Index,Attacks), !.
attack_flag(_,_,0).
complementary_attack_value(1,0,1).
complementary_attack_value(0,1,1).
complementary_attack_value(1,1,-1).
complementary_attack_value(0,0,0).
