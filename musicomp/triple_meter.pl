% Initial 3/4 profile. Pitches in the isometric line each occupy a dotted half.
triple_isometric(Line, Measures) :-
    is_list(Line), Line = [_|_], maplist(is_note,Line),
    maplist(triple_isometric_bar,Line,Measures).
triple_isometric_bar(Note,[note(Note,dotted_half,none)]).

% quarters uses three quarter notes; triplets mixes those bars with at least
% one beat of three eighth-note triplets followed by two quarter notes.
triple_diminution(Scale,Root,Line,Mode,Measures) :-
    memberchk(Mode,[quarters,triplets]), scale_degrees(Scale,_),
    is_note(Root), is_list(Line), Line = [_,_|_], maplist(is_note,Line),
    maplist(diminution_in_scale(Root,Scale),Line),
    maplist(note_value,Line,Values), min_list(Values,Min), max_list(Values,Max),
    triple_diminution_bars(Line,Root,Scale,Mode,Min,Max,none,[],[],Measures,Kinds),
    ( Mode = triplets -> memberchk(triplet,Kinds) ; true ),
    diminution_attacks(Measures,Attacks), single_highest(Attacks), mostly_steps(Attacks),
    diminution_no_triad(Attacks), diminution_bar_recovery(Measures),
    check_repeated_two_note_patterns(Attacks), last_preceded_by_second(Attacks),
    check_scale_direction(Scale,Root,Attacks).

triple_diminution_bars([Last],_,_,_,Min,Max,_,_,Previous,
                       [[note(Last,dotted_half,none)]],[]) :-
    note_value(Last,V), diminution_extreme_check(V,[V],Previous,Min,Max).
triple_diminution_bars([Anchor,Next|Rest],Root,Scale,Mode,Min,Max,Pending,History,Previous,
                       [Measure|Measures],[Kind|Kinds]) :-
    triple_diminution_kind(Mode,Kind,Durations), length(Durations,Length), Count is Length-1,
    diminution_measure_bounds(Anchor,Min,Max,Low,High),
    diminution_figure(Kind,Count,Anchor,Root,Scale,Low,High,Pending,Inner),
    Notes = [Anchor|Inner], maplist(note_value,Notes,Values), note_value(Anchor,A),
    diminution_extreme_check(A,Values,Previous,Min,Max),
    diminution_no_triad(Notes), append(History,Notes,Window),
    diminution_no_triad(Window), check_repeated_two_note_patterns(Window),
    last(Inner,Last), note_value(Last,L), note_value(Next,N), Delta is N-L,
    ( Rest = [] -> memberchk(Delta,[-2,-1,1,2]) ; true ),
    ( abs(Delta)>2 -> Cross=leap(Delta) ; Cross=none ),
    diminution_recent_notes(Window,Recent), maplist(diminution_event,Durations,Notes,Measure),
    triple_diminution_bars([Next|Rest],Root,Scale,Mode,Min,Max,Cross,Recent,Values,Measures,Kinds).
triple_diminution_kind(quarters,quarters,[quarter,quarter,quarter]).
triple_diminution_kind(triplets,quarters,[quarter,quarter,quarter]).
triple_diminution_kind(triplets,triplet,[triplet_eighth,triplet_eighth,triplet_eighth,quarter,quarter]).

% 3/4 note-against-note and three-quarter-note counterpoint. Beat one is
% consonant; dissonances on beats two and three are stepwise passing or
% neighbor notes, checked respectively within the bar and across the barline.
triple_counterpoint(Scale,Cantus,Position,Style,Measures) :-
    distinct(Measures,
        ( call_with_inference_limit(
              once((triple_counterpoint_candidate(Scale,Cantus,Position,Style,Measures),
                    triple_counterpoint_spacing(Cantus,Measures),
                    triple_minor_direction(Scale,Cantus,Measures),
                    triple_parallel_penalty(Cantus,Measures,0),
                    triple_counterpoint_preferred_figures(Style,Measures))),
              2000000,Status), Status \== inference_limit_exceeded
        ; triple_counterpoint_candidate(Scale,Cantus,Position,Style,Measures),
          triple_counterpoint_spacing(Cantus,Measures),
          triple_minor_direction(Scale,Cantus,Measures) )).

triple_minor_direction(Scale,Cantus,Measures) :-
    Cantus=[Root|_],
    check_scale_direction(Scale,Root,Cantus),
    diminution_attacks(Measures,Attacks), check_scale_direction(Scale,Root,Attacks).

triple_counterpoint_spacing(Cantus,Measures) :-
    maplist(fifth_measure_notes,Measures,Notes),
    same_length(Cantus,Notes),
    maplist(counterpoint_static_bar_span,Cantus,Notes).

triple_parallel_penalty(Cantus,Measures,Penalty) :-
    maplist(fifth_measure_notes,Measures,Notes),
    imperfect_parallel_penalty(Cantus,Notes,Penalty).
triple_counterpoint_preferred_figures(Style,Measures) :-
    ( Style==florid -> triple_florid_different_triplet_levels(Measures) ; true ).
triple_florid_different_triplet_levels(Measures) :-
    findall(Value,
        (member(Bar,Measures),
         append(_,[note(Anchor,triplet_eighth,none),note(_,triplet_eighth,none),
                   note(Anchor,triplet_eighth,none)|_],Bar),
         note_value(Anchor,Value)),Values),
    sort(Values,Unique), Unique=[_,_|_].

triple_counterpoint_candidate(Scale,Cantus,Position,first,Measures) :-
    first_species(Scale,Cantus,Position,Notes), triple_isometric(Notes,Measures),
    triple_leading_tone_downbeats(Cantus,Measures).
triple_counterpoint_candidate(Scale,Cantus,Position,second,Measures) :-
    second_species(Scale,Cantus,Position,Notes), triple_second_bars(Notes,Measures),
    triple_leading_tone_downbeats(Cantus,Measures).
% Initial florid profile: a half-note break or a prepared suspension, with
% a recurring stepwise triplet neighbor within an eight-measure span.
triple_counterpoint_candidate(Scale,Cantus,Position,florid,Measures) :-
    ( call_with_inference_limit(
          once((triple_florid_untied(stepwise,Scale,Cantus,Position,Measures),
                triple_florid_different_triplet_levels(Measures))),
          1000000,Status), Status \== inference_limit_exceeded
    ; call_with_inference_limit(
          once((triple_florid_generate(stepwise,Scale,Cantus,Position,Measures),
                triple_florid_different_triplet_levels(Measures))),
          1000000,Status), Status \== inference_limit_exceeded
    ; triple_florid_untied(ordinary,Scale,Cantus,Position,Measures)
    ; triple_florid_generate(ordinary,Scale,Cantus,Position,Measures) ).
triple_counterpoint_candidate(Scale,Cantus,Position,triplets,Measures) :-
    triple_triplet_generate(ordinary,Scale,Cantus,Position,Measures).
triple_counterpoint_candidate(Scale,Cantus,Position,third,Measures) :-
    triple_third_generate(ordinary,Scale,Cantus,Position,Measures).

% A florid break in syncopation: replace two quarters by a half, and
% repeat the triplet figure elsewhere while retaining weak-beat rules.
triple_florid_untied(Profile,Scale,Cantus,Position,Measures) :-
    triple_triplet_generate(Profile,Scale,Cantus,Position,Base), Cantus=[Root|_],
    nth0(Index,Base,[note(Strong,quarter,none),note(_,quarter,none),note(Weak,quarter,none)]),
    Index>0, NextIndex is Index+1, nth0(NextIndex,Base,[note(NextDown,_,_)|_]),
    nth0(Index,Cantus,C),
    species_transition(C,C,Strong,Weak,none,_),
    third_dissonance_rule(C,Strong,Weak,NextDown),
    triple_replace_one_bar(Base,Index,[note(Strong,half,none),note(Weak,quarter,none)],Mixed),
    triple_repeat_triplet(Cantus,Root,Scale,Position,Mixed,Index,-1,Measures),
    triple_counterpoint_spacing(Cantus,Measures),
    triple_leading_tone_downbeats(Cantus,Measures),
    triple_florid_no_similar_leaps(Cantus,Measures),
    fifth_attacks(Measures,Attacks), mostly_steps(Attacks), range_within(Attacks),
    unique_extremes(Attacks), no_consecutive_repeats(Attacks), no_sevenths(Attacks),
    no_interval_exceeds_octave(Attacks), check_tritones(Attacks),
    check_sixths(Attacks), check_leaps(Attacks).

triple_florid_generate(Profile,Scale,Cantus,Position,Measures) :-
    triple_triplet_generate(Profile,Scale,Cantus,Position,Base),
    Cantus=[Root|_], length(Cantus,Length), LastIndex is Length-3,
    between(1,LastIndex,Index), NextIndex is Index+1, AfterIndex is Index+2,
    nth0(Index,Cantus,C), nth0(NextIndex,Cantus,NextC), nth0(AfterIndex,Cantus,AfterC),
    nth0(Index,Base,[note(Strong,quarter,none),note(Middle,quarter,none),note(_,quarter,none)]),
    nth0(NextIndex,Base,[note(_,quarter,none),note(Resolution,quarter,none),note(Weak,quarter,none)]),
    nth0(AfterIndex,Base,[note(AfterDown,_,_)|_]),
    third_note_candidate(C,Root,Scale,Position,middle,Middle,Held),
    third_consonant(C,Held), \+ third_consonant(NextC,Held),
    species_transition(C,C,Middle,Held,none,_),
    third_dissonance_rule(C,Strong,Middle,Held),
    fourth_resolution(NextC,Held,Resolution,Position),
    triple_florid_non_octave_resolution(NextC,Resolution),
    fourth_no_delayed_perfect(C,NextC,Held,Resolution),
    second_downbeat_rule(NextC,AfterC,Held,AfterDown),
    Bar = [note(Strong,quarter,none),note(Middle,quarter,none),note(Held,quarter,start)],
    NextBar = [note(Held,quarter,stop),note(Resolution,quarter,none),note(Weak,quarter,none)],
    triple_replace_two_bars(Base,Index,Bar,NextIndex,NextBar,Tied),
    triple_repeat_triplet(Cantus,Root,Scale,Position,Tied,Index,NextIndex,Measures),
    triple_counterpoint_spacing(Cantus,Measures),
    grabner_ties_valid(Measures), triple_leading_tone_downbeats(Cantus,Measures),
    triple_florid_no_similar_leaps(Cantus,Measures),
    fifth_attacks(Measures,Attacks), mostly_steps(Attacks), range_within(Attacks),
    unique_extremes(Attacks), no_consecutive_repeats(Attacks), no_sevenths(Attacks),
    no_interval_exceeds_octave(Attacks), check_tritones(Attacks),
    check_sixths(Attacks), check_leaps(Attacks).

triple_triplet_generate(Profile,Scale,Cantus,Position,Measures) :-
    triple_third_generate(Profile,Scale,Cantus,Position,Base), Cantus=[Root|_],
    nth0(Index,Cantus,CantusNote), nth0(Index,Base,Bar),
    append(Before,[note(Anchor,quarter,none)|After],Bar),
    third_consonant(CantusNote,Anchor),
    third_note_candidate(CantusNote,Root,Scale,Position,middle,Anchor,Neighbor),
    interval(Anchor,Neighbor,Step), memberchk(Step,[1,2]),
    append(Before,[note(Anchor,triplet_eighth,none),note(Neighbor,triplet_eighth,none),
                   note(Anchor,triplet_eighth,none)|After],Ornamented),
    same_length(Base,Measures), nth0(Index,Measures,Ornamented),
    triple_replace_other_bars(Base,Measures,Index,0),
    diminution_attacks(Measures,Attacks), mostly_steps(Attacks),
    range_within(Attacks), unique_extremes(Attacks), no_consecutive_repeats(Attacks),
    no_sevenths(Attacks), no_interval_exceeds_octave(Attacks),
    check_tritones(Attacks), check_sixths(Attacks), check_leaps(Attacks).
triple_third_generate(Profile,Scale,Cantus,Position,Measures) :-
    memberchk(Scale,[major,minor,harmonic_minor,melodic_minor]), memberchk(Position,[above,below]),
    is_list(Cantus), length(Cantus,Length), Length>=3, maplist(is_note,Cantus),
    Cantus=[Root|_], last(Cantus,Final), note_value(Root,V), note_value(Final,V),
    cantus_scale_notes(Cantus,Root,Scale), append(_,[Penultimate,Final],Cantus),
    interval(Penultimate,Final,FinalStep), memberchk(FinalStep,[1,2]),
    Cantus=[First|Rest], species_candidate(First,Root,Scale,Position,start,Opening),
    triple_leading_tone_downbeat(Root,First,Opening),
    triple_counterpoint_bars(Profile,First,Rest,Root,Scale,Position,Opening,none,Measures,Attacks),
    mostly_steps(Attacks), range_within(Attacks), unique_extremes(Attacks),
    no_consecutive_repeats(Attacks), no_sevenths(Attacks),
    no_interval_exceeds_octave(Attacks), check_tritones(Attacks),
    check_sixths(Attacks), check_leaps(Attacks).

% Avoid octave doublings of the leading tone at the principal accent.
triple_leading_tone_downbeats([Root|Cs],[Bar|Bars]) :-
    triple_leading_tone_downbeats_([Root|Cs],[Bar|Bars],Root).
triple_leading_tone_downbeats_([],[],_).
triple_leading_tone_downbeats_([C|Cs],[[note(Down,_,_)|_]|Bars],Root) :-
    triple_leading_tone_downbeat(Root,C,Down),
    triple_leading_tone_downbeats_(Cs,Bars,Root).
triple_leading_tone_downbeat(Root,Cantus,Counterpoint) :-
    maplist(note_value,[Root,Cantus,Counterpoint],[R,C,N]),
    \+ ((C-R) mod 12 =:= 11, (N-C) mod 12 =:= 0).
triple_florid_non_octave_resolution(Cantus,Resolution) :-
    interval(Cantus,Resolution,Distance),
    \+ (Distance>=12, Distance mod 12=:=0).

% At a cantus change compare the actual notes sounding immediately before and
% after it, including tied continuations. Contrary and oblique motion remain
% available; in similar motion at least one voice must move by step.
triple_florid_no_similar_leaps([_],[_]).
triple_florid_no_similar_leaps([C,Next|Cs],[Bar,NextBar|Bars]) :-
    last(Bar,note(Last,_,_)), NextBar=[note(First,_,_)|_],
    triple_motion_profile(stepwise,C,Next,Last,First),
    triple_florid_no_similar_leaps([Next|Cs],[NextBar|Bars]).

% Repeat the exact melodic motion of the existing triplet in another measure
% within eight bars. Try a different anchor pitch before reusing the same one.
triple_repeat_triplet(Cantus,Root,Scale,Position,Base,Skip1,Skip2,Measures) :-
    nth0(OriginalIndex,Base,OriginalBar),
    append(_,[note(A,triplet_eighth,none),note(B,triplet_eighth,none),
              note(A,triplet_eighth,none)|_],OriginalBar),
    note_value(A,OriginalValue), note_value(B,NeighborValue), Offset is NeighborValue-OriginalValue,
    member(Preference,[different,same]),
    nth0(Index,Cantus,C), Index=\=OriginalIndex, Index=\=Skip1, Index=\=Skip2,
    abs(Index-OriginalIndex)<8,
    nth0(Index,Base,Bar), append(Before,[note(Anchor,quarter,none)|After],Bar),
    note_value(Anchor,AnchorValue),
    ( Preference=different -> AnchorValue=\=OriginalValue ; AnchorValue=:=OriginalValue ),
    third_consonant(C,Anchor),
    third_note_offset(C,Root,Scale,Position,middle,Anchor,Offset,Neighbor),
    append(Before,[note(Anchor,triplet_eighth,none),note(Neighbor,triplet_eighth,none),
                   note(Anchor,triplet_eighth,none)|After],Ornamented),
    triple_replace_one_bar(Base,Index,Ornamented,Measures).
triple_replace_other_bars([],[],_,_).
triple_replace_other_bars([A|As],[B|Bs],Index,N) :-
    ( N=:=Index -> true ; A=B ), Next is N+1,
    triple_replace_other_bars(As,Bs,Index,Next).
triple_replace_two_bars([_|Rest],0,First,NextIndex,Second,[First|Measures]) :- !,
    Later is NextIndex-1, triple_replace_one_bar(Rest,Later,Second,Measures).
triple_replace_two_bars([Bar|Rest],Index,First,NextIndex,Second,[Bar|Measures]) :-
    I is Index-1, J is NextIndex-1, triple_replace_two_bars(Rest,I,First,J,Second,Measures).
triple_replace_one_bar([_|Rest],0,Bar,[Bar|Rest]) :- !.
triple_replace_one_bar([A|Rest],Index,Bar,[A|Measures]) :-
    I is Index-1, triple_replace_one_bar(Rest,I,Bar,Measures).
triple_second_bars([Final],[[note(Final,dotted_half,none)]]).
triple_second_bars([A,B|Rest],[[note(A,dotted_quarter,none),note(B,dotted_quarter,none)]|Bars]) :-
    Rest=[_|_], triple_second_bars(Rest,Bars).
triple_counterpoint_bars(Profile,C,[Next|Rest],Root,Scale,Position,Down,PreviousLeap,
                         [[note(Down,quarter,none),note(Beat2,quarter,none),note(Beat3,quarter,none)]|Bars],
                         [Down,Beat2,Beat3|Attacks]) :-
    third_note_candidate(C,Root,Scale,Position,middle,Down,Beat2),
    species_transition(C,C,Down,Beat2,PreviousLeap,L2),
    ( Rest=[] -> Place=penultimate, NextPlace=end ; Place=middle, NextPlace=middle ),
    third_note_candidate(C,Root,Scale,Position,Place,Beat2,Beat3),
    species_transition(C,C,Beat2,Beat3,L2,L3),
    third_dissonance_rule(C,Down,Beat2,Beat3),
    species_candidate(Next,Root,Scale,Position,NextPlace,NextDown),
    triple_leading_tone_downbeat(Root,Next,NextDown),
    species_transition(C,Next,Beat3,NextDown,L3,NextLeap),
    triple_motion_profile(Profile,C,Next,Beat3,NextDown),
    third_dissonance_rule(C,Beat2,Beat3,NextDown),
    second_downbeat_rule(C,Next,Down,NextDown),
    ( Rest=[] -> second_cadence(C,Next,Beat3,NextDown,Root),
      Bars=[[note(NextDown,dotted_half,none)]], Attacks=[NextDown]
    ; triple_counterpoint_bars(Profile,Next,Rest,Root,Scale,Position,NextDown,NextLeap,Bars,Attacks) ).

% An inexpensive preferred search prunes similar simultaneous skips early.
% The ordinary fallback remains complete because a later tie may itself
% repair a skip in the original quarter-note framework.
triple_motion_profile(ordinary,_,_,_,_).
triple_motion_profile(stepwise,C,Next,Last,First) :-
    maplist(note_value,[C,Next,Last,First],[CV,NV,LV,FV]),
    CantusMove is NV-CV, CounterMove is FV-LV,
    \+ (CantusMove*CounterMove>0, abs(CantusMove)>2, abs(CounterMove)>2).

triple_counterpoint_guitar(Scale,Cantus,Position,Style,Measures) :-
    is_list(Cantus), forall(member(N,Cantus),fifth_pitch_in_range(40,88,N)),
    triple_counterpoint(Scale,Cantus,Position,Style,Measures),
    forall((member(Bar,Measures),member(note(N,_,_),Bar)),fifth_pitch_in_range(40,88,N)).

write_triple_counterpoint_xml(Cantus,Counterpoint,Position,File,Layout) :-
    memberchk(Position,[above,below]), triple_isometric(Cantus,CantusMeasures),
    ( Position=above -> Voices=[Counterpoint,CantusMeasures]
    ; Voices=[CantusMeasures,Counterpoint] ),
    write_triple_musicxml(Voices,File,Layout).
