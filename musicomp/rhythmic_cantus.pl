% Initial event-based cantus support for fifth species. The existing generator
% uses downbeats as a skeleton; changed-pitch measures are checked against the
% complete sounding timeline with conservative consonance and motion rules.

fifth_species_rhythmic(Scale, Cantus, Position, Counterpoint) :-
    once(rhythmic_cantus_input(Scale,Cantus,Anchors)),
    ( nb_current(musicomp_rhythmic_cantus,Old) -> Previous = some(Old) ; Previous = none ),
    setup_call_cleanup(nb_setval(musicomp_rhythmic_cantus,Cantus),
        (fifth_species(Scale,Anchors,Position,Counterpoint),
         once(rhythmic_counterpoint_valid(Cantus,Counterpoint,Position))),
        restore_rhythmic_cantus(Previous)).

restore_rhythmic_cantus(some(Old)) :- nb_setval(musicomp_rhythmic_cantus,Old).
restore_rhythmic_cantus(none) :- nb_delete(musicomp_rhythmic_cantus).

fifth_species_rhythmic_guitar(Scale, Cantus, Position, Counterpoint) :-
    once(rhythmic_cantus_input(Scale,Cantus,_)),
    forall((member(Bar,Cantus),member(note(Note,_,none),Bar)),
           fifth_pitch_in_range(40,88,Note)),
    fifth_species_rhythmic(Scale,Cantus,Position,Counterpoint),
    forall((member(Bar,Counterpoint),member(note(Note,_,_),Bar)),
           fifth_pitch_in_range(40,88,Note)).

rhythmic_cantus_input(Scale, Cantus, Anchors) :-
    ground(Cantus), is_list(Cantus), length(Cantus,Length), Length >= 3,
    maplist(rhythmic_cantus_measure,Cantus,Anchors),
    Anchors = [Root|_], scale_degrees(Scale,_),
    rhythmic_cantus_scale(Cantus,Root,Scale),
    append(Cantus,Events), maplist(rhythmic_event_pitch,Events,Pitches),
    check_scale_direction(Scale,Root,Pitches),
    append(_, [Penultimate,Final], Cantus),
    rhythmic_constant_measure(Penultimate), rhythmic_constant_measure(Final).

rhythmic_event_pitch(note(Pitch,_,none),Pitch).

rhythmic_cantus_measure(Bar, Anchor) :-
    is_list(Bar), Bar = [note(Anchor,_,none)|_],
    maplist(rhythmic_cantus_event,Bar,Durations), sum_list(Durations,8).
rhythmic_cantus_event(note(Note,Duration,none), Units) :-
    is_note(Note), rhythmic_duration(Duration,Units).
rhythmic_duration(eighth,1).
rhythmic_duration(quarter,2).
rhythmic_duration(dotted_quarter,3).
rhythmic_duration(half,4).
rhythmic_duration(dotted_half,6).
rhythmic_duration(whole,8).

rhythmic_cantus_scale([Penultimate,Final], Root, Scale) :-
    forall(member(note(N,_,none),Penultimate),species_scale_note(N,Root,Scale,penultimate)),
    forall(member(note(N,_,none),Final),in_scale(N,Root,Scale)).
rhythmic_cantus_scale([Bar,Next|Rest], Root, Scale) :-
    Rest = [_|_], forall(member(note(N,_,none),Bar),in_scale(N,Root,Scale)),
    rhythmic_cantus_scale([Next|Rest],Root,Scale).

rhythmic_constant_measure(Bar) :-
    findall(Value,(member(note(N,_,none),Bar),note_value(N,Value)),Values),
    sort(Values,[_]).

% In changed-pitch bars, dissonance is limited to weak-beat passing and
% neighbor tones. A passing dissonance may also resolve by step in the other voice.
rhythmic_counterpoint_valid(Cantus, Counterpoint, Position) :-
    memberchk(Position,[above,below]), same_length(Cantus,Counterpoint),
    maplist(rhythmic_measure_span,Cantus,Counterpoint),
    maplist(rhythmic_frames,Cantus,Counterpoint,FrameBars), append(FrameBars,Frames),
    maplist(rhythmic_frame_valid(Position),Frames),
    append(Cantus,CantusEvents), rhythmic_cantus_events(CantusEvents,0,Events),
    append(Counterpoint,CounterEvents), rhythmic_attack_offsets(CounterEvents,0,Attacks),
    rhythmic_changed_harmony(Frames,Frames,Events,Attacks,0),
    rhythmic_frame_transitions(Frames,Position),
    rhythmic_suspension_transitions(Cantus,Counterpoint).

rhythmic_measure_span(CantusBar,CounterBar) :-
    fifth_measure_notes(CantusBar,CantusNotes),
    fifth_measure_notes(CounterBar,CounterNotes),
    counterpoint_bar_span(CantusNotes,CounterNotes).

% If the preceding cantus measure moved, the actual preparation is its last
% pitch, rather than the downbeat used by the original skeleton.
rhythmic_suspension_transitions([_], [_]).
rhythmic_suspension_transitions([Previous,Current|Cs], [_PreviousBar,Bar|Ps]) :-
    ( \+ rhythmic_constant_measure(Previous),
      Bar = [note(Held,_,stop),note(Resolution,_,_)|_],
      last(Previous,note(PreparationCantus,_,none)),
      Current = [note(CurrentCantus,_,none)|_] ->
        fourth_no_delayed_perfect(PreparationCantus,CurrentCantus,Held,Resolution)
    ; true ),
    rhythmic_suspension_transitions([Current|Cs],[Bar|Ps]).

rhythmic_frames(CantusBar,CounterBar,Frames) :-
    ( rhythmic_constant_measure(CantusBar) -> Changed = false ; Changed = true ),
    rhythmic_bar_slots(CantusBar,CantusSlots), rhythmic_bar_slots(CounterBar,CounterSlots),
    same_length(CantusSlots,CounterSlots),
    maplist(rhythmic_frame(Changed),CantusSlots,CounterSlots,Frames).
rhythmic_frame(Changed,Cantus,Counter,frame(Cantus,Counter,Changed)).

% A unison is counted once per interior measure, using the actual sounding
% pitches at each eighth-note slot rather than the skeleton's downbeats.
rhythmic_interior_unison_penalty(Cantus,Counterpoint,Penalty) :-
    once((same_length(Cantus,Counterpoint),
          maplist(rhythmic_frames,Cantus,Counterpoint,FrameBars),
          FrameBars = [_|Tail], append(Interior,[_],Tail),
          include(rhythmic_bar_has_unison,Interior,Matches), length(Matches,Penalty))).
rhythmic_bar_has_unison(Frames) :-
    member(frame(C,N,_),Frames), N \== rest,
    note_value(C,Value), note_value(N,Value), !.

rhythmic_bar_slots(Bar,Slots) :-
    maplist(rhythmic_event_slots,Bar,Chunks), append(Chunks,Slots), length(Slots,8).
rhythmic_event_slots(note(Note,Duration,_),Slots) :-
    rhythmic_duration(Duration,Count), length(Slots,Count), maplist(=(Note),Slots).
rhythmic_event_slots(rest(Duration),Slots) :-
    rhythmic_duration(Duration,Count), length(Slots,Count), maplist(=(rest),Slots).

rhythmic_frame_valid(_,frame(_,rest,_)) :- !.
rhythmic_frame_valid(Position,frame(C,N,_)) :-
    note_value(C,CV), note_value(N,NV),
    ( Position = above -> NV >= CV ; NV =< CV ).

rhythmic_cantus_events([],_,[]).
rhythmic_cantus_events([note(Pitch,Duration,none)|Rest],Start,
                       [cantus_event(Start,End,Duration,Pitch)|Events]) :-
    rhythmic_duration(Duration,Length), End is Start+Length,
    rhythmic_cantus_events(Rest,End,Events).

rhythmic_attack_offsets([],_,[]).
rhythmic_attack_offsets([Event|Rest],Start,Attacks) :-
    ( Event = note(_,Duration,Tie) ->
        ( Tie = stop -> Attacks = Tail ; Attacks = [Start|Tail] )
    ; Event = rest(Duration), Attacks = Tail ),
    rhythmic_duration(Duration,Length), End is Start+Length,
    rhythmic_attack_offsets(Rest,End,Tail).

rhythmic_changed_harmony([],_,_,_,_).
rhythmic_changed_harmony([Frame|Rest],All,Events,Attacks,Index) :-
    ( Frame = frame(_,rest,_) -> true
    ; Frame = frame(_,_,false) -> true
    ; Frame = frame(C,N,true),
      ( third_consonant(C,N) -> true
      ; once(rhythmic_weak_dissonance(Index,All,Events,Attacks)) ) ),
    Next is Index+1, rhythmic_changed_harmony(Rest,All,Events,Attacks,Next).

% Locate the complete cantus event and its neighbors, even across a barline.
% A passing tone may also support a stepwise counterpoint resolution.
rhythmic_weak_dissonance(Index,Frames,Events,Attacks) :-
    append(_, [cantus_event(_,Start,_,Before),
               cantus_event(Start,End,Duration,Note),
               cantus_event(End,_,_,After)|_], Events),
    Index >= Start, Index < End, rhythmic_weak_onset(Start,Duration),
    note_value(Before,A), note_value(Note,B), note_value(After,C),
    In is B-A, Out is C-B,
    memberchk(In,[-2,-1,1,2]), memberchk(Out,[-2,-1,1,2]),
    ( In*Out > 0 ; A =:= C ),
    PreviousIndex is Start-1, nth0(PreviousIndex,Frames,frame(_,PreviousVoice,_)),
    nth0(End,Frames,frame(_,NextVoice,_)),
    PreviousVoice \== rest, NextVoice \== rest,
    third_consonant(Before,PreviousVoice), third_consonant(After,NextVoice),
    ( rhythmic_voice_sustained(Start,End,PreviousVoice,Frames,Attacks)
    ; In*Out > 0,
      rhythmic_voice_resolves_passing(Start,End,Note,PreviousVoice,Frames,Attacks) ).

rhythmic_voice_sustained(Start,End,PreviousVoice,Frames,Attacks) :-
    note_value(PreviousVoice,VoiceValue), LastIndex is End-1,
    forall(between(Start,LastIndex,I),
           (nth0(I,Frames,frame(_,Voice,_)), Voice \== rest, note_value(Voice,VoiceValue))),
    \+ (member(Attack,Attacks), Attack >= Start, Attack < End).

% At most one attack inside the passing note may resolve its dissonance by
% step to a consonance. If the voice also attacks at entry, it approaches by
% step; it then remains on the resolved pitch until the cantus moves again.
rhythmic_voice_resolves_passing(Start,End,Cantus,PreviousVoice,Frames,Attacks) :-
    nth0(Start,Frames,frame(_,InitialVoice,_)), InitialVoice \== rest,
    note_value(PreviousVoice,PreviousValue), note_value(InitialVoice,InitialValue),
    ( memberchk(Start,Attacks) ->
        StepIn is abs(InitialValue-PreviousValue), memberchk(StepIn,[1,2])
    ; InitialValue =:= PreviousValue ),
    \+ third_consonant(Cantus,InitialVoice),
    member(Resolution,Attacks), Resolution > Start, Resolution < End,
    nth0(Resolution,Frames,frame(_,ResolvedVoice,_)), ResolvedVoice \== rest,
    third_consonant(Cantus,ResolvedVoice), interval(InitialVoice,ResolvedVoice,Step),
    memberchk(Step,[1,2]), note_value(ResolvedVoice,ResolvedValue),
    BeforeResolution is Resolution-1, LastIndex is End-1,
    forall(between(Start,BeforeResolution,I),
           (nth0(I,Frames,frame(_,Voice,_)), Voice \== rest, note_value(Voice,InitialValue))),
    forall(between(Resolution,LastIndex,I),
           (nth0(I,Frames,frame(_,Voice,_)), Voice \== rest, note_value(Voice,ResolvedValue))),
    \+ (member(Other,Attacks), Other > Start, Other < End, Other =\= Resolution).

rhythmic_weak_onset(Start,eighth) :- Offset is Start mod 8, memberchk(Offset,[1,2,3,5,6,7]).
rhythmic_weak_onset(Start,quarter) :- Offset is Start mod 8, memberchk(Offset,[2,6]).

% A beat-four passing quarter resolves into the following measure. Inspect
% the complete cantus here; the complete counterpoint is checked afterwards.
rhythmic_passing_at(Cantus,BarIndex,Offset) :-
    append(Cantus,Events), rhythmic_cantus_events(Events,0,Timed),
    Start is BarIndex*8+Offset,
    append(_, [cantus_event(_,Start,_,Before),
               cantus_event(Start,End,quarter,Note),
               cantus_event(End,_,_,After)|_], Timed),
    rhythmic_weak_onset(Start,quarter),
    maplist(note_value,[Before,Note,After],[A,B,C]),
    In is B-A, Out is C-B,
    memberchk(In,[-2,-1,1,2]), memberchk(Out,[-2,-1,1,2]), In*Out > 0.

rhythmic_frame_transitions([], _).
rhythmic_frame_transitions([_], _).
rhythmic_frame_transitions([A,B|Rest], Position) :-
    rhythmic_transition(A,B,Position), rhythmic_frame_transitions([B|Rest],Position).
rhythmic_transition(frame(_,rest,_),_,_) :- !.
rhythmic_transition(_,frame(_,rest,_),_) :- !.
rhythmic_transition(frame(C1,N1,Changed1),frame(C2,N2,Changed2),Position) :-
    ( Changed1 = true ; Changed2 = true ), !,
    note_value(C1,CV1), note_value(C2,CV2), note_value(N1,NV1), note_value(N2,NV2),
    ( (CV1 =:= CV2 ; NV1 =:= NV2) -> true
    ; ( Position = above -> NV1 >= CV2, NV2 >= CV1 ; NV1 =< CV2, NV2 =< CV1 ),
      second_downbeat_rule(C1,C2,N1,N2) ).
rhythmic_transition(_,_,_).

% Preserve the supplied cantus rhythms and generated counterpoint ties in XML.
write_fifth_species_rhythmic_xml(Cantus, Counterpoint, Position, Filename, Layout) :-
    memberchk(Position,[above,below]),
    ( Position = above -> Upper = Counterpoint, Lower = Cantus
    ; Upper = Cantus, Lower = Counterpoint ),
    write_event_counterpoint_xml(Upper,Lower,Filename,Layout).
