:- use_module(library(random)).
:- use_module(library(solution_sequences)).
:- use_module(library(pairs)).

% First-species, note-against-note counterpoint. Load through musicomp.pl.
% first_species(+Scale, +Cantus, +Position, -Counterpoint)
% Scale is major or minor; Position is above or below. The cantus begins and
% ends on its tonic and approaches it by step. Notes use [name, accidental, octave].
first_species(Scale, Cantus, Counterpoint) :-
    first_species(Scale, Cantus, above, Counterpoint).

first_species(Scale, Cantus, Position, Counterpoint) :-
    sampled_species(first, Scale, Cantus, Position, Counterpoint).

first_species_base(Scale, Cantus, Position, Counterpoint) :-
    memberchk(Scale, [major, minor, harmonic_minor, melodic_minor]),
    memberchk(Position, [above, below]),
    is_list(Cantus), length(Cantus, Length), Length >= 3,
    maplist(is_note, Cantus),
    Cantus = [Root|_], last(Cantus, Final),
    note_value(Root, RootValue), note_value(Final, RootValue),
    cantus_scale_notes(Cantus, Root, Scale), check_scale_direction(Scale,Root,Cantus),
    append(_, [Penultimate, Final], Cantus),
    interval(Penultimate, Final, LastStep), memberchk(LastStep, [1,2]),
    species_notes(Cantus, Root, Scale, Position, Counterpoint),
    counterpoint_static_spacing(Cantus,first,Counterpoint),
    counterpoint_leading_tone_downbeats(Cantus,first,Counterpoint),
    check_scale_direction(Scale,Root,Counterpoint),
    mostly_steps(Counterpoint),
    range_within(Counterpoint),
    unique_extremes(Counterpoint).

cantus_scale_notes([N,Final], Root, Scale) :-
    species_scale_note(N, Root, Scale, penultimate),
    in_scale(Final, Root, Scale).
cantus_scale_notes([N,Next|Rest], Root, Scale) :-
    Rest = [_|_], in_scale(N, Root, Scale),
    cantus_scale_notes([Next|Rest], Root, Scale).

species_scale_note(N, Root, Scale, _) :- in_scale(N, Root, Scale).
species_scale_note(N, Root, minor, penultimate) :-
    note_value(N, V), note_value(Root, RV), V mod 12 =:= (RV + 11) mod 12.

mostly_steps(Notes) :-
    findall(D, (append(_, [A,B|_], Notes), interval(A, B, D)), Intervals),
    include(is_step, Intervals, Steps),
    length(Intervals, Count), length(Steps, StepCount), StepCount * 2 > Count.
is_step(D) :- D =< 2.


% Construct left to right, pruning violations as soon as they occur.
species_notes([C|Cs], Root, Scale, Position, [N|Ns]) :-
    species_candidate(C, Root, Scale, Position, start, N),
    species_tail(Cs, Root, Scale, Position, C, N, none, Ns).

species_tail([C], Root, Scale, Position, PrevC, PrevN, PrevLeap, [N]) :-
    species_candidate(C, Root, Scale, Position, end, N),
    species_transition(PrevC, C, PrevN, N, PrevLeap, _),
    second_cadence(PrevC, C, PrevN, N, Root).
species_tail([C,Next|Cs], Root, Scale, Position, PrevC, PrevN, PrevLeap, [N|Ns]) :-
    ( Cs = [] -> Place = penultimate ; Place = middle ),
    length([C,Next|Cs], Remaining),
    contour_candidate(Remaining, PrevN,
                      species_candidate(C, Root, Scale, Position, Place), N),
    species_transition(PrevC, C, PrevN, N, PrevLeap, Leap),
    species_tail([Next|Cs], Root, Scale, Position, C, N, Leap, Ns).

species_candidate(C, Root, Scale, Position, Place, N) :-
    cooperative_search_tick,
    note_value(C, CV),
    species_distance(Place, Position, Distance),
    Distance =< 16,
    ( Position = above -> V is CV + Distance ; V is CV - Distance ),
    V >= 9, V =< 96,
    Oct is V div 12, PC is V mod 12,
    canonical_pitch_class(PC, Name, Acc), N = [Name,Acc,Oct],
    species_scale_note(N, Root, Scale, Place).

species_distance(start, Position, D) :-
    memberchk(Position, [above,below]),
    ( nb_current(musicomp_forced_opening, Forced) -> D = Forced
    ; opening_order(Distances), member(D, Distances) ).
species_distance(end, above, D) :- member(D, [0,12,7]).
species_distance(end, below, D) :- member(D, [0,12]).
species_distance(middle, _, D) :- member(D, [3,4,7,8,9,12,15,16,19]).
species_distance(penultimate, _, D) :- member(D, [3,4,7,8,9,12,15,16,19]).

species_transition(C1, C2, N1, N2, PreviousLeap, Leap) :-
    note_value(C1, A), note_value(C2, B),
    note_value(N1, X), note_value(N2, Y),
    DC is B-A, DN is Y-X, Abs is abs(DN),
    memberchk(Abs, [1,2,3,4,5,7,8,12]),
    ( Abs =:= 8 -> DN > 0 ; true ),
    ( PreviousLeap = leap(Old) -> Abs =< 2, Old*DN < 0 ; true ),
    ( Abs > 4 -> Leap = leap(DN) ; Leap = none ),
    % Avoid crossing, overlap, and similar motion into a perfect interval.
    ( X >= A -> Y >= A, B =< X ; Y =< A, B >= X ),
    NewInterval is abs(Y-B) mod 12,
    ( memberchk(NewInterval, [0,7]) -> DC*DN =< 0 ; true ).

% Second species: two half notes against each cantus whole note, ending with
% one whole note. Counterpoint contains 2*N-1 pitches for N cantus notes.
second_species(Scale, Cantus, Counterpoint) :-
    second_species(Scale, Cantus, above, Counterpoint).

second_species(Scale, Cantus, Position, Counterpoint) :-
    sampled_species(second, Scale, Cantus, Position, Counterpoint).

second_species_base(Scale, Cantus, Position, Counterpoint) :-
    memberchk(Scale, [major, minor, harmonic_minor, melodic_minor]), memberchk(Position, [above, below]),
    is_list(Cantus), length(Cantus, Length), Length >= 3,
    maplist(is_note, Cantus), Cantus = [Root|_], last(Cantus, Final),
    note_value(Root, RootValue), note_value(Final, RootValue),
    cantus_scale_notes(Cantus, Root, Scale), check_scale_direction(Scale,Root,Cantus),
    append(_, [Penultimate, Final], Cantus),
    interval(Penultimate, Final, Step), memberchk(Step, [1,2]),
    Cantus = [First|Rest],
    species_candidate(First, Root, Scale, Position, start, Down),
    second_species_measures(First, Rest, Root, Scale, Position, Down, none, Counterpoint),
    counterpoint_static_spacing(Cantus,second,Counterpoint),
    counterpoint_leading_tone_downbeats(Cantus,second,Counterpoint),
    check_scale_direction(Scale,Root,Counterpoint),
    mostly_steps(Counterpoint), range_within(Counterpoint), unique_extremes(Counterpoint).

second_species_measures(C, [Next|Rest], Root, Scale, Position, Down, PreviousLeap,
                        [Down, Weak|Notes]) :-
    ( Rest = [] -> WeakPlace = penultimate, NextPlace = end
    ; WeakPlace = middle, NextPlace = middle ),
    length([C,Next|Rest], Remaining),
    ( Rest = [] -> second_weak_candidate(C, Root, Scale, Position, WeakPlace, Weak)
    ; contour_candidate(Remaining, Down,
                        second_weak_candidate(C, Root, Scale, Position, WeakPlace), Weak) ),
    species_transition(C, C, Down, Weak, PreviousLeap, WeakLeap),
    ( Rest = [] -> species_candidate(Next, Root, Scale, Position, NextPlace, NextDown)
    ; NextRemaining is Remaining-1,
      contour_candidate(NextRemaining, Weak,
                        species_candidate(Next, Root, Scale, Position, NextPlace), NextDown) ),
    species_transition(C, Next, Weak, NextDown, WeakLeap, NextLeap),
    second_passing_rule(C, Down, Weak, NextDown),
    second_species_downbeat_rule(C, Next, Down, NextDown),
    ( Rest = [] ->
        second_cadence(C, Next, Weak, NextDown, Root), Notes = [NextDown]
    ; second_species_measures(Next, Rest, Root, Scale, Position, NextDown, NextLeap, Notes)
    ).

% Weak beats can be consonant or dissonant; no unison or crossing inside.
second_weak_candidate(C, Root, Scale, Position, Place, N) :-
    note_value(C, CV), between(1, 16, Distance),
    ( Position = above -> V is CV + Distance ; V is CV - Distance ),
    V >= 9, V =< 96, Oct is V div 12, PC is V mod 12,
    canonical_pitch_class(PC, Name, Acc), N = [Name,Acc,Oct],
    species_scale_note(N, Root, Scale, Place).

second_passing_rule(C, Down, Weak, NextDown) :-
    interval(C, Weak, Vertical),
    ( memberchk(Vertical, [3,4,7,8,9,12,15,16,19]) -> true
    ; note_value(Down, D), note_value(Weak, W), note_value(NextDown, N),
      In is W-D, Out is N-W,
      AbsIn is abs(In), AbsOut is abs(Out),
      memberchk(AbsIn, [1,2]), memberchk(AbsOut, [1,2]), In*Out > 0
    ).

% Disallow consecutive perfect intervals and similar motion into a perfect
% fifth, octave, or unison between successive downbeats.
% Retained for species whose profiles use the stricter downbeat comparison.
second_downbeat_rule(C1, C2, N1, N2) :-
    interval(C1, N1, I1), interval(C2, N2, I2),
    P1 is I1 mod 12, P2 is I2 mod 12,
    \+ (memberchk(P1, [0,7]), P1 =:= P2),
    note_value(C1, CV1), note_value(C2, CV2),
    note_value(N1, NV1), note_value(N2, NV2),
    CantusMotion is CV2-CV1, CounterMotion is NV2-NV1,
    \+ (memberchk(P2, [0,7]), CantusMotion*CounterMotion > 0).

% In second species, reject the same perfect interval on consecutive
% downbeats. The actual weak-to-strong transition is separately checked by
% species_transition/6; comparing nonadjacent downbeats for a direct approach
% would ignore the intervening half note.
second_species_downbeat_rule(C1, C2, N1, N2) :-
    interval(C1,N1,I1), interval(C2,N2,I2),
    P1 is I1 mod 12, P2 is I2 mod 12,
    \+ (memberchk(P1,[0,7]), P1=:=P2).

second_cadence(C, Final, Weak, Last, Root) :-
    note_value(C, CV), note_value(Final, FV),
    note_value(Weak, WV), note_value(Last, LV), note_value(Root, RV),
    DC is FV-CV, DN is LV-WV,
    AbsDN is abs(DN), memberchk(AbsDN, [1,2]), DC*DN < 0,
    CClass is (CV-RV) mod 12, WClass is (WV-RV) mod 12,
    LastClass is (LV-RV) mod 12,
    memberchk([CClass,WClass,LastClass], [[2,11,0],[11,2,0],[2,5,7]]).

% Third species: four quarter notes per cantus whole note, followed by a
% whole-note tonic. The added voice contains 4*N-3 pitches for N cantus notes.
third_species(Scale, Cantus, Counterpoint) :-
    third_species(Scale, Cantus, above, Counterpoint).

% Every sampled solution gets a fresh opening and contour draw.
third_species(Scale, Cantus, Position, Counterpoint) :-
    sampled_species(third, Scale, Cantus, Position, Counterpoint).


third_species_base(Mode, Scale, Cantus, Position, Counterpoint) :-
    memberchk(Scale, [major, minor, harmonic_minor, melodic_minor]), memberchk(Position, [above, below]),
    is_list(Cantus), length(Cantus, Length), Length >= 3,
    maplist(is_note, Cantus), Cantus = [Root|_], last(Cantus, Final),
    note_value(Root, RootValue), note_value(Final, RootValue),
    cantus_scale_notes(Cantus, Root, Scale), check_scale_direction(Scale,Root,Cantus),
    append(_, [Penultimate, Final], Cantus),
    interval(Penultimate, Final, Step), memberchk(Step, [1,2]),
    Cantus = [First|Rest],
    third_opening(First, Root, Scale, Position, Down),
    note_value(Down, OpeningValue),
    third_species_measures(Mode, First, Rest, Root, Scale, Position, Down, none, none,
                           bounds(OpeningValue,OpeningValue,none), Counterpoint),
    counterpoint_static_spacing(Cantus,third,Counterpoint),
    counterpoint_leading_tone_downbeats(Cantus,third,Counterpoint),
    check_scale_direction(Scale,Root,Counterpoint),
    mostly_steps(Counterpoint), range_within(Counterpoint), unique_extremes(Counterpoint).

third_species_measures(Mode, C, [Next|Rest], Root, Scale, Position, Down, PreviousLeap,
                       PreviousPattern, Bounds0, [Down, Beat2, Beat3, Beat4|Notes]) :-
    length([C,Next|Rest], Remaining),
    contour_mode(Mode, Remaining, DirectionMode),
    third_direction_candidate(DirectionMode, C, Root, Scale, Position, middle, Down, Beat2),
    extend_counterpoint_bounds(Bounds0, Beat2, Bounds1),
    species_transition(C, C, Down, Beat2, PreviousLeap, Leap2),
    third_direction_candidate(DirectionMode, C, Root, Scale, Position, middle, Beat2, Beat3),
    extend_counterpoint_bounds(Bounds1, Beat3, Bounds2),
    species_transition(C, C, Beat2, Beat3, Leap2, Leap3),
    third_dissonance_rule(C, Down, Beat2, Beat3),
    ( Rest = [] -> Beat4Place = penultimate, NextPlace = end
    ; Beat4Place = middle, NextPlace = middle ),
    third_direction_candidate(DirectionMode, C, Root, Scale, Position, Beat4Place, Beat3, Beat4),
    extend_counterpoint_bounds(Bounds2, Beat4, Bounds3),
    species_transition(C, C, Beat3, Beat4, Leap3, Leap4),
    third_accent_rule(C, Beat2, Beat3, Beat4),
    no_repeated_quarter_motif(Down, Beat2, Beat3, Beat4),
    quarter_measure_pattern([Down,Beat2,Beat3,Beat4], Pattern),
    Pattern \== PreviousPattern,
    third_dissonance_rule(C, Beat2, Beat3, Beat4),
    third_target_bounds(Mode, Remaining, [Down,Beat2,Beat3,Beat4], Bounds3, TargetBounds),
    ( Rest = [] ->
        species_candidate(Next, Root, Scale, Position, NextPlace, NextDown)
    ; NextRemaining is Remaining-1,
      contour_mode(Mode, NextRemaining, NextDirectionMode),
      direction_candidate(NextDirectionMode, Beat4,
          species_candidate(Next, Root, Scale, Position, NextPlace), NextDown)
    ),
    extend_counterpoint_bounds(TargetBounds, NextDown, Bounds4),
    species_transition(C, Next, Beat4, NextDown, Leap4, NextLeap),
    third_dissonance_rule(C, Beat3, Beat4, NextDown),
    third_species_accented_perfect_rule(C, Next, Down, Beat3, NextDown),
    ( Rest = [] ->
        second_cadence(C, Next, Beat4, NextDown, Root), Notes = [NextDown]
    ; third_species_measures(Mode, Next, Rest, Root, Scale, Position, NextDown, NextLeap, Pattern,
                             Bounds4, Notes)
    ).

% Third-species perfect intervals cannot repeat on successive downbeats or
% from beat three to the next downbeat. Actual barline motion is checked by
% species_transition/6; similar motion between nonadjacent beats alone is
% not a direct approach.
third_species_accented_perfect_rule(C, Next, Down, Beat3, NextDown) :-
    second_species_downbeat_rule(C, Next, Down, NextDown),
    second_species_downbeat_rule(C, Next, Beat3, NextDown).

% Beat 1 is already consonant by species_candidate/6. Beat 3 is consonant,
% unless beats 2 and 4 are consonant and beat 3 is approached by step.
% The separate dissonance rule also governs how that dissonance resolves.
third_accent_rule(Cantus, Beat2, Beat3, Beat4) :-
    ( third_consonant(Cantus, Beat3) -> true
    ; third_consonant(Cantus, Beat2),
      third_consonant(Cantus, Beat4),
      interval(Beat2, Beat3, Approach), memberchk(Approach, [1,2])
    ).

third_consonant(Cantus, Note) :-
    interval(Cantus, Note, Semitones),
    memberchk(Semitones, [0,3,4,7,8,9,12,15,16,19]).

% A dissonance must be approached and left by step: either passing in the
% same direction, or returning to its preceding consonant neighbor. Require
% its preceding note to be consonant, preventing consecutive dissonances.
third_dissonance_rule(C, Previous, Note, Next) :-
    interval(C, Note, Vertical),
    ( memberchk(Vertical, [3,4,7,8,9,12,15,16,19]) -> true
    ; interval(C, Previous, PreviousVertical),
      memberchk(PreviousVertical, [0,3,4,7,8,9,12,15,16,19]),
      note_value(Previous, P), note_value(Note, N), note_value(Next, Q),
      In is N-P, Out is Q-N, AbsIn is abs(In), AbsOut is abs(Out),
      memberchk(AbsIn, [1,2]), memberchk(AbsOut, [1,2]),
      ( In*Out > 0 ; P =:= Q )
    ).

% Try small melodic motions first, both to favor stepwise lines and avoid
% exploring large leaps before the common cases.
third_note_candidate(C, Root, Scale, Position, Place, Previous, N) :-
    member(Offset, [1,-1,2,-2,3,-3,4,-4,5,-5,7,-7,8,12,-12]),
    third_note_offset(C, Root, Scale, Position, Place, Previous, Offset, N).

% Filter offset direction before pitch, scale and range calculations.
third_direction_candidate(Mode, C, Root, Scale, Position, Place, Previous, N) :-
    direction_order(Mode, Directions), member(Direction, Directions),
    member(Offset, [1,-1,2,-2,3,-3,4,-4,5,-5,7,-7,8,12,-12]),
    ( Direction = up -> Offset > 0 ; Offset < 0 ),
    third_note_offset(C, Root, Scale, Position, Place, Previous, Offset, N).

third_note_offset(C, Root, Scale, Position, Place, Previous, Offset, N) :-
    cooperative_search_tick,
    note_value(Previous, PV), V is PV+Offset,
    V >= 9, V =< 96, note_value(C, CV),
    ( Position = above -> Distance is V-CV ; Distance is CV-V ),
    Distance >= 1, Distance =< 16,
    Oct is V div 12, PC is V mod 12,
    canonical_pitch_class(PC, Name, Acc), N = [Name,Acc,Oct],
    species_scale_note(N, Root, Scale, Place).

third_opening(C, Root, Scale, Position, N) :-
    ( (nb_current(musicomp_forced_opening, _)
      ; nb_current(musicomp_contour, contour(_,_,_,_,random))) ->
        species_candidate(C, Root, Scale, Position, start, N)
    ; ( Position = above -> member(Distance,[7,12,0])
      ; Position = below, member(Distance,[0,12,7]) ),
      note_value(C, CV),
      ( Position = above -> V is CV+Distance ; V is CV-Distance ),
      V >= 9, V =< 96, Oct is V div 12, PC is V mod 12,
      canonical_pitch_class(PC, Name, Acc), N = [Name,Acc,Oct],
      in_scale(N, Root, Scale)
    ).

% Highest and lowest sounding pitches must occur once, except that an
% extreme may occur at both endpoints if it occurs nowhere in between.
unique_extremes(Notes) :-
    Notes = [_|_],
    maplist(note_value, Notes, Values),
    min_list(Values, Min), max_list(Values, Max),
    unique_extreme(Values, Min), unique_extreme(Values, Max).

unique_extreme(Values, Extreme) :-
    include(=(Extreme), Values, Occurrences),
    ( Occurrences = [_] -> true
    ; Occurrences = [_,_], Values = [Extreme|_], last(Values, Extreme)
    ).

% Reject the same two sounding pitches on beats 1–2 and 3–4 of a measure.
no_repeated_quarter_motif(A, B, C, D) :-
    note_value(A, VA), note_value(B, VB),
    note_value(C, VC), note_value(D, VD),
    ( VA =\= VC ; VB =\= VD ), !.

% Fourth species uses measures [rest, Preparation], [tie(Held), Resolution]
% and a final [Tonic]. The penultimate measure may instead be [Strong, Weak]
% with no tie, using second-species motion.
fourth_species(Scale, Cantus, Counterpoint) :-
    fourth_species(Scale, Cantus, above, Counterpoint).

fourth_species(Scale, Cantus, Position, Measures) :-
    sampled_species(fourth, Scale, Cantus, Position, Measures).

fourth_species_base(Scale, Cantus, Position, Measures) :-
    memberchk(Scale, [major,minor,harmonic_minor,melodic_minor]), memberchk(Position, [above,below]),
    is_list(Cantus), length(Cantus, Length), Length >= 3,
    maplist(is_note, Cantus), Cantus = [Root|_], last(Cantus, Final),
    note_value(Root, RootValue), note_value(Final, RootValue),
    cantus_scale_notes(Cantus, Root, Scale), check_scale_direction(Scale,Root,Cantus),
    append(_, [Penultimate, Final], Cantus),
    note_value(Penultimate, PV), CadenceDegree is (PV-RootValue) mod 12,
    memberchk(CadenceDegree, [2,11]),
    interval(Penultimate, Final, Step), memberchk(Step, [1,2]),
    Cantus = [First, Next|Rest],
    Measures = [[rest,Preparation]|Tail],
    species_candidate(First, Root, Scale, Position, start, Preparation),
    fourth_measures(First, Next, Rest, Root, Scale, Position, Preparation,
                    none, none, Tail, Attacks),
    counterpoint_static_spacing(Cantus,fourth,Measures),
    counterpoint_leading_tone_downbeats(Cantus,fourth,Measures),
    AttackNotes = [Preparation|Attacks],
    check_scale_direction(Scale,Root,AttackNotes),
    fourth_mostly_steps(AttackNotes), fourth_range_within(AttackNotes), unique_extremes(AttackNotes).

% Keep these small fourth-species checks free of nested findall/3 calls: the
% bounded sampler can otherwise disturb an enclosing caller's result collector.
fourth_mostly_steps(Notes) :-
    fourth_attack_intervals(Notes, Intervals), include(is_step, Intervals, Steps),
    length(Intervals, Count), length(Steps, StepCount), StepCount*2 > Count.
fourth_attack_intervals([_], []).
fourth_attack_intervals([A,B|Rest], [D|Intervals]) :-
    interval(A, B, D), fourth_attack_intervals([B|Rest], Intervals).
fourth_range_within(Notes) :-
    maplist(note_value, Notes, Values), min_list(Values, Min), max_list(Values, Max), Max-Min =< 16.

% For each interior measure the previous weak-beat note is held on the
% downbeat. A dissonant held note must resolve downward by step.
fourth_measures(PreviousC, C, [Next|Rest], Root, Scale, Position, Held,
                PreviousStrong, PreviousLeap, [[tie(Held),Weak]|Measures], [Weak|Attacks]) :-
    counterpoint_bar_span([C],[Held]),
    ( PreviousStrong = none -> true
    ; second_downbeat_rule(PreviousC, C, PreviousStrong, Held) ),
    ( Rest = [] -> Place = penultimate ; Place = middle ),
    length([C,Next|Rest], Remaining),
    ( Rest = [] -> species_candidate(C, Root, Scale, Position, Place, Weak)
    ; contour_candidate(Remaining, Held,
                        species_candidate(C, Root, Scale, Position, Place), Weak) ),
    species_transition(C, C, Held, Weak, PreviousLeap, Leap),
    fourth_resolution(C, Held, Weak, Position),
    fourth_weak_perfect_rule(PreviousC, C, Held, Weak),
    fourth_no_delayed_perfect(PreviousC, C, Held, Weak),
    ( Rest = [] -> fourth_cadential_suspension(C, Held, Weak, Position) ; true ),
    fourth_measures(C, Next, Rest, Root, Scale, Position, Weak,
                    Held, Leap, Measures, Attacks).
% Optional break in syncopation for the penultimate measure: both notes are
% newly attacked, with consonant downbeat and the usual second-species cadence.
fourth_measures(PreviousC, C, [Final], Root, Scale, Position, PreviousWeak,
                PreviousStrong, PreviousLeap, [[Strong,Weak],[Last]], [Strong,Weak,Last]) :-
    species_candidate(C, Root, Scale, Position, middle, Strong),
    species_transition(PreviousC, C, PreviousWeak, Strong, PreviousLeap, StrongLeap),
    ( PreviousStrong = none -> true
    ; second_downbeat_rule(PreviousC, C, PreviousStrong, Strong) ),
    species_candidate(C, Root, Scale, Position, penultimate, Weak),
    species_transition(C, C, Strong, Weak, StrongLeap, WeakLeap),
    fourth_weak_perfect_rule(PreviousC, C, PreviousWeak, Weak),
    species_candidate(Final, Root, Scale, Position, end, Last),
    species_transition(C, Final, Weak, Last, WeakLeap, _),
    second_cadence(C, Final, Weak, Last, Root),
    second_downbeat_rule(C, Final, Strong, Last).
fourth_measures(PreviousC, Final, [], Root, Scale, Position, PreviousWeak,
                PreviousStrong, PreviousLeap, [[Last]], [Last]) :-
    species_candidate(Final, Root, Scale, Position, end, Last),
    species_transition(PreviousC, Final, PreviousWeak, Last, PreviousLeap, _),
    second_cadence(PreviousC, Final, PreviousWeak, Last, Root),
    second_downbeat_rule(PreviousC, Final, PreviousStrong, Last).

fourth_resolution(C, Held, Weak, Position) :-
    interval(C, Held, Dissonance), interval(C, Weak, Resolution),
    ( memberchk(Dissonance, [0,3,4,7,8,9,12,15,16,19]) -> true
    ; fourth_suspension(Position, Dissonance, Resolution),
      note_value(Held, H), note_value(Weak, W), Step is H-W,
      memberchk(Step, [1,2])
    ).

% Successive weak beats also form a perceptible contrapuntal skeleton, even
% when the intervening held downbeat is consonant.
fourth_weak_perfect_rule(PreviousC, C, PreviousWeak, Weak) :-
    second_species_downbeat_rule(PreviousC, C, PreviousWeak, Weak).

% A dissonant suspension must not hide successive octaves or fifths.
fourth_no_delayed_perfect(PreviousC, C, Held, Resolution) :-
    interval(PreviousC, Held, Preparation),
    interval(C, Held, Suspension),
    interval(C, Resolution, Resolved),
    PreparationClass is Preparation mod 12,
    SuspensionClass is Suspension mod 12,
    ResolutionClass is Resolved mod 12,
    \+ (memberchk(PreparationClass, [0,7]),
        PreparationClass =:= ResolutionClass,
        \+ memberchk(SuspensionClass, [0,3,4,7,8,9])).

% Upper: 4-3, 7-6, 9-8 (and octave compounds). Lower: 2-3,
% 4-5, 9-10. The counterpoint voice resolves downward in each case.
fourth_suspension(above, D, R) :-
    D mod 12 =:= 5, RC is R mod 12, memberchk(RC, [3,4]).
fourth_suspension(above, D, R) :-
    DC is D mod 12, RC is R mod 12, memberchk(DC, [10,11]), memberchk(RC, [8,9]).
fourth_suspension(above, D, R) :-
    D >= 13, DC is D mod 12, memberchk(DC, [1,2]), R mod 12 =:= 0.
fourth_suspension(below, D, R) :-
    DC is D mod 12, RC is R mod 12, memberchk(DC, [1,2]), memberchk(RC, [3,4]).
fourth_suspension(below, D, R) :-
    D mod 12 =:= 5, R mod 12 =:= 7.

fourth_cadential_suspension(C, Held, Weak, above) :-
    interval(C, Held, D), interval(C, Weak, R),
    DC is D mod 12, RC is R mod 12, memberchk(DC, [10,11]), memberchk(RC, [8,9]).
fourth_cadential_suspension(C, Held, Weak, below) :-
    interval(C, Held, D), interval(C, Weak, R),
    DC is D mod 12, RC is R mod 12, memberchk(DC, [1,2]), memberchk(RC, [3,4]).

% Classify each movement by direction and size. Semitone and whole-tone
% steps match; minor and major thirds match. Larger leaps use semitones.
quarter_measure_pattern([A,B,C,D], [X,Y,Z]) :-
    melodic_motion(A, B, X), melodic_motion(B, C, Y), melodic_motion(C, D, Z).

melodic_motion(A, B, motion(Direction, Size)) :-
    note_value(A, AV), note_value(B, BV), Delta is BV-AV,
    ( Delta > 0 -> Direction = up ; Delta < 0 -> Direction = down ; Direction = same ),
    Distance is abs(Delta),
    ( Distance =:= 0 -> Size = unison
    ; Distance =< 2 -> Size = step
    ; Distance =< 4 -> Size = third
    ; Size = Distance ).

% Fifth species: a conservative florid profile built from a fourth-species
% skeleton, with one or more held half notes divided into two quarter notes.
% Events are rest(Duration) or note(Pitch, Duration, Tie), where Tie is
% none, start, or stop. The final measure contains one whole note.
fifth_species(Scale, Cantus, Counterpoint) :-
    fifth_species(Scale, Cantus, above, Counterpoint).

fifth_species(Scale, Cantus, Position, Measures) :-
    sampled_species(fifth, Scale, Cantus, Position, Measures).

% Range limits use internal written pitches; guitar XML sounds an octave lower.
fifth_species_in_range(Scale, Cantus, Position, Low, High, Measures) :-
    is_note(Low), is_note(High), note_value(Low, Min), note_value(High, Max), Min =< Max,
    maplist(fifth_pitch_in_range(Min,Max), Cantus),
    fifth_species(Scale,Cantus,Position,Measures),
    forall((member(Bar,Measures),member(note(Note,_,_),Bar)),
           fifth_pitch_in_range(Min,Max,Note)).
fifth_pitch_in_range(Min, Max, Note) :-
    note_value(Note,Value), Value >= Min, Value =< Max.

% Standard 24-fret guitar: sounding E2–E6, represented internally E3–E7.
fifth_species_guitar(Scale, Cantus, Position, Measures) :-
    fifth_species_in_range(Scale,Cantus,Position,[e,0,3],[e,0,7],Measures).

% Find later occurrences of decorated rhythms introduced in the first half.
% Compare durations, rests and ties independently of the pitches.
fifth_rhythmic_reuse_measures(Measures, Reused) :-
    fifth_rhythmic_reuse_matches(Measures, Matches),
    pairs_keys(Matches, Reused).

fifth_rhythmic_reuse_matches(Measures, Matches) :-
    length(Measures, Total),
    Midpoint is Total // 2,
    length(Early, Midpoint),
    append(Early, Later, Measures),
    findall(Rhythm-Bar, (member(Bar, Early), fifth_rhythmic_figure(Bar, Rhythm)), EarlyRhythms),
    findall(Measure-reuse(Bar, Originals),
        ( nth1(Index, Later, Bar),
          fifth_rhythmic_figure(Bar, Rhythm),
          findall(Original, member(Rhythm-Original, EarlyRhythms), Originals),
          Originals = [_|_],
          Measure is Midpoint + Index ), Matches).

% A melodic return shifts every sounding pitch by the same nonzero interval.
% The rhythm must match first, including the position of rests and ties.
fifth_motif_reuse_measures(Measures, Rhythmic, Transposed) :-
    fifth_rhythmic_reuse_matches(Measures, Matches),
    pairs_keys(Matches, Rhythmic),
    findall(Measure,
        ( member(Measure-reuse(Bar, Originals), Matches),
          once((member(Original, Originals), fifth_transposed_figure(Original, Bar))) ),
        Transposed).

fifth_transposed_figure(Original, Return) :-
    fifth_measure_notes(Original, OriginalNotes),
    fifth_measure_notes(Return, ReturnNotes),
    measure_values(OriginalNotes, [First,Second|OriginalTail]),
    measure_values(ReturnNotes, [Shifted,Next|ReturnTail]),
    Offset is Shifted-First, Offset =\= 0,
    maplist(fifth_pitch_shift(Offset), [Second|OriginalTail], [Next|ReturnTail]).

fifth_pitch_shift(Offset, Original, Return) :- Return =:= Original+Offset.

% A decorated bar has at least three events. Two half notes, a half-rest
% opening, and the final whole note do not earn credit on their own.
fifth_rhythmic_figure(Bar, Rhythm) :-
    Bar = [_,_,_|_],
    maplist(fifth_rhythm_event, Bar, Rhythm).

fifth_rhythm_event(rest(Duration), rest(Duration)).
fifth_rhythm_event(note(_,Duration,Tie), note(Duration,Tie)).

fifth_species_base(Scale, Cantus, Position, Measures) :-
    fifth_species_with_skeleton(Scale, Cantus, Position, _, Measures).

% Completion can supply a partial skeleton to constrain the search before
% filling in ornaments. Both entry points validate the complete score here.
fifth_species_with_skeleton(Scale, Cantus, Position, Skeleton, Measures) :-
    fifth_skeleton(Scale, Cantus, Position, Skeleton),
    Cantus = [Root|_],
    fifth_decorate(Cantus, Skeleton, Root, Scale, Position, Measures, 0, Count),
    counterpoint_static_spacing(Cantus,fifth,Measures),
    counterpoint_leading_tone_downbeats(Cantus,fifth,Measures),
    florid_barline_motion(Cantus,Measures),
    florid_suspension_resolutions(Cantus,Measures),
    Count > 0,
    grabner_ties_valid(Measures),
    fifth_attacks(Measures, Attacks), check_scale_direction(Scale,Root,Attacks),
    findall(Bar,(member(Bar,Measures),memberchk(note(_,eighth,_),Bar)),EighthBars),
    length(EighthBars,EighthCount), EighthCount =< 1,
    mostly_steps(Attacks), range_within(Attacks), unique_extremes(Attacks),
    no_consecutive_repeats(Attacks), no_sevenths(Attacks),
    no_interval_exceeds_octave(Attacks), check_tritones(Attacks),
    check_sixths(Attacks), check_leaps(Attacks).

% Fifth species also permits an internal untied half-note measure, followed
% by a fresh preparation; the penultimate suspension remains mandatory.
fifth_skeleton(Scale, Cantus, Position, Measures) :-
    memberchk(Scale, [major,minor,harmonic_minor,melodic_minor]), memberchk(Position, [above,below]),
    is_list(Cantus), length(Cantus, Length), Length >= 3,
    maplist(is_note, Cantus), Cantus = [Root|_], last(Cantus, Final),
    note_value(Root, RootValue), note_value(Final, RootValue),
    cantus_scale_notes(Cantus, Root, Scale), check_scale_direction(Scale,Root,Cantus),
    append(_, [Penultimate, Final], Cantus),
    note_value(Penultimate, PV), CadenceDegree is (PV-RootValue) mod 12,
    memberchk(CadenceDegree, [2,11]),
    interval(Penultimate, Final, Step), memberchk(Step, [1,2]),
    Cantus = [First,Next|Rest],
    Measures = [FirstMeasure|Tail],
    species_candidate(First, Root, Scale, Position, start, Opening),
    ( FirstMeasure = [rest,Opening], Preparation = Opening, InitialAttacks = [Opening], InitialLeap = none
    ; species_candidate(First,Root,Scale,Position,middle,Preparation),
      species_transition(First,First,Opening,Preparation,none,InitialLeap),
      FirstMeasure = [Opening,Preparation], InitialAttacks = [Opening,Preparation] ),
    fifth_skeleton_measures(First,Next,Rest,Root,Scale,Position,Preparation,
                            none,InitialLeap,Tail,Attacks),
    append(InitialAttacks,Attacks,AllAttacks),
    mostly_steps(AllAttacks), range_within(AllAttacks), unique_extremes(AllAttacks).

fifth_skeleton_measures(PreviousC, C, [Next|Rest], Root, Scale, Position, Held,
                        PreviousStrong, PreviousLeap, [[tie(Held),Weak]|Measures], [Weak|Attacks]) :-
    counterpoint_bar_span([C],[Held]),
    ( PreviousStrong = none -> true ; second_downbeat_rule(PreviousC,C,PreviousStrong,Held) ),
    ( Rest = [] -> Place = penultimate ; Place = middle ),
    length([C,Next|Rest], Remaining),
    ( Rest = [] -> species_candidate(C,Root,Scale,Position,Place,Weak)
    ; contour_candidate(Remaining,Held,species_candidate(C,Root,Scale,Position,Place),Weak) ),
    species_transition(C,C,Held,Weak,PreviousLeap,Leap),
    fourth_resolution(C,Held,Weak,Position),
    fourth_no_delayed_perfect(PreviousC,C,Held,Weak),
    ( Rest = [] -> fourth_cadential_suspension(C,Held,Weak,Position) ; true ),
    fifth_skeleton_measures(C,Next,Rest,Root,Scale,Position,Weak,Held,Leap,Measures,Attacks).
fifth_skeleton_measures(PreviousC, C, [Next,Following|Rest], Root, Scale, Position, PreviousWeak,
                        PreviousStrong, PreviousLeap, [[Strong,Weak]|Measures], [Strong,Weak|Attacks]) :-
    species_candidate(C,Root,Scale,Position,middle,Strong),
    species_transition(PreviousC,C,PreviousWeak,Strong,PreviousLeap,StrongLeap),
    ( PreviousStrong = none -> true ; second_downbeat_rule(PreviousC,C,PreviousStrong,Strong) ),
    species_candidate(C,Root,Scale,Position,middle,Weak),
    species_transition(C,C,Strong,Weak,StrongLeap,WeakLeap),
    fifth_skeleton_measures(C,Next,[Following|Rest],Root,Scale,Position,Weak,Strong,WeakLeap,Measures,Attacks).
% Grabner example 50, third measure: a quarter rest followed by G-C-B,
% then G-A-B-C against the next cantus note. The pitches transpose with the key.
fifth_skeleton_measures(PreviousC, C, [Next,Following|Rest], Root, Scale, Position, PreviousWeak,
                        PreviousStrong, PreviousLeap,
                        [[cross_cambiata(First,Third,Fourth)],
                         [cross_cambiata_resolution(First,Second,Fourth,Third)]|Measures],
                        [First,Third,Fourth,First,Second,Fourth,Third|Attacks]) :-
    note_value(C,CV), note_value(Next,NV), NV-CV =:= 4,
    species_candidate(C,Root,Scale,Position,middle,First),
    note_value(First,FirstValue), FirstValue-CV =:= 7,
    species_transition(PreviousC,C,PreviousWeak,First,PreviousLeap,FirstLeap),
    ( PreviousStrong = none -> true ; second_downbeat_rule(PreviousC,C,PreviousStrong,First) ),
    third_note_offset(C,Root,Scale,Position,middle,First,5,Third),
    species_candidate(C,Root,Scale,Position,middle,Third),
    species_transition(C,C,First,Third,FirstLeap,ThirdLeap),
    member(DownStep,[-1,-2]),
    third_note_offset(C,Root,Scale,Position,middle,Third,DownStep,Fourth),
    species_transition(C,C,Third,Fourth,ThirdLeap,FourthLeap),
    species_transition(C,Next,Fourth,First,FourthLeap,NextLeap),
    second_downbeat_rule(C,Next,First,First),
    member(UpStep,[1,2]),
    third_note_offset(Next,Root,Scale,Position,middle,First,UpStep,Second),
    fifth_cross_cambiata_figure(C,Next,First,Third,Fourth,Second),
    species_transition(Next,Next,First,Second,NextLeap,Leap1),
    species_transition(Next,Next,Second,Fourth,Leap1,Leap2),
    species_transition(Next,Next,Fourth,Third,Leap2,Leap3),
    fifth_skeleton_measures(Next,Following,Rest,Root,Scale,Position,Third,First,Leap3,Measures,Attacks).

% Optional untied penultimate measure uses the existing second-species cadence.
fifth_skeleton_measures(PreviousC, C, [Final], Root, Scale, Position, PreviousWeak,
                        PreviousStrong, PreviousLeap, [[Strong,Weak],[Last]], [Strong,Weak,Last]) :-
    species_candidate(C,Root,Scale,Position,middle,Strong),
    species_transition(PreviousC,C,PreviousWeak,Strong,PreviousLeap,StrongLeap),
    ( PreviousStrong = none -> true ; second_downbeat_rule(PreviousC,C,PreviousStrong,Strong) ),
    species_candidate(C,Root,Scale,Position,penultimate,Weak),
    species_transition(C,C,Strong,Weak,StrongLeap,WeakLeap),
    species_candidate(Final,Root,Scale,Position,end,Last),
    species_transition(C,Final,Weak,Last,WeakLeap,_),
    second_cadence(C,Final,Weak,Last,Root), second_downbeat_rule(C,Final,Strong,Last).
fifth_skeleton_measures(PreviousC, Final, [], Root, Scale, Position, PreviousWeak,
                        PreviousStrong, PreviousLeap, [[Last]], [Last]) :-
    species_candidate(Final,Root,Scale,Position,end,Last),
    species_transition(PreviousC,Final,PreviousWeak,Last,PreviousLeap,_),
    second_cadence(PreviousC,Final,PreviousWeak,Last,Root),
    second_downbeat_rule(PreviousC,Final,PreviousStrong,Last).

% The first dissonance is the fourth quarter; it leaps down a third over the
% barline. The next figure rises in steps back to the earlier upper note.
fifth_cross_cambiata_figure(Cantus, NextCantus, First, Third, Fourth, Second) :-
    third_consonant(Cantus,First), third_consonant(Cantus,Third),
    \+ third_consonant(Cantus,Fourth),
    third_consonant(NextCantus,First), third_consonant(NextCantus,Fourth),
    third_consonant(NextCantus,Third),
    note_value(Cantus,CantusValue), note_value(NextCantus,NextCantusValue),
    note_value(First,A), note_value(Third,B), note_value(Fourth,C), note_value(Second,D),
    A-CantusValue =:= 7, B-CantusValue =:= 12, NextCantusValue-CantusValue =:= 4,
    Up is B-A, DownStep is C-B, ThirdDown is A-C,
    Up1 is D-A, Up2 is C-D, Up3 is B-C,
    memberchk(Up,[5]), memberchk(DownStep,[-1,-2]), memberchk(ThirdDown,[-3,-4]),
    memberchk(Up1,[1,2]), memberchk(Up2,[1,2]), memberchk(Up3,[1,2]).

fifth_decorate([C|Cs], [[rest,First]|Ms], Root, Scale, Position,
               [[rest(half),note(First,half,Tie)]|Events], Count0, Count) :-
    fifth_next_skeleton_tie(Ms,Tie),
    fifth_interior(C, First, Cs, Ms, Root, Scale, Position, Events, Count0, Count).
fifth_decorate([C|Cs], [[Opening,First]|Ms], Root, Scale, Position,
               [[note(Opening,half,none),note(First,half,Tie)]|Events], Count0, Count) :-
    is_note(Opening), fifth_next_skeleton_tie(Ms,Tie),
    fifth_interior(C,First,Cs,Ms,Root,Scale,Position,Events,Count0,Count).

fifth_interior(_, _, [_], [[Final]], _, _, _, [[note(Final,whole,none)]], Count, Count).
fifth_interior(_, _, [_,Next,Following|Cs],
               [[cross_cambiata(First,Third,Fourth)],
                [cross_cambiata_resolution(First,Second,Fourth,Third)]|Ms],
               Root, Scale, Position,
               [[rest(quarter),note(First,quarter,none),note(Third,quarter,none),note(Fourth,quarter,none)],
                [note(First,quarter,none),note(Second,quarter,none),note(Fourth,quarter,none),note(Third,quarter,none)]|Events],
               Count0, Count) :-
    Count1 is Count0+1,
    fifth_interior(Next,Third,[Following|Cs],Ms,Root,Scale,Position,Events,Count1,Count).
fifth_interior(PreviousC, _, [C,Next|Cs], [[tie(Held),Weak]|Ms], Root, Scale, Position,
               [Measure|Events], Count0, Count) :-
    fifth_next_skeleton_tie(Ms,WeakTie),
    length([C,Next|Cs], Remaining),
    ( contour_candidate(Remaining, Held,
                        third_note_candidate(C, Root, Scale, Position, middle, Held), Ornament),
      species_candidate(C, Root, Scale, Position, middle, Ornament),
      fourth_resolution(C, Held, Ornament, Position),
      fourth_no_delayed_perfect(PreviousC, C, Held, Ornament),
      species_transition(C, C, Held, Ornament, none, Leap),
      species_transition(C, C, Ornament, Weak, Leap, _),
      Measure = [note(Held,quarter,stop), note(Ornament,quarter,none), note(Weak,half,WeakTie)],
      Count1 is Count0+1
    ; Measure = [note(Held,half,stop), note(Weak,half,WeakTie)], Count1 = Count0
    ),
    fifth_interior(C, Weak, [Next|Cs], Ms, Root, Scale, Position, Events, Count1, Count).
fifth_interior(_, PreviousWeak, [C,Next|Cs], [[Strong,Weak]|Ms], Root, Scale, Position,
               [Measure|Events], Count0, Count) :-
    is_note(Strong), fifth_next_skeleton_tie(Ms,WeakTie),
    ( third_note_candidate(C,Root,Scale,Position,middle,Strong,Passing),
      fifth_passing_figure(C,Strong,Passing,Weak),
      note_value(PreviousWeak,PreviousValue), note_value(Strong,StrongValue),
      Delta is StrongValue-PreviousValue,
      ( abs(Delta) > 4 -> PreviousLeap = leap(Delta) ; PreviousLeap = none ),
      species_transition(C,C,Strong,Passing,PreviousLeap,Leap),
      species_transition(C,C,Passing,Weak,Leap,_),
      Measure = [note(Strong,quarter,none),note(Passing,quarter,none),note(Weak,half,WeakTie)],
      Count1 is Count0+1
    ; WeakTie = none,
      third_note_candidate(C,Root,Scale,Position,middle,Strong,Passing),
      fifth_passing_figure(C,Strong,Passing,Weak),
      third_accent_rule(C,Strong,Passing,Weak),
      fifth_break_transitions(C,PreviousWeak,[Strong,Passing,Weak]),
      Measure = [note(Strong,half,none),note(Passing,quarter,none),note(Weak,quarter,none)],
      Count1 is Count0+1
    ; nb_current(musicomp_rhythmic_cantus,RhythmicCantus),
      length(RhythmicCantus,Total), length([C,Next|Cs],Remaining), Index is Total-Remaining,
      nth0(Index,RhythmicCantus,CantusBar), \+ rhythmic_constant_measure(CantusBar),
      third_note_candidate(C,Root,Scale,Position,middle,Strong,FirstEighth),
      third_note_candidate(C,Root,Scale,Position,middle,FirstEighth,SecondEighth),
      fifth_break_transitions(C,PreviousWeak,[Strong,FirstEighth,SecondEighth,Weak]),
      Measure = [note(Strong,quarter,none),note(FirstEighth,eighth,none),
                 note(SecondEighth,eighth,none),note(Weak,half,WeakTie)],
      rhythmic_frames(CantusBar,Measure,Frames),
      nth0(2,Frames,frame(PassingCantus,FirstEighth,_)),
      nth0(3,Frames,frame(SameCantus,SecondEighth,_)),
      note_value(PassingCantus,CantusValue), note_value(SameCantus,CantusValue),
      \+ third_consonant(PassingCantus,FirstEighth),
      third_consonant(PassingCantus,SecondEighth),
      rhythmic_counterpoint_valid([CantusBar],[Measure],Position),
      Count1 is Count0+1
    ; nb_current(musicomp_rhythmic_cantus,RhythmicCantus),
      length(RhythmicCantus,Total), length([C,Next|Cs],Remaining), Index is Total-Remaining,
      nth0(Index,RhythmicCantus,CantusBar), \+ rhythmic_constant_measure(CantusBar),
      third_note_candidate(C,Root,Scale,Position,middle,Strong,Resolution),
      fifth_break_transitions(C,PreviousWeak,[Strong,Resolution,Weak]),
      Measure = [note(Strong,dotted_quarter,none),note(Resolution,eighth,none),
                 note(Weak,half,WeakTie)],
      rhythmic_frames(CantusBar,Measure,Frames),
      nth0(2,Frames,frame(PassingCantus,Strong,_)),
      nth0(3,Frames,frame(SameCantus,Resolution,_)),
      note_value(PassingCantus,CantusValue), note_value(SameCantus,CantusValue),
      \+ third_consonant(PassingCantus,Strong), third_consonant(PassingCantus,Resolution),
      rhythmic_counterpoint_valid([CantusBar],[Measure],Position),
      Count1 is Count0+1
    ; WeakTie = none, nb_current(musicomp_rhythmic_cantus,RhythmicCantus),
      length(RhythmicCantus,Total), length([C,Next|Cs],Remaining), Index is Total-Remaining,
      rhythmic_passing_at(RhythmicCantus,Index,6), nth0(Index,RhythmicCantus,CantusBar),
      third_note_candidate(C,Root,Scale,Position,middle,Strong,Middle),
      third_note_candidate(C,Root,Scale,Position,middle,Middle,Dissonance),
      % The sounding resolution need not be consonant with the downbeat
      % skeleton; it must be consonant with the actual passing tone.
      ( Resolution = Weak
      ; third_note_candidate(C,Root,Scale,Position,middle,Dissonance,Resolution),
        Resolution \= Weak ),
      fifth_break_transitions(C,PreviousWeak,[Strong,Middle,Dissonance,Resolution]),
      Measure = [note(Strong,half,none),note(Middle,quarter,none),
                 note(Dissonance,eighth,none),note(Resolution,eighth,none)],
      rhythmic_frames(CantusBar,Measure,Frames),
      nth0(6,Frames,frame(PassingCantus,Dissonance,_)),
      nth0(7,Frames,frame(SameCantus,Resolution,_)),
      note_value(PassingCantus,CantusValue), note_value(SameCantus,CantusValue),
      \+ third_consonant(PassingCantus,Dissonance), third_consonant(PassingCantus,Resolution),
      interval(Dissonance,Resolution,Step), memberchk(Step,[1,2]),
      NextPrevious = Resolution,
      Count1 is Count0+1
    ; third_note_candidate(C,Root,Scale,Position,middle,Strong,Neighbor),
      fifth_neighbor_figure(C,Strong,Neighbor),
      fifth_break_transitions(C,PreviousWeak,[Strong,Neighbor,Strong,Weak]),
      Measure = [note(Strong,quarter,none),note(Neighbor,eighth,none),
                 note(Strong,eighth,none),note(Weak,half,WeakTie)],
      Count1 is Count0+1
    ; third_note_candidate(C,Root,Scale,Position,middle,Strong,Passing1),
      third_note_candidate(C,Root,Scale,Position,middle,Passing1,Passing2),
      fifth_eighth_passing_figure(C,Strong,Passing1,Passing2,Weak),
      fifth_break_transitions(C,PreviousWeak,[Strong,Passing1,Passing2,Weak]),
      Measure = [note(Strong,quarter,none),note(Passing1,eighth,none),
                 note(Passing2,eighth,none),note(Weak,half,WeakTie)],
      Count1 is Count0+1
    ; WeakTie = none,
      third_note_candidate(C,Root,Scale,Position,middle,Strong,Neighbor),
      fifth_quarter_neighbor(C,Strong,Neighbor),
      no_repeated_quarter_motif(Strong,Neighbor,Strong,Weak),
      fifth_break_transitions(C,PreviousWeak,[Strong,Neighbor,Strong,Weak]),
      Measure = [note(Strong,quarter,none),note(Neighbor,quarter,none),
                 note(Strong,quarter,none),note(Weak,quarter,none)],
      Count1 is Count0+1
    ; WeakTie = none, Ms = [[NextStrong,_]|_], is_note(NextStrong),
      third_note_candidate(C,Root,Scale,Position,middle,Strong,Cambiata),
      third_note_candidate(C,Root,Scale,Position,middle,Cambiata,Third),
      fifth_cambiata_figure(C,Next,Strong,Cambiata,Third,Weak,NextStrong),
      fifth_break_transitions(C,PreviousWeak,[Strong,Cambiata,Third,Weak]),
      Measure = [note(Strong,quarter,none),note(Cambiata,quarter,none),
                 note(Third,quarter,none),note(Weak,quarter,none)],
      Count1 is Count0+1
    ; Measure = [note(Strong,half,none),note(Weak,half,WeakTie)], Count1 = Count0 ),
    ( var(NextPrevious) -> NextPrevious = Weak ; true ),
    fifth_interior(C,NextPrevious,[Next|Cs],Ms,Root,Scale,Position,Events,Count1,Count).

% On the second quarter, pass by step in the same direction between
% consonant structural notes; the passing pitch itself may be dissonant.
fifth_passing_figure(Cantus, Strong, Passing, Weak) :-
    third_consonant(Cantus,Strong), third_consonant(Cantus,Weak),
    note_value(Strong,A), note_value(Passing,B), note_value(Weak,C),
    In is B-A, Out is C-B,
    memberchk(In,[1,2,-1,-2]), memberchk(Out,[1,2,-1,-2]), In*Out > 0.

% An eighth-note neighbor leaves and returns to a consonant note by step.
fifth_neighbor_figure(Cantus, Strong, Neighbor) :-
    third_consonant(Cantus,Strong), interval(Strong,Neighbor,Step), memberchk(Step,[1,2]).

% For now quarter-note neighbors must be consonant; dissonant ones are a
% separate exceptional practice in Grabner's later section.
fifth_quarter_neighbor(Cantus, Strong, Neighbor) :-
    fifth_neighbor_figure(Cantus,Strong,Neighbor), third_consonant(Cantus,Neighbor).

% Grabner example 50: descending step, descending third, two rising steps.
% The dissonant second note is left by a third; the other notes are consonant.
% The final note is the following measure's untied downbeat.
fifth_cambiata_figure(Cantus, NextCantus, First, Second, Third, Fourth, Final) :-
    third_consonant(Cantus,First), \+ third_consonant(Cantus,Second),
    third_consonant(Cantus,Third), third_consonant(Cantus,Fourth),
    third_consonant(NextCantus,Final),
    maplist(note_value,[First,Second,Third,Fourth,Final],[A,B,C,D,E]),
    S1 is B-A, S2 is C-B, S3 is D-C, S4 is E-D,
    memberchk(S1,[-1,-2]), memberchk(S2,[-3,-4]),
    memberchk(S3,[1,2]), memberchk(S4,[1,2]), B =:= E.

% Two eighths continue stepwise in one direction. At most one may be
% dissonant, so every dissonance lies between consonant notes.
fifth_eighth_passing_figure(Cantus, Strong, First, Second, Weak) :-
    third_consonant(Cantus,Strong), third_consonant(Cantus,Weak),
    note_value(Strong,A), note_value(First,B), note_value(Second,C), note_value(Weak,D),
    S1 is B-A, S2 is C-B, S3 is D-C,
    memberchk(S1,[1,2,-1,-2]), memberchk(S2,[1,2,-1,-2]),
    memberchk(S3,[1,2,-1,-2]), S1*S2 > 0, S2*S3 > 0,
    ( third_consonant(Cantus,First) ; third_consonant(Cantus,Second) ), !.

fifth_break_transitions(C, Previous, [First|Notes]) :-
    note_value(Previous,P), note_value(First,F), Delta is F-P,
    ( abs(Delta) > 4 -> Initial = leap(Delta) ; Initial = none ),
    fifth_same_cantus_transitions(Notes,C,First,Initial).
fifth_same_cantus_transitions([],_,_,_).
fifth_same_cantus_transitions([Next|Rest],C,Previous,PreviousLeap) :-
    species_transition(C,C,Previous,Next,PreviousLeap,Leap),
    fifth_same_cantus_transitions(Rest,C,Next,Leap).

fifth_next_skeleton_tie([[tie(_),_]|_], start) :- !.
fifth_next_skeleton_tie(_, none).

fifth_attacks(Measures, Attacks) :-
    findall(Note, (member(Measure, Measures), member(note(Note,_,Tie), Measure),
                   Tie \== stop), Attacks).

% Soft qualifiers are separate from validity rules. Count each changed cantus
% note that duplicates a sounding counterpoint pitch in the previous bar.
voice_preference_penalty(recent_cantus_overlap, Cantus, Species, Counterpoint, Penalty) :-
    once((counterpoint_measures(Species, Counterpoint, Measures),
          same_length(Cantus, Measures),
          maplist(note_value,Cantus,CantusValues), maplist(measure_values,Measures,Values),
          recent_cantus_overlaps(CantusValues,Values,Penalty))).

% Count interior measures containing a sounding unison. Opening and final
% unisons remain conventional and are not penalized.
voice_preference_penalty(interior_unison, _, fifth, Counterpoint, Penalty) :-
    nb_current(musicomp_rhythmic_cantus, RhythmicCantus), !,
    rhythmic_interior_unison_penalty(RhythmicCantus,Counterpoint,Penalty).
voice_preference_penalty(interior_unison, Cantus, Species, Counterpoint, Penalty) :-
    once((counterpoint_measures(Species,Counterpoint,Measures),
          same_length(Cantus,Measures),
          Cantus = [_|CantusTail], Measures = [_|MeasureTail],
          append(InteriorCantus,[_],CantusTail), append(InteriorMeasures,[_],MeasureTail),
          maplist(note_value,InteriorCantus,Values),
          maplist(measure_values,InteriorMeasures,MeasuresValues),
          interior_unison_count(Values,MeasuresValues,Penalty))).

% Count each arrival after the third consecutive parallel imperfect interval.
% A change in only one voice breaks the run. Measures contain sounding pitches,
% so an intervening ornament also breaks it rather than being overlooked.
voice_preference_penalty(parallel_imperfects, _, fifth, Counterpoint, Penalty) :-
    nb_current(musicomp_rhythmic_cantus,RhythmicCantus), !,
    same_length(RhythmicCantus,Counterpoint),
    maplist(rhythmic_frames,RhythmicCantus,Counterpoint,FrameBars),
    append(FrameBars,Frames),
    findall(pair(C,N),member(frame(C,N,_),Frames),Pairs),
    imperfect_parallel_pairs(Pairs,none,0,0,Penalty).
voice_preference_penalty(parallel_imperfects, Cantus, fourth, Counterpoint, Penalty) :- !,
    maplist(parallel_fourth_notes, Counterpoint, Measures),
    same_length(Cantus, Measures), fourth_cantus_pairs(Cantus, Measures, Pairs),
    imperfect_parallel_pairs(Pairs, none, 0, 0, Penalty).
voice_preference_penalty(parallel_imperfects, Cantus, Species, Counterpoint, Penalty) :-
    once((parallel_preference_measures(Species,Counterpoint,Measures),
          imperfect_parallel_penalty(Cantus,Measures,Penalty))).
fourth_cantus_pairs([], [], []).
fourth_cantus_pairs([C|Cs], [Bar|Bars], Pairs) :-
    maplist(fourth_cantus_pair(C), Bar, Here),
    fourth_cantus_pairs(Cs, Bars, Rest), append(Here, Rest, Pairs).
fourth_cantus_pair(C, N, pair(C,N)).
parallel_preference_measures(fifth,Written,Measures) :- !,
    maplist(parallel_fifth_notes,Written,Measures).
parallel_preference_measures(fourth,Written,Measures) :- !,
    maplist(parallel_fourth_notes,Written,Measures).
parallel_preference_measures(Species,Written,Measures) :-
    counterpoint_measures(Species,Written,Measures).
parallel_fifth_notes(Events,Notes) :- maplist(parallel_fifth_note,Events,Notes).
parallel_fifth_note(note(Note,_,_),Note).
parallel_fifth_note(rest(_),rest).
parallel_fourth_notes(Events,Notes) :- maplist(parallel_fourth_note,Events,Notes).
parallel_fourth_note(tie(Note),Note).
parallel_fourth_note(rest,rest).
parallel_fourth_note(Note,Note) :- is_note(Note).

% Check the sounding downbeat, including a tie; an opening rest has no pitch.
counterpoint_leading_tone_downbeats(Cantus,Species,Counterpoint) :-
    Cantus=[Root|_],
    parallel_preference_measures(Species,Counterpoint,Measures),
    maplist(counterpoint_leading_tone_bar(Root),Cantus,Measures).
counterpoint_leading_tone_bar(_,_,[rest|_]) :- !.
counterpoint_leading_tone_bar(Root,C,[N|_]) :-
    note_value(Root,R), note_value(C,CV), note_value(N,NV),
    \+ ((CV-R) mod 12 =:= 11, (NV-CV) mod 12 =:= 0).

% Compare the notes actually sounding on either side of a barline.
florid_barline_motion(Cantus,Measures) :-
    ( nb_current(musicomp_rhythmic_cantus,Rhythmic) ->
        maplist(rhythmic_bar_edges,Rhythmic,Edges)
    ; maplist(static_bar_edges,Cantus,Edges) ),
    florid_barline_edges(Edges,Measures).
static_bar_edges(Note,edge(Note,Note)).
rhythmic_bar_edges(Bar,edge(First,Last)) :-
    Bar=[note(First,_,_)|_], last(Bar,note(Last,_,_)).
florid_barline_edges([_],[_]).
florid_barline_edges([edge(_,C),edge(Next,End)|Cs],[Bar,NextBar|Bars]) :-
    last(Bar,LastEvent), NextBar=[FirstEvent|_],
    florid_boundary_motion(C,Next,LastEvent,FirstEvent),
    florid_barline_edges([edge(Next,End)|Cs],[NextBar|Bars]).
florid_boundary_motion(_,_,rest(_),_) :- !.
florid_boundary_motion(_,_,_,rest(_)) :- !.
florid_boundary_motion(C,Next,note(Last,_,_),note(First,_,_)) :-
    maplist(note_value,[C,Next,Last,First],[CV,NV,LV,FV]),
    CM is NV-CV, NM is FV-LV,
    \+ (CM*NM>0, abs(CM)>2, abs(NM)>2).

% A dissonant held downbeat may not resolve to an octave.
florid_suspension_resolutions(Cantus,Measures) :-
    ( nb_current(musicomp_rhythmic_cantus,Rhythmic) -> CantusBars=Rhythmic
    ; maplist(static_cantus_bar,Cantus,CantusBars) ),
    maplist(florid_suspension_bar,CantusBars,Measures).
static_cantus_bar(C,[note(C,whole,none)]).
florid_suspension_bar(CantusBar,Bar) :-
    CantusBar=[note(C,_,_)|_],
    ( Bar=[note(Held,Duration,stop),note(Resolution,_,_)|_],
      \+ third_consonant(C,Held) ->
        rhythmic_duration(Duration,Offset), rhythmic_bar_slots(CantusBar,Slots),
        nth0(Offset,Slots,ResolutionCantus), interval(ResolutionCantus,Resolution,D),
        \+ (D>=12, D mod 12=:=0)
    ; true ).
imperfect_parallel_penalty(Cantus,Measures,Penalty) :-
    same_length(Cantus,Measures),
    findall(pair(C,N),(nth0(I,Cantus,C),nth0(I,Measures,Bar),member(N,Bar)),Pairs),
    imperfect_parallel_pairs(Pairs,none,0,0,Penalty).
imperfect_parallel_pairs([],_,_,Count,Count).
imperfect_parallel_pairs([pair(_,rest)|Pairs],_,_,Count,Penalty) :- !,
    imperfect_parallel_pairs(Pairs,none,0,Count,Penalty).
imperfect_parallel_pairs([pair(C,N)|Pairs],Previous,Run,Count,Penalty) :-
    note_value(C,CV), note_value(N,NV), imperfect_interval(CV,NV,Kind),
    ( Previous = previous(PC,PN,_), CV =:= PC, NV =:= PN ->
        NextRun=Run, Extra=0
    ; Previous = previous(PC,PN,PreviousKind), Kind \= none, Kind == PreviousKind,
      DC is CV-PC, DN is NV-PN, DC*DN > 0 ->
        NextRun is Run+1, ( NextRun>3 -> Extra=1 ; Extra=0 )
    ; ( Kind=none -> NextRun=0 ; NextRun=1 ), Extra=0 ),
    NextCount is Count+Extra,
    imperfect_parallel_pairs(Pairs,previous(CV,NV,Kind),NextRun,NextCount,Penalty).
imperfect_interval(C,N,Kind) :-
    D is abs(N-C),
    ( memberchk(D,[3,4]) -> Kind=third
    ; memberchk(D,[8,9]) -> Kind=sixth
    ; memberchk(D,[15,16]) -> Kind=tenth
    ; Kind=none ).
recent_cantus_overlaps([_], [_], 0).
recent_cantus_overlaps([Previous,Current|Rest], [PreviousBar,CurrentBar|Bars], Count) :-
    ( Previous =\= Current, memberchk(Current,PreviousBar) -> Here = 1 ; Here = 0 ),
    recent_cantus_overlaps([Current|Rest],[CurrentBar|Bars],Remaining), Count is Here+Remaining.
interior_unison_count([],[],0).
interior_unison_count([Pitch|Pitches],[Bar|Bars],Count) :-
    ( memberchk(Pitch,Bar) -> Here = 1 ; Here = 0 ),
    interior_unison_count(Pitches,Bars,Remaining), Count is Here+Remaining.

% Each registered qualifier contributes to a score; none changes validity.
voice_preference_rule(recent_cantus_overlap).
voice_preference_rule(interior_unison).
voice_preference_rule(parallel_imperfects).
voice_preference_total(Cantus, Species, Counterpoint, Total) :-
    findall(Penalty,
        (voice_preference_rule(Rule),
         voice_preference_penalty(Rule,Cantus,Species,Counterpoint,Penalty)), Penalties),
    sum_list(Penalties,Total).

% Return all preferred solutions before any fallback solutions. A fallback is
% considered only after the finite preferred search is exhausted.
prefer_voice_extremes(Generator, Cantus, Species, Counterpoint) :-
    ( call(Generator, Counterpoint),
      counterpoint_extreme_relation(Cantus, Species, Counterpoint, separate)
    ; call(Generator, Counterpoint),
      counterpoint_extreme_relation(Cantus, Species, Counterpoint, shared_measure)
    ).

% The pitches of the two voices' extremes must differ. The preference also
% requires that no measure contains both voices' high points or both lows.
counterpoint_extreme_relation(Cantus, Species, Counterpoint, Relation) :-
    counterpoint_measures(Species, Counterpoint, Measures),
    same_length(Cantus, Measures),
    maplist(note_value, Cantus, CantusValues),
    maplist(measure_values, Measures, ValuesByMeasure),
    append(ValuesByMeasure, AllValues), AllValues = [_|_],
    min_list(CantusValues, CLow), max_list(CantusValues, CHigh),
    min_list(AllValues, PLow), max_list(AllValues, PHigh),
    CLow =\= PLow, CHigh =\= PHigh,
    extreme_measure_numbers(CantusValues, ValuesByMeasure, CHigh, PHigh, HighShared),
    extreme_measure_numbers(CantusValues, ValuesByMeasure, CLow, PLow, LowShared),
    ( HighShared = false, LowShared = false -> Relation = separate
    ; Relation = shared_measure ).

extreme_measure_numbers(CantusValues, Measures, CantusExtreme, CounterExtreme, Shared) :-
    ( nth1(Index, CantusValues, CantusExtreme), nth1(Index, Measures, Values),
      memberchk(CounterExtreme, Values) -> Shared = true
    ; Shared = false ).

counterpoint_measures(first, Notes, Measures) :- maplist(wrap_note, Notes, Measures).
counterpoint_measures(second, Notes, Measures) :- group_species_notes(2, Notes, Measures).
counterpoint_measures(third, Notes, Measures) :- group_species_notes(4, Notes, Measures).
counterpoint_measures(fourth, Written, Measures) :- maplist(fourth_measure_notes, Written, Measures).
counterpoint_measures(fifth, Written, Measures) :- maplist(fifth_measure_notes, Written, Measures).

wrap_note(Note, [Note]).
group_species_notes(_, [Final], [[Final]]).
group_species_notes(Size, Notes, [Measure|Rest]) :-
    length(Measure, Size), append(Measure, Remaining, Notes), Remaining = [_|_],
    group_species_notes(Size, Remaining, Rest).

fourth_measure_notes(Written, Notes) :-
    (ground(Written), is_list(Written) -> fourth_measure_notes_ground(Written, Notes)
    ; findall(Note, (member(Item, Written),
                     (Item = tie(Note) ; Item = [_,_,_], Note = Item)), Notes)).
fourth_measure_notes_ground([], []).
fourth_measure_notes_ground([tie(Note)|Rest], [Note|Notes]) :- !,
    fourth_measure_notes_ground(Rest, Notes).
fourth_measure_notes_ground([Note|Rest], [Note|Notes]) :-
    Note = [_,_,_], !, fourth_measure_notes_ground(Rest, Notes).
fourth_measure_notes_ground([_|Rest], Notes) :- fourth_measure_notes_ground(Rest, Notes).
fifth_measure_notes(Written, Notes) :-
    findall(Note, member(note(Note,_,_), Written), Notes).
measure_values(Notes, Values) :- maplist(note_value, Notes, Values).

% The complete pitch span of both voices in a measure is at most a major tenth.
% This includes tied notes and notes that do not sound at the same time.
counterpoint_bar_span(CantusNotes, CounterNotes) :-
    append(CantusNotes, CounterNotes, Notes), Notes = [_|_],
    maplist(note_value, Notes, Values),
    min_list(Values, Min), max_list(Values, Max), Max-Min =< 16.

counterpoint_static_spacing(Cantus, Species, Counterpoint) :-
    counterpoint_measures(Species, Counterpoint, Measures),
    same_length(Cantus, Measures),
    maplist(counterpoint_static_bar_span, Cantus, Measures).
counterpoint_static_bar_span(CantusNote, Notes) :-
    counterpoint_bar_span([CantusNote], Notes).

% Randomize direction, not validity: on backtracking the other direction is
% still explored, including when a chosen direction has no valid continuation.
direction_candidate(Mode, Previous, Generator, Note) :-
    direction_order(Mode, Directions),
    member(Direction, Directions),
    call(Generator, Note),
    note_value(Previous, PV), note_value(Note, NV),
    ( Direction = up -> NV > PV ; NV < PV ).

direction_order(Mode, Directions) :-
    ( Mode = random -> random_permutation([up,down], Directions)
    ; Mode = contour(Remaining) -> contour_directions(Remaining, Directions)
    ; Directions = [up,down] ).

% Track the extrema incrementally, avoiding a scan of the growing prefix.
extend_counterpoint_bounds(bounds(Min0,Max0,Target), Note, bounds(Min,Max,Target)) :-
    note_value(Note, Value),
    ( Target = extreme(up, Limit) -> Value =< Limit
    ; Target = extreme(down, Limit) -> Value >= Limit
    ; true ),
    Min is min(Min0,Value), Max is max(Max0,Value), Max-Min =< 16.

% At the target measure, an earlier, more extreme note already makes the
% target impossible. Once reached, later notes cannot exceed that extreme.
% This applies only to bounded randomized trials, never the ordered fallback.
third_target_bounds(random, Remaining, Measure, bounds(Min,Max,none), Result) :-
    nb_current(musicomp_contour, contour(Curve,_,Total,Target,random)),
    Target =:= Total-Remaining+1, !,
    maplist(note_value, Measure, Values),
    ( Curve = up -> max_list(Values, Extreme), Extreme =:= Max
    ; min_list(Values, Extreme), Extreme =:= Min ),
    Result = bounds(Min,Max,extreme(Curve,Extreme)).
third_target_bounds(_, _, _, Bounds, Bounds).

% Choose an arc once per search. Bias is the probability of trying the arc's
% current direction first (0.6 means 60%). Backtracking tries both directions.
% Curve may be left unbound for an equal random choice or fixed to up/down.
species_with_contour(Species, Scale, Cantus, Position, Bias, Curve, Counterpoint) :-
    species_with_contour(Species, Scale, Cantus, Position, Bias, Curve, _, Counterpoint).

% Target is a one-based non-final measure, random unless specified by caller.
species_with_contour(Species, Scale, Cantus, Position, Bias, Curve, Target, Counterpoint) :-
    memberchk(Species, [first,second,third,fourth,fifth]),
    must_be(number, Bias),
    ( Bias >= 0, Bias =< 1 -> true ; domain_error(probability, Bias) ),
    is_list(Cantus), length(Cantus, Total), Total >= 3,
    ( var(Curve) -> random_member(Curve, [up,down]) ; memberchk(Curve, [up,down]) ),
    LastInterior is Total-1,
    ( var(Target) -> random_between(1, LastInterior, Target)
    ; must_be(integer, Target),
      ( between(1, LastInterior, Target) -> true ; domain_error(nonfinal_measure, Target) ) ),
    weighted_opening(Opening),
    ( nb_current(musicomp_contour, Old) -> Previous = some(Old) ; Previous = none ),
    ( nb_current(musicomp_opening, OldOpening) -> PriorOpening = some(OldOpening)
    ; PriorOpening = none ),
    setup_call_cleanup(
        (nb_setval(musicomp_contour, contour(Curve,Bias,Total,Target,random)),
         nb_setval(musicomp_opening, Opening)),
        (contour_search(Species, Scale, Cantus, Position, Counterpoint),
         maybe_trace_sampled_contour(Species,Cantus,Counterpoint,Curve,Target,Bias,Opening)),
        (restore_contour(Previous), restore_opening(PriorOpening))).

restore_contour(some(Old)) :- nb_setval(musicomp_contour, Old).
restore_contour(none) :- nb_delete(musicomp_contour).
restore_opening(some(Old)) :- nb_setval(musicomp_opening, Old).
restore_opening(none) :- nb_delete(musicomp_opening).

% Each independent sample draws a weighted opening. If it cannot yield a
% valid line, backtracking can explore the other starting intervals.
weighted_opening(Opening) :-
    Choice is random_float,
    ( Choice < 0.3 -> Opening = 0
    ; Choice < 0.6 -> Opening = 7
    ; Opening = 12 ).

opening_order([Preferred|Others]) :-
    nb_current(musicomp_opening, Preferred),
    nb_current(musicomp_contour, contour(_,_,_,_,random)), !,
    select(Preferred, [0,7,12], Others).
opening_order([0,7,12]).

% Fresh randomized attempts make new opening draws when a caller requests
% multiple solutions. The final ordered branch retains complete enumeration.
sampled_species(Species, Scale, Cantus, Position, Counterpoint) :-
    distinct(Counterpoint,
        ( between(1,40,Attempt),
          maybe_trace_prepare_attempt,
          sampled_contour(Species,Scale,Cantus,Position,Counterpoint),
          maybe_trace_attempt(Attempt)
        ; weighted_ordered_solutions(Species,Scale,Cantus,Position,Counterpoint)
        )).

% Multi-solution sampling skips a repeated ordered fallback on every attempt;
% the one complete ordered fallback follows all randomized attempts instead.
sampled_contour(Species, Scale, Cantus, Position, Counterpoint) :-
    ( nb_current(musicomp_sampling, Old) -> Previous = some(Old) ; Previous = none ),
    setup_call_cleanup(nb_setval(musicomp_sampling, true),
        once(species_with_contour(Species,Scale,Cantus,Position,0.6,_,Counterpoint)),
        restore_sampling(Previous)).

restore_sampling(some(Old)) :- nb_setval(musicomp_sampling, Old).
restore_sampling(none) :- nb_delete(musicomp_sampling).

contour_search(Species, Scale, Cantus, Position, Counterpoint) :-
    nb_current(musicomp_sampling, true), !,
    contour_trials(2, Species, Scale, Cantus, Position, Counterpoint).
contour_search(Species, Scale, Cantus, Position, Counterpoint) :-
    ( contour_trials(8, Species, Scale, Cantus, Position, RandomResult) ->
        ( Counterpoint = RandomResult
        ; contour_set_mode(ordered),
          weighted_ordered_solutions(Species,Scale,Cantus,Position,Counterpoint),
          Counterpoint \== RandomResult )
    ; contour_set_mode(ordered),
      weighted_ordered_solutions(Species,Scale,Cantus,Position,Counterpoint)
    ).

contour_trials(Attempts, Species, Scale, Cantus, Position, Result) :-
    Attempts > 0, contour_set_mode(random),
    contour_base(Species, random, Scale, Cantus, Position, Base),
    ( contour_trial_result(Species,Base,Cantus,P) -> Result = P
    ; Next is Attempts-1, contour_trials(Next, Species, Scale, Cantus, Position, Result) ).

% Restore the random stream after an unsuccessful preference trial so the
% ordinary fourth-species search follows the same path as without this trial.
contour_trial_result(fourth, Base, Cantus, P) :-
    getrand(Random),
    ( (call_with_inference_limit(
          once((prefer_voice_extremes(Base,Cantus,fourth,P),
                contour_target_extreme(fourth,P),
                voice_preference_penalty(interior_unison,Cantus,fourth,P,0),
                voice_preference_penalty(parallel_imperfects,Cantus,fourth,P,0))),
          20000, Status), Status \== inference_limit_exceeded) -> true
    ; setrand(Random), fail ),
    maybe_trace_trial(fourth,zero_parallel_penalty), !.
% Within the voice-preferred contour, give reused rhythms a bounded trial.
% Restore the random stream before the ordinary preference trial on failure.
contour_trial_result(fifth, Base, Cantus, P) :-
    getrand(Random),
    copy_term(P, Initial),
    ( (call_with_inference_limit(
           once((fifth_preferred_contour(Base,Cantus,Initial),
                 fifth_rhythmic_reuse_measures(Initial,[_|_]))),
           40000, Status), Status \== inference_limit_exceeded) ->
        fifth_prefer_transposed(Base,Cantus,Initial,P)
    ; setrand(Random), fail ), !.
contour_trial_result(fifth, Base, Cantus, P) :-
    call_with_inference_limit(
        once(fifth_preferred_contour(Base,Cantus,P)),
        20000, Status), Status \== inference_limit_exceeded, !.
contour_trial_result(Species, Base, Cantus, P) :-
    Species \== fifth,
    call_with_inference_limit(
        once((prefer_voice_extremes(Base,Cantus,Species,P),
              contour_target_extreme(Species,P),
              voice_preference_penalty(parallel_imperfects,Cantus,Species,P,0))),
        20000, Status), Status \== inference_limit_exceeded,
    maybe_trace_trial(Species,zero_parallel_penalty), !.
contour_trial_result(Species, Base, Cantus, P) :-
    call_with_inference_limit(
        once((prefer_voice_extremes(Base,Cantus,Species,P),
              contour_target_extreme(Species,P))),
        200000, Status), Status \== inference_limit_exceeded,
    maybe_trace_trial(Species,target_only).

fifth_preferred_contour(Base, Cantus, P) :-
    prefer_voice_extremes(Base,Cantus,fifth,P),
    contour_target_extreme(fifth,P),
    voice_preference_total(Cantus,fifth,P,0).

% Look for a better melodic match at the same rhythmic reuse and voice rank.
fifth_prefer_transposed(Base, Cantus, Initial, Result) :-
    fifth_motif_reuse_measures(Initial,Rhythmic,Transposed),
    length(Transposed,Count),
    getrand(Random),
    ( length(Rhythmic,Total), Count < Total,
      counterpoint_extreme_relation(Cantus,fifth,Initial,Relation),
      copy_term(Result,Alternative),
      call_with_inference_limit(
          once((fifth_preferred_contour(Base,Cantus,Alternative),
                counterpoint_extreme_relation(Cantus,fifth,Alternative,Relation),
                fifth_motif_reuse_measures(Alternative,OtherRhythmic,OtherTransposed),
                same_length(Rhythmic,OtherRhythmic), length(OtherTransposed,Improved), Improved > Count)),
          20000, Status), Status \== inference_limit_exceeded -> Result = Alternative
    ; setrand(Random), Result = Initial ).

contour_base(first, _, Scale, C, P, first_species_base(Scale,C,P)).
contour_base(second, _, Scale, C, P, second_species_base(Scale,C,P)).
contour_base(third, Mode, Scale, C, P, third_species_base(Mode,Scale,C,P)).
contour_base(fourth, _, Scale, C, P, fourth_species_base(Scale,C,P)).
contour_base(fifth, _, Scale, C, P, fifth_species_base(Scale,C,P)).

contour_set_mode(Mode) :-
    nb_getval(musicomp_contour, contour(Curve,Bias,Total,Target,_)),
    nb_setval(musicomp_contour, contour(Curve,Bias,Total,Target,Mode)).

contour_candidate(Remaining, Previous, Generator, Note) :-
    ( nb_current(musicomp_contour, contour(_,_,_,_,random)) ->
        direction_candidate(contour(Remaining), Previous, Generator, Note)
    ; call(Generator, Note) ).

contour_mode(random, Remaining, contour(Remaining)) :- !.
contour_mode(Mode, _, Mode).

contour_directions(Remaining, Directions) :-
    ( nb_current(musicomp_contour, contour(Curve,Bias,Total,Target,random)) ->
        Measure is Total-Remaining+1,
        ( Target =:= 1 -> Preferred = down
        ; Measure =< Target -> Preferred = Curve
        ; opposite_direction(Curve, Preferred) ),
        opposite_direction(Preferred, Other),
        Choice is random_float,
        ( Choice < Bias -> Directions = [Preferred,Other] ; Directions = [Other,Preferred] )
    ; random_permutation([up,down], Directions) ).

opposite_direction(up, down).
opposite_direction(down, up).

% A randomized trial is preferred when the chosen extreme sounds in the
% target measure. Tied continuations count in each measure where they sound.
contour_target_extreme(Species, Counterpoint) :-
    nb_getval(musicomp_contour, contour(Curve,_,_,Target,_)),
    counterpoint_measures(Species, Counterpoint, Measures),
    maplist(measure_values, Measures, ValuesByMeasure),
    append(ValuesByMeasure, Values), Values = [_|_],
    ( Curve = up -> max_list(Values, Extreme) ; min_list(Values, Extreme) ),
    nth1(Target, ValuesByMeasure, TargetValues), memberchk(Extreme, TargetValues).

% The complete fallback merges the three finite opening-specific streams.
% It makes another weighted draw for every returned candidate and removes an
% exhausted opening from subsequent draws. Preferred voice-extrema solutions
% are exhausted before fallback solutions, as in prefer_voice_extremes/4.
weighted_ordered_solutions(Species, Scale, Cantus, Position, Counterpoint) :-
    ( weighted_opening_phase(separate,Species,Scale,Cantus,Position,Counterpoint)
    ; weighted_opening_phase(shared_measure,Species,Scale,Cantus,Position,Counterpoint) ).

weighted_opening_phase(Relation, Species, Scale, Cantus, Position, Counterpoint) :-
    setup_call_cleanup(
        create_opening_engines(Relation,Species,Scale,Cantus,Position,Engines),
        draw_opening_engine(Engines,Counterpoint,Relation),
        destroy_opening_engines(Engines)).

create_opening_engines(Relation, Species, Scale, Cantus, Position, Engines) :-
    findall(opening(Distance,Engine),
        (member(Distance,[0,7,12]),
         engine_create(P, ordered_opening_candidate(Distance,Relation,Species,Scale,Cantus,Position,P), Engine)),
        Engines).

ordered_opening_candidate(Distance, Relation, Species, Scale, Cantus, Position, Counterpoint) :-
    setup_call_cleanup(
        (nb_setval(musicomp_forced_opening,Distance), nb_setval(musicomp_contour,ordered_search),
         nb_setval(musicomp_cooperative, ticks(0))),
        (contour_base(Species,ordered,Scale,Cantus,Position,Base),
         call(Base,Counterpoint),
         counterpoint_extreme_relation(Cantus,Species,Counterpoint,Relation)),
        (nb_delete(musicomp_forced_opening), nb_delete(musicomp_contour),
         nb_delete(musicomp_cooperative))).

destroy_opening_engines([]).
destroy_opening_engines([opening(_,Engine)|Rest]) :-
    catch(engine_destroy(Engine),_,true), destroy_opening_engines(Rest).

% Keep /2 for callers; the internal phase-aware form records an opening
% stream only when tracing is explicitly enabled by a caller.
draw_opening_engine(Engines,Counterpoint) :-
    draw_opening_engine(Engines,Counterpoint,unspecified).
draw_opening_engine(Engines, Counterpoint, Relation) :-
    Engines = [_|_],
    select_weighted_opening(Engines, Chosen),
    Chosen = opening(Distance,Engine),
    ( engine_next(Engine, Result) ->
        ( Result == search_pause -> draw_opening_engine(Engines, Counterpoint, Relation)
        ; ( Counterpoint = Result, maybe_trace_ordered(Relation,Distance)
          ; draw_opening_engine(Engines, Counterpoint, Relation) ) )
    ; select(Chosen,Engines,Remaining),
      draw_opening_engine(Remaining,Counterpoint,Relation)
    ).

% Optional provenance records events at the point where the generator returns
% a candidate. No trace is produced in ordinary calls unless explicitly enabled.
maybe_trace_prepare_attempt :-
    ( nb_current(musicomp_trace_enabled,true) ->
        ( nb_current(musicomp_trace_trial_stage,_) -> nb_delete(musicomp_trace_trial_stage) ; true ),
        ( nb_current(musicomp_candidate_trace,_) -> nb_delete(musicomp_candidate_trace) ; true )
    ; true ).
maybe_trace_trial(Species,Stage) :-
    ( Species==first, nb_current(musicomp_trace_enabled,true), nb_current(musicomp_sampling,true) ->
        nb_setval(musicomp_trace_trial_stage,Stage)
    ; true ).
maybe_trace_sampled_contour(Species,Cantus,Counterpoint,Curve,Target,Bias,Opening) :-
    ( Species==first, nb_current(musicomp_trace_enabled,true), nb_current(musicomp_sampling,true) ->
        Cantus=[First|_], Counterpoint=[ActualFirst|_], interval(First,ActualFirst,Realized),
        ( contour_target_extreme(Species,Counterpoint) -> Verified=true ; Verified=false ),
        ( nb_current(musicomp_trace_trial_stage,Stage) -> true ; Stage=unavailable ),
        counterpoint_extreme_relation(Cantus,first,Counterpoint,Relation),
        Trace=provenance{source:sampled_contour,curve:Curve,target_measure:Target,
                         bias:Bias,opening_drawn:Opening,opening_realized:Realized,
                         target_verified:Verified,trial_stage:Stage,
                         extreme_measure_relation:Relation},
        nb_setval(musicomp_candidate_trace,Trace)
    ; true ).
maybe_trace_attempt(Attempt) :-
    ( nb_current(musicomp_trace_enabled,true), nb_current(musicomp_candidate_trace,Before) ->
        put_dict(sample_attempt,Before,Attempt,Trace), nb_setval(musicomp_candidate_trace,Trace)
    ; true ).
maybe_trace_ordered(Relation,Distance) :-
    ( nb_current(musicomp_trace_enabled,true) ->
        Trace=provenance{source:ordered_search,opening_stream:Distance,
                         extreme_measure_phase:Relation,target_status:not_recorded},
        nb_setval(musicomp_candidate_trace,Trace)
    ; true ).

select_weighted_opening(Engines, Chosen) :-
    findall(W,(member(opening(D,_),Engines), opening_weight(D,W)),Weights),
    sum_list(Weights,Total), random_between(1,Total,Ticket),
    opening_for_ticket(Engines,Ticket,Chosen).

opening_weight(0,30).
opening_weight(7,30).
opening_weight(12,40).

opening_for_ticket([opening(D,E)|_], Ticket, opening(D,E)) :-
    opening_weight(D,Weight), Ticket =< Weight, !.
opening_for_ticket([opening(D,_)|Rest], Ticket, Chosen) :-
    opening_weight(D,Weight), Next is Ticket-Weight,
    opening_for_ticket(Rest,Next,Chosen).


% Long-running fallback streams yield periodically, so one difficult opening
% cannot block the other weighted streams. The engine resumes where it left off.
cooperative_search_tick :-
    ( nb_current(musicomp_cooperative, State) ->
        arg(1,State,Count), Next is Count+1,
        ( Next >= 10000 -> nb_setarg(1,State,0), engine_yield(search_pause)
        ; nb_setarg(1,State,Next) )
    ; true ).
