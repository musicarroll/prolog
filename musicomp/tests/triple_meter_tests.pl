:- begin_tests(triple_meter).
:- ensure_loaded('../musicomp.pl').
:- use_module(library(sgml)).

triple_test_line([[c,0,4],[b,0,3],[c,0,4],[d,0,4],
                  [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).

test(isometric_dotted_halves) :-
    triple_isometric([[c,0,4],[d,0,4]],
                     [[note([c,0,4],dotted_half,none)],[note([d,0,4],dotted_half,none)]]).
test(diminution_quarters_and_triplets,
     [forall(member(Mode,[quarters,triplets])),nondet]) :-
    triple_test_line(Line), once(triple_diminution(major,[c,0,4],Line,Mode,Measures)),
    same_length(Line,Measures),
    forall(nth0(I,Line,N),(nth0(I,Measures,[note(N,_,none)|_]))),
    last(Measures,[note([c,0,4],dotted_half,none)]),
    musicxml:triple_xml_voice(Measures),
    ( Mode=triplets -> member(Bar,Measures),member(note(_,triplet_eighth,none),Bar) ; true ),
    diminution_attacks(Measures,Attacks), single_highest(Attacks),
    maplist(note_value,Line,Values), min_list(Values,Min), max_list(Values,Max),
    diminution_extreme_measures(Values,Measures,Min,Max).
test(quarter_diminution_raises_repeated_source_high_only_in_peak_measure, [nondet]) :-
    triple_test_line(Line), once(triple_diminution(major,[c,0,4],Line,quarters,Measures)),
    diminution_attacks(Measures,Attacks), maplist(note_value,Attacks,Values),
    max_list(Values,High), note_value([e,0,4],SourceHigh), High > SourceHigh,
    include(=(High),Values,Peaks), Peaks=[High],
    nth0(5,Measures,PeakBar), member(note(Peak,_,_),PeakBar), note_value(Peak,High).

test(first_species_duration, [nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    once(triple_counterpoint(major,C,above,first,P)),
    forall(member(Bar,P),Bar=[note(_,dotted_half,none)]).
test(triple_span_checks_triplet_notes, [fail]) :-
    triple_counterpoint_spacing([[c,0,4]],
        [[note([e,0,5],triplet_eighth,none),note([f,0,5],triplet_eighth,none),
          note([e,0,5],triplet_eighth,none),note([g,0,4],half,none)]]).
test(leading_tone_octave_rejected, [fail]) :-
    triple_leading_tone_downbeat([c,0,4],[b,0,3],[b,0,4]).
test(leading_tone_unison_rejected, [fail]) :-
    triple_leading_tone_downbeat([c,0,4],[b,0,3],[b,0,3]).
test(raised_minor_leading_tone_octave_rejected, [fail]) :-
    triple_leading_tone_downbeat([a,0,3],[g,1,3],[g,1,4]).
test(leading_tone_third_is_allowed) :-
    triple_leading_tone_downbeat([c,0,4],[b,0,3],[d,0,4]).
test(other_octaves_are_not_excluded) :-
    triple_leading_tone_downbeat([c,0,4],[a,0,3],[a,0,4]).
test(generated_first_species_avoids_leading_tone_octave, [nondet]) :-
    triple_test_line(C), once(triple_counterpoint_guitar(major,C,above,first,P)),
    triple_leading_tone_downbeats(C,P).
test(generated_first_species_prefers_short_parallel_runs, [nondet]) :-
    triple_test_line(C), getrand(State),
    setup_call_cleanup(set_random(seed(42)),
        once(triple_counterpoint_guitar(major,C,above,first,P)),setrand(State)),
    triple_parallel_penalty(C,P,0).
test(guitar_profile_rejects_low_cantus, [fail]) :-
    triple_counterpoint_guitar(major,[[c,0,3],[d,0,3],[c,0,3]],above,first,_).
test(second_species_duration, [nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    once(triple_counterpoint(major,C,above,second,P)),
    P=[[note(_,dotted_quarter,none),note(_,dotted_quarter,none)],
       [note(_,dotted_quarter,none),note(_,dotted_quarter,none)],
       [note(_,dotted_half,none)]].
test(third_and_triplet_counterpoint,
     [forall(member(Style,[third,triplets])),nondet]) :-
    triple_test_line(C), once(triple_counterpoint(major,C,above,Style,P)),
    same_length(C,P), musicxml:triple_xml_voice(P),
    forall(nth0(I,C,Cantus),
           (nth0(I,P,[note(Down,_,_)|_]),third_consonant(Cantus,Down))),
    ( Style=triplets -> member(Bar,P),member(note(_,triplet_eighth,none),Bar) ; true ).
test(three_quarters_checks_weak_beats_and_downbeat_motion, [nondet]) :-
    triple_test_line(C), once(triple_counterpoint(major,C,above,third,P)),
    forall((nth0(I,C,Cantus),nth0(I,P,Bar),
            Bar=[note(A,quarter,none),note(B,quarter,none),note(D,quarter,none)],
            J is I+1,nth0(J,C,NextCantus),nth0(J,P,[note(Next,_,_)|_])),
           (third_dissonance_rule(Cantus,A,B,D),
            third_dissonance_rule(Cantus,B,D,Next),
            second_downbeat_rule(Cantus,NextCantus,A,Next))).
test(florid_generates_prepared_resolved_suspension_and_triplet, [nondet]) :-
    triple_test_line(C), once(triple_florid_generate(ordinary,major,C,above,P)),
    triple_counterpoint_spacing(C,P),
    musicxml:triple_xml_voice(P), grabner_ties_valid(P),
    member(TripletBar,P), member(note(_,triplet_eighth,none),TripletBar),
    nth0(I,P,Bar), last(Bar,note(Held,quarter,start)),
    J is I+1, nth0(J,P,[note(Held,quarter,stop),note(Resolution,quarter,none)|_]),
    nth0(I,C,PreparationCantus), nth0(J,C,SuspensionCantus),
    third_consonant(PreparationCantus,Held), \+ third_consonant(SuspensionCantus,Held),
    fourth_resolution(SuspensionCantus,Held,Resolution,above),
    fourth_no_delayed_perfect(PreparationCantus,SuspensionCantus,Held,Resolution),
    triple_florid_non_octave_resolution(SuspensionCantus,Resolution),
    triple_florid_no_similar_leaps(C,P),
    findall(TripletIndex-[A,B],
        (nth0(TripletIndex,P,Measure),append(_,[note(A,triplet_eighth,none),
                                      note(B,triplet_eighth,none),
                                      note(A,triplet_eighth,none)|_],Measure)),
        [I1-[A1,B1],I2-[A2,B2]]),
    abs(I2-I1)<8, note_value(A1,V1),note_value(B1,W1),
    note_value(A2,V2),note_value(B2,W2), W1-V1=:=W2-V2, V1=\=V2.
test(florid_suspension_rejects_octave_resolution, [fail]) :-
    triple_florid_non_octave_resolution([c,0,4],[c,0,5]).
test(florid_suspension_accepts_third_resolution) :-
    triple_florid_non_octave_resolution([c,0,4],[e,0,4]).
test(florid_rejects_simultaneous_similar_skips, [fail]) :-
    triple_florid_no_similar_leaps([[c,0,4],[e,0,4]],
        [[note([g,0,4],dotted_half,none)],[note([b,0,4],dotted_half,none)]]).
test(florid_accepts_simultaneous_contrary_skips, [nondet]) :-
    triple_florid_no_similar_leaps([[c,0,4],[e,0,4]],
        [[note([g,0,4],dotted_half,none)],[note([e,0,4],dotted_half,none)]]).
test(florid_accepts_similar_motion_when_one_voice_steps, [nondet]) :-
    triple_florid_no_similar_leaps([[c,0,4],[e,0,4]],
        [[note([g,0,4],dotted_half,none)],[note([a,0,4],dotted_half,none)]]).
test(florid_triplet_can_repeat_at_same_pitch_when_necessary, [nondet]) :-
    C = [[c,0,4],[c,0,4]],
    Bars = [[note([e,0,4],triplet_eighth,none),note([f,0,4],triplet_eighth,none),
             note([e,0,4],triplet_eighth,none),note([g,0,4],half,none)],
            [note([e,0,4],quarter,none),note([g,0,4],half,none)]],
    once(triple_repeat_triplet(C,[c,0,4],major,above,Bars,-1,-1,Out)),
    nth1(2,Out,[note([e,0,4],triplet_eighth,none),note([f,0,4],triplet_eighth,none),
                note([e,0,4],triplet_eighth,none)|_]).
test(florid_triplet_prefers_different_pitch_level, [nondet]) :-
    C = [[c,0,4],[c,0,4],[g,0,4]],
    Bars = [[note([e,0,4],triplet_eighth,none),note([f,0,4],triplet_eighth,none),
             note([e,0,4],triplet_eighth,none),note([g,0,4],half,none)],
            [note([e,0,4],quarter,none),note([g,0,4],half,none)],
            [note([b,0,4],quarter,none),note([d,0,5],half,none)]],
    once(triple_repeat_triplet(C,[c,0,4],major,above,Bars,-1,-1,Out)),
    nth1(3,Out,[note([b,0,4],triplet_eighth,none),note([c,0,5],triplet_eighth,none),
                note([b,0,4],triplet_eighth,none)|_]).
test(florid_can_break_syncopation_with_half_note, [nondet]) :-
    triple_test_line(C), once(triple_counterpoint(major,C,above,florid,P)),
    member(Bar,P), member(note(_,half,none),Bar),
    \+ (member(M,P),member(note(_,_,start),M)),
    triple_florid_no_similar_leaps(C,P),
    findall(I, (nth0(I,P,M),member(note(_,triplet_eighth,none),M)),Indices),
    sort(Indices,Unique), Unique=[A,B], abs(B-A)<8.
test(florid_generation_prefers_transposed_triplet_repeat, [nondet]) :-
    triple_test_line(C), once(triple_counterpoint(major,C,above,florid,P)),
    triple_florid_different_triplet_levels(P).
test(florid_solutions_export_ties_and_triplets, [nondet]) :-
    triple_test_line(C), once(triple_florid_generate(ordinary,major,C,above,P)),
    tmp_file_stream(text,File,S), close(S),
    setup_call_cleanup(true,
        (write_triple_solutions_xml(C,[P],above,File,piano),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(T,sub_term(element(tie,[type=T],_),Doc),[start,stop]),
         findall(T,sub_term(element(tied,[type=T],_),Doc),[start,stop]),
         findall(T,sub_term(element(tuplet,[type=T],_),Doc),[start,stop,start,stop]),
         findall(D,sub_term(element(repeat,[direction=D|_],_),Doc),[forward,backward])),
        delete_file(File)).
test(triple_xml_rejects_dangling_tie, [fail]) :-
    musicxml:triple_xml_voice([[note([c,0,4],dotted_half,start)]]).
test(triple_xml_triplet_time_and_rhythm, [nondet]) :-
    C=[[note([c,0,4],dotted_half,none)]],
    P=[[note([c,0,5],triplet_eighth,none),note([d,0,5],triplet_eighth,none),
        note([e,0,5],triplet_eighth,none),note([f,0,5],quarter,none),note([g,0,5],quarter,none)]],
    tmp_file_stream(text,File,S),close(S),
    setup_call_cleanup(true,
        (write_triple_musicxml([P,C],File,guitar),load_structure(File,Doc,[dialect(xml),space(remove)]),
         sub_term(element(divisions,_,['6']),Doc),sub_term(element(beats,_,['3']),Doc),
         sub_term(element('beat-type',_,['4']),Doc),
         findall(X,sub_term(element('time-modification',_,X),Doc),Mods),length(Mods,3),
         findall(T,sub_term(element(tuplet,[type=T],_),Doc),[start,stop]),
         sub_term(element(backup,_,[element(duration,_,['18'])]),Doc),
         sub_term(element(dot,_,[]),Doc)), delete_file(File)).
test(rejects_incomplete_triplet_without_overwriting) :-
    tmp_file_stream(text,File,S),write(S,untouched),close(S),
    setup_call_cleanup(true,
        (\+ write_triple_musicxml([[[note([c,0,4],triplet_eighth,none),
                                       note([d,0,4],triplet_eighth,none),
                                       note([e,0,4],quarter,none)]]],File,guitar),
         read_file_to_string(File,Text,[]),Text=="untouched"),delete_file(File)).
test(triple_solutions_are_labeled_and_repeat_independently, [nondet]) :-
    Cantus = [[c,0,4],[d,0,4]],
    A = [[note([e,0,4],dotted_half,none)],[note([f,0,4],dotted_half,none)]],
    B = [[note([g,0,4],dotted_half,none)],[note([a,0,4],dotted_half,none)]],
    tmp_file_stream(text,File,S), close(S),
    setup_call_cleanup(true,
        (write_triple_solutions_xml(Cantus,[A,B],above,File,piano),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(N,sub_term(element(measure,[number=N],_),Doc),['1','2','3','4']),
         findall(W,sub_term(element(words,_,[W]),Doc),['Solution 1','Solution 2']),
         findall(Attributes,sub_term(element(repeat,Attributes,_),Doc),Directions),
         maplist(repeat_direction,Directions,[forward,backward,forward,backward]),
         forall(member(Attributes,Directions),
                (memberchk(direction=backward,Attributes) -> memberchk(times='2',Attributes) ; true)),
         sub_term(element(measure,[number='2'],M2),Doc),
         member(element(barline,[location=right],_),M2),
         sub_term(element(measure,[number='3'],M3),Doc),
         member(element(barline,[location=left],_),M3),
         findall(X,sub_term(element(backup,_,[element(duration,_,[X])]),Doc),['18','18','18','18'])),
        delete_file(File)).
repeat_direction(Attributes,Direction) :- memberchk(direction=Direction,Attributes).
test(triple_solutions_validate_before_overwriting) :-
    tmp_file_stream(text,File,S), write(S,untouched), close(S),
    setup_call_cleanup(true,
        (\+ write_triple_solutions_xml([[c,0,4],[d,0,4]],
              [[[note([e,0,4],dotted_half,none)]]],above,File,piano),
         read_file_to_string(File,Text,[]), Text=="untouched"),
        delete_file(File)).
test(triple_solutions_below_keeps_cantus_on_upper_staff, [nondet]) :-
    Cantus = [[c,0,4]], P = [[note([g,0,3],dotted_half,none)]],
    tmp_file_stream(text,File,S), close(S),
    setup_call_cleanup(true,
        (write_triple_solutions_xml(Cantus,[P],below,File,piano),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(Step-Voice,
            (sub_term(element(note,_,Content),Doc),member(element(voice,_,[Voice]),Content),
             member(element(pitch,_,Pitch),Content),member(element(step,_,[Step]),Pitch)),
            ['C'-'1','G'-'2'])),
        delete_file(File)).
test(triple_pairs_export_different_cantuses_and_positions, [nondet]) :-
    C1=[[c,0,4],[d,0,4]],
    P1=[[note([e,0,4],dotted_half,none)],[note([f,0,4],dotted_half,none)]],
    C2=[[g,0,4]], P2=[[note([e,0,4],dotted_half,none)]],
    tmp_file_stream(text,File,S), close(S),
    setup_call_cleanup(true,
        (write_triple_counterpoint_pairs_xml([pair('First & test',C1,P1,above),
                                               pair('Second',C2,P2,below)],File,piano),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(W,sub_term(element(words,_,[W]),Doc),['First & test','Second']),
         findall(N,sub_term(element(measure,[number=N],_),Doc),['1','2','3']),
         findall(Attrs,sub_term(element(repeat,Attrs,_),Doc),Repeats),
         maplist(repeat_direction,Repeats,[forward,backward,forward,backward]),
         sub_term(element(measure,[number='3'],Content),Doc),
         findall(Step-Voice,
            (member(element(note,_,N),Content),member(element(voice,_,[Voice]),N),
             member(element(pitch,_,Pitch),N),member(element(step,_,[Step]),Pitch)),
            ['G'-'1','E'-'2'])),
        delete_file(File)).
test(triple_pairs_validate_before_overwrite) :-
    tmp_file_stream(text,File,S), write(S,untouched), close(S),
    setup_call_cleanup(true,
        (\+ write_triple_counterpoint_pairs_xml(
              [pair('Bad',[[c,0,4]],[[note([e,0,4],quarter,none)]],above)],File,piano),
         read_file_to_string(File,Text,[]), Text=="untouched"),
        delete_file(File)).
test(labeled_isometric_lines_have_independent_repeats, [nondet]) :-
    Lines = [line('Peak C & D',[[c,0,4],[d,0,4]]),line('Trough < A',[[a,0,3]])],
    tmp_file_stream(text,File,S), close(S),
    setup_call_cleanup(true,
        (write_triple_labeled_lines_xml(Lines,File,single),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(W,sub_term(element(words,_,[W]),Doc),['Peak C & D','Trough < A']),
         findall(Attributes,sub_term(element(repeat,Attributes,_),Doc),Repeats),
         maplist(repeat_direction,Repeats,[forward,backward,forward,backward]),
         findall(N,sub_term(element(measure,[number=N],_),Doc),['1','2','3']),
         findall(D,sub_term(element(dot,_,D),Doc),[[],[],[]])),
        delete_file(File)).
test(labeled_isometric_lines_validate_before_overwriting) :-
    tmp_file_stream(text,File,S), write(S,untouched), close(S),
    setup_call_cleanup(true,
        (\+ write_triple_labeled_lines_xml([line('Bad',[[c,0,10]])],File,single),
         read_file_to_string(File,Text,[]), Text=="untouched"),
        delete_file(File)).
:- end_tests(triple_meter).
