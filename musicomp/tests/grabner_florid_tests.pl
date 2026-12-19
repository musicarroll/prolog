:- begin_tests(grabner_florid).
:- use_module('../florid_rules.pl').
:- use_module('../musicxml.pl').
:- use_module('../grabner_examples.pl').
:- use_module(library(sgml)).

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

test(grabner_cadence_export_preserves_reattack_and_rhythm, [nondet]) :-
    grabner_50_cadence(Upper,Lower),
    tmp_file_stream(text,File,Stream), close(Stream),
    setup_call_cleanup(true,
        (write_event_counterpoint_xml(Upper,Lower,File,guitar),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         sub_term(element(divisions,_,['2']),Doc),
         sub_term(element(measure,[number='1'],Children),Doc),
         include(is_voice_one,Children,UpperNotes),
         UpperNotes = [element(note,_,First),element(note,_,Second)],
         member(element(duration,_,['6']),First), member(element(dot,_,[]),First),
         member(element(duration,_,['2']),Second),
         member(element(pitch,_,Pitch),First), member(element(pitch,_,Pitch),Second),
         \+ member(element(tie,_,_),First), \+ member(element(tie,_,_),Second),
         include(is_voice_two,Children,LowerNotes),
         findall(D,(member(element(note,_,N),LowerNotes),member(element(duration,_,[D]),N)),
                 ['2','2','4']),
         findall(S,(member(element(note,_,N),LowerNotes),
                    member(element(pitch,_,PitchChildren),N),
                    member(element(step,_,[S]),PitchChildren)), ['G','F','D']),
         member(element(backup,_,[element(duration,_,['8'])]),Children)),
        delete_file(File)).
is_voice_one(element(note,_,Children)) :- memberchk(element(voice,_,['1']),Children).
is_voice_two(element(note,_,Children)) :- memberchk(element(voice,_,['2']),Children).

test(event_writer_rejects_incomplete_measure_without_overwrite) :-
    tmp_file_stream(text,File,Stream), write(Stream,untouched), close(Stream),
    setup_call_cleanup(true,
        (\+ write_event_counterpoint_xml([[note([c,0,4],quarter,none)]],
                                        [[note([c,0,4],whole,none)]],File,single),
         read_file_to_string(File,Text,[]), Text == "untouched"), delete_file(File)).

test(event_writer_preserves_ties, [nondet]) :-
    Upper = [[note([c,0,5],whole,none)],[note([d,0,5],whole,none)]],
    Lower = [[note([g,0,4],half,none),note([a,0,4],half,start)],
             [note([a,0,4],half,stop),note([g,0,4],half,none)]],
    tmp_file_stream(text,File,Stream), close(Stream),
    setup_call_cleanup(true,
        (write_event_counterpoint_xml(Upper,Lower,File,single),
         load_structure(File,Doc,[dialect(xml),space(remove)]),
         findall(T,sub_term(element(tie,[type=T],_),Doc),[start,stop]),
         findall(T,sub_term(element(tied,[type=T],_),Doc),[start,stop])),
        delete_file(File)).
test(event_writer_rejects_dangling_tie, [fail]) :-
    write_event_counterpoint_xml([[note([c,0,4],whole,start)]],
                                [[note([e,0,4],whole,none)]],
                                '/tmp/unused-rhythmic.xml',single).

:- end_tests(grabner_florid).
