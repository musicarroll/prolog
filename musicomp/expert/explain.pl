:- ensure_loaded('analyze.pl').

% Evaluate one proposed counterpoint replacement in the full passage. The
% resulting report is partial and is not a generator trace or validity proof.
expert_evaluate_replacement(Cantus,Counterpoint,Position,Measure,Note,Result) :-
    expert_evaluate_replacement_context(unknown,Cantus,Counterpoint,Position,Measure,Note,Result).
expert_evaluate_replacement(Scale,Cantus,Counterpoint,Position,Measure,Note,Result) :-
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_evaluate_replacement_context(Scale,Cantus,Counterpoint,Position,Measure,Note,Result).

expert_evaluate_replacement_context(Scale,Cantus,Counterpoint,Position,Measure,Note,Result) :-
    expert_context_analyze(Scale,Cantus,Counterpoint,Position,Before),
    must_be(integer,Measure), length(Counterpoint,Length),
    ( between(1,Length,Measure) -> true
    ; domain_error(counterpoint_measure,Measure) ),
    ( ground(Note) -> true ; instantiation_error(Note) ), expert_valid_note(Note),
    nth1(Measure,Counterpoint,Original,Remaining),
    nth1(Measure,Revised,Note,Remaining),
    expert_context_analyze(Scale,Cantus,Revised,Position,After),
    maplist(expert_explained_finding,After.findings,Explanations),
    Result = evaluation{coverage:partial,measure:Measure,original:Original,
                        replacement:Note,counterpoint:Revised,
                        before:Before,after:After,explanations:Explanations}.

expert_context_analyze(unknown,C,P,Position,Report) :- !, expert_analyze(C,P,Position,Report).
expert_context_analyze(Scale,C,P,Position,Report) :- expert_analyze(Scale,C,P,Position,Report).

expert_explained_finding(Finding,explanation{finding:Finding,text:Text}) :-
    expert_explain_finding(Finding,Text).

% Describes only recorded findings, never whether the generator considered a
% candidate or whether a passage passes rules outside this catalog.
expert_explain_finding(F,Text) :-
    get_dict(rule,F,Rule), expert_finding_text(Rule,F,Text).
expert_finding_text(voice_spacing,F,Text) :-
    F.measures=[I], expert_pitch_text(F.cantus,C), expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: cantus ~w and counterpoint ~w span ~d semitones; the limit is ~d.',
           [I,C,P,F.interval_semitones,F.limit]).
expert_finding_text(melodic_range,F,Text) :-
    format(atom(Text),'The counterpoint spans ~d semitones; the existing profile permits at most ~d.',
           [F.interval_semitones,F.limit]).
expert_finding_text(melodic_extreme,F,Text) :-
    maplist(expert_pitch_text,F.notes,Notes),
    format(atom(Text),'The counterpoint’s ~w sounding pitch occurs at measures ~w (~w); only a single occurrence or the same pitch at both endpoints is allowed.',
           [F.kind,F.measures,Notes]).
expert_finding_text(shared_extreme_measure,F,Text) :-
    expert_pitch_text(F.cantus_note,C), expert_pitch_text(F.counterpoint_note,P),
    format(atom(Text),'Both voices reach their ~w point in measure(s) ~w (cantus ~w; counterpoint ~w). The existing generator prefers different measures, but permits this alternative.',
           [F.kind,F.measures,C,P]).
expert_finding_text(shared_voice_extreme,F,Text) :-
    expert_pitch_text(F.cantus_note,C), expert_pitch_text(F.counterpoint_note,P),
    format(atom(Text),'The voices share their ~w sounding pitch: cantus ~w in measures ~w, counterpoint ~w in measures ~w; the existing profile requires different extremes.',
           [F.kind,C,F.cantus_measures,P,F.counterpoint_measures]).
expert_finding_text(leading_tone_doubling,F,Text) :-
    F.measures=[I], expert_pitch_text(F.root,Root), expert_pitch_text(F.cantus,C),
    expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: cantus ~w is a semitone below tonic ~w and is doubled by ~w at a unison or octave.',[I,C,Root,P]).
expert_finding_text(scale_membership,F,Text) :-
    F.measures=[I], expert_pitch_text(F.note,N), expert_pitch_text(F.root,R),
    format(atom(Text),'Measure ~d: ~w note ~w is outside the ~w scale on ~w under the existing ~w-position rule.',
           [I,F.voice,N,F.scale,R,F.place]).
expert_finding_text(scale_direction,F,Text) :-
    F.measures=[I,J], maplist(expert_pitch_text,F.notes,[A,B]),
    format(atom(Text),'Measures ~d–~d: ~w moves from ~w to ~w; the arrival form does not follow the ~w directional rule.',
           [I,J,F.voice,A,B,F.scale]).
expert_finding_text(melodic_interval,F,Text) :-
    F.measures=[I,J], maplist(expert_pitch_text,F.counterpoint,[A,B]),
    ( F.reason==repetition ->
        format(atom(Text),'Measures ~d–~d: counterpoint repeats ~w; the existing first-species profile disallows repeated notes.',[I,J,A])
    ; F.reason==descending_minor_sixth ->
        format(atom(Text),'Measures ~d–~d: counterpoint descends from ~w to ~w by eight semitones; this profile permits the minor sixth only upward.',[I,J,A,B])
    ; format(atom(Text),'Measures ~d–~d: counterpoint moves from ~w to ~w by ~d semitones, an interval not permitted by the existing first-species profile.',
             [I,J,A,B,F.interval_semitones]) ).
expert_finding_text(leap_recovery,F,Text) :-
    F.measures=[I,J,K], maplist(expert_pitch_text,F.counterpoint,[A,B,C]),
    format(atom(Text),'Measures ~d–~d–~d: after ~w to ~w (~d semitones), the motion to ~w (~d semitones) is not an opposite step.',
           [I,J,K,A,B,F.leap_semitones,C,F.recovery_semitones]).
expert_finding_text(mostly_stepwise,F,Text) :-
    format(atom(Text),'The counterpoint has ~d of ~d intervals at most two semitones; the existing profile requires more than half. Repetitions count here but are checked separately.',
           [F.step_count,F.interval_count]).
expert_finding_text(vertical_consonance,F,Text) :-
    F.measures=[I], expert_pitch_text(F.cantus,C), expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: cantus ~w and counterpoint ~w form a dissonant sounding interval of ~d semitones.',
           [I,C,P,F.interval_semitones]).
expert_finding_text(boundary_interval,F,Text) :-
    F.measures=[I], expert_pitch_text(F.cantus,C), expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: the ~w interval from ~w to ~w is ~d semitones; the existing ~w-counterpoint profile permits distances ~w here.',
           [I,F.place,C,P,F.interval_semitones,F.position,F.allowed]).
expert_finding_text(cantus_cadence,F,Text) :-
    F.measures=[I,J], expert_pitch_text(F.root,Root),
    maplist(expert_pitch_text,F.cantus,[Before,Final]),
    ( F.tonic_match==true -> Tonic='returns to its starting pitch'
    ; Tonic='does not return to its starting sounding pitch' ),
    ( F.stepwise==true -> Step='approaches by step'
    ; Step='does not approach by a semitone or whole tone' ),
    format(atom(Text),'Measures ~d–~d: cantus ~w to ~w, starting pitch ~w; it ~w and ~w.',
           [I,J,Before,Final,Root,Tonic,Step]).
expert_finding_text(cadential_approach,F,Text) :-
    F.measures=[I,J], maplist(expert_pitch_text,F.cantus,[C1,C2]),
    maplist(expert_pitch_text,F.counterpoint,[P1,P2]),
    findall(Reason,expert_cadence_reason(F,Reason),Reasons),
    atomic_list_concat(Reasons,'; ',Description),
    format(atom(Text),'Measures ~d–~d: cantus ~w to ~w and counterpoint ~w to ~w do not meet the existing cadential rule: ~w.',
           [I,J,C1,C2,P1,P2,Description]).
expert_finding_text(voice_crossing,F,Text) :-
    F.measures=[I], expert_pitch_text(F.cantus,C), expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: counterpoint ~w crosses the cantus ~w; it is required to stay ~w.',
           [I,P,C,F.position]).
expert_finding_text(interior_unison,F,Text) :-
    F.measures=[I], expert_pitch_text(F.cantus,C), expert_pitch_text(F.counterpoint,P),
    format(atom(Text),'Measure ~d: cantus ~w and counterpoint ~w sound in unison; the existing first-species profile forbids interior unisons.',[I,C,P]).
expert_finding_text(parallel_perfect,F,Text) :-
    F.measures=[I,J], ( F.interval_class=:=7 -> Interval='perfect fifths' ; Interval='unisons or octaves' ),
    maplist(expert_pitch_text,F.cantus,[C1,C2]), maplist(expert_pitch_text,F.counterpoint,[P1,P2]),
    format(atom(Text),'Measures ~d–~d: ~w–~w followed by ~w–~w creates parallel ~w in similar motion.',
           [I,J,C1,P1,C2,P2,Interval]).
expert_finding_text(direct_perfect,F,Text) :-
    F.measures=[I,J], ( F.interval_class=:=7 -> Interval='a perfect fifth or an octave compound'
                       ; Interval='a unison or octave-equivalent interval' ),
    maplist(expert_pitch_text,F.cantus,[C1,C2]), maplist(expert_pitch_text,F.counterpoint,[P1,P2]),
    format(atom(Text),'Measures ~d–~d: the cantus moves ~w to ~w and the counterpoint moves ~w to ~w; similar motion arrives at ~w.',
           [I,J,C1,C2,P1,P2,Interval]).
expert_finding_text(voice_overlap,F,Text) :-
    F.measures=[I,J], maplist(expert_pitch_text,F.cantus,[C1,C2]),
    maplist(expert_pitch_text,F.counterpoint,[P1,P2]),
    ( F.cantus_overlaps==true, F.counterpoint_overlaps==true ->
        Reason='both voices move beyond the other voice’s previous pitch'
    ; F.cantus_overlaps==true ->
        Reason='the cantus moves beyond the counterpoint’s previous pitch'
    ; Reason='the counterpoint moves beyond the cantus’s previous pitch' ),
    format(atom(Text),'Measures ~d–~d: cantus ~w to ~w; counterpoint ~w to ~w. Under the existing first-species transition rule, ~w.',
           [I,J,C1,C2,P1,P2,Reason]).
expert_finding_text(contrary_motion,F,Text) :-
    F.measures=[I,J], maplist(expert_pitch_text,F.cantus,[C1,C2]),
    maplist(expert_pitch_text,F.counterpoint,[P1,P2]),
    format(atom(Text),'Measures ~d–~d: the cantus moves ~w to ~w while the counterpoint moves ~w to ~w, producing contrary motion.',
           [I,J,C1,C2,P1,P2]).
expert_finding_text(parallel_imperfect_run,F,Text) :-
    maplist(expert_pitch_text,F.cantus,C), maplist(expert_pitch_text,F.counterpoint,P),
    format(atom(Text),'Measures ~w: successive ~w intervals follow similar motion (cantus ~w; counterpoint ~w). The run incurs a preference penalty of ~d.',
           [F.measures,F.interval_kind,C,P,F.penalty]).

expert_cadence_reason(F,'the counterpoint does not move by a semitone or whole tone') :- F.counterpoint_step==false.
expert_cadence_reason(F,'the voices do not move in contrary motion') :- F.contrary==false.
expert_cadence_reason(F,Reason) :-
    F.degrees_match==false,
    format(atom(Reason),'the semitone scale-degree pattern ~w is not among the supported patterns',[F.degrees]).

expert_pitch_text([Name,Acc,Oct],Text) :-
    upcase_atom(Name,Letter), ( Acc=:=1 -> Suffix='#' ; Acc=:= -1 -> Suffix='b' ; Suffix='' ),
    format(atom(Text),'~w~w~d',[Letter,Suffix,Oct]).

% Explain only fields captured while returning a generated candidate.
expert_explain_provenance(Trace,Text) :-
    get_dict(source,Trace,Source), expert_provenance_text(Source,Trace,Text).
expert_provenance_text(sampled_contour,Trace,Text) :-
    ( Trace.curve==up -> Kind=peak ; Kind=trough ),
    ( Trace.target_verified==true -> Outcome='was met' ; Outcome='was not met' ),
    Percent is Trace.bias*100,
    ( Trace.trial_stage==zero_parallel_penalty ->
        Stage='The bounded trial also required zero parallel-imperfect penalties.'
    ; Trace.trial_stage==target_only ->
        Stage='The target-only trial did not require zero parallel-imperfect penalties.'
    ; Stage='The trial preference stage was not recorded.' ),
    ( Trace.extreme_measure_relation==separate -> Extrema='The voices reach corresponding extremes in different measures.'
    ; Extrema='At least one pair of corresponding extremes shares a measure.' ),
    format(atom(Text),'Randomized attempt ~d sought a ~w in measure ~d; the target ~w. The direction-first bias was ~1f%. The drawn opening was ~d semitones; the resulting opening was ~d semitones. ~w ~w',
           [Trace.sample_attempt,Kind,Trace.target_measure,Outcome,Percent,
            Trace.opening_drawn,Trace.opening_realized,Stage,Extrema]).
expert_provenance_text(ordered_search,Trace,Text) :-
    ( Trace.extreme_measure_phase==separate -> Phase='different-measure extremes'
    ; Trace.extreme_measure_phase==shared_measure -> Phase='shared-measure extremes'
    ; Phase='an unspecified extreme-measure phase' ),
    format(atom(Text),'The candidate came from the ordered search (~w), using the ~d-semitone opening stream. A per-candidate contour target is not recorded for this stage.',
           [Phase,Trace.opening_stream]).
expert_provenance_text(unavailable,_,
    'Search provenance was unavailable for this candidate.').
expert_provenance_text(scoped_exception_search,_,
    'The candidate came from the ordered search with explicitly scoped exception permissions. Applied exceptions are listed separately.').
