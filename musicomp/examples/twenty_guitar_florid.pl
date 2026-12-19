:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    comparison_specs(Specs),
    findall(pair(Label,Cantus,Counterpoint,above),
        (nth1(Number,Specs,Spec),
         ( once(comparison_pair(Number,Spec,Label,Cantus,Counterpoint)) -> true
         ; format(user_error,'No florid solution found for pair ~d.~n',[Number]), fail )),Pairs),
    length(Pairs,20),
    File='examples/triple_review/twenty_guitar_cantus_florid_tenth.xml',
    write_triple_counterpoint_pairs_xml(Pairs,File,guitar),
    format('Wrote ~w~n',[File]),
    forall(member(pair(Label,Cantus,Counterpoint,_),Pairs),
        (format('~n~w~nCantus:~n',[Label]),maplist(writeln,Cantus),
         writeln('Counterpoint:'),maplist(writeln,Counterpoint))).

% Same C-major peak/trough specifications as the guitar-isometric comparison.
comparison_specs([
    up-[f,0,4]-4, up-[f,0,4]-6, up-[g,0,4]-4, up-[g,0,4]-6,
    up-[a,0,4]-4, up-[a,0,4]-6, up-[b,0,4]-5, up-[b,0,4]-6,
    up-[c,0,5]-4, up-[c,0,5]-5, down-[g,0,3]-4, down-[g,0,3]-6,
    down-[f,0,3]-4, down-[f,0,3]-6, down-[e,0,3]-4, down-[e,0,3]-6,
    down-[d,0,3]-4, down-[d,0,3]-6, down-[a,0,3]-4, down-[a,0,3]-6
]).

comparison_pair(Number,Direction-Extreme-Measure,Label,Cantus,Counterpoint) :-
    format(user_error,'Generating pair ~d/20...~n',[Number]),
    comparison_source_rank(Number,Rank),
    once(findnsols(Rank,Line-Tuning,
        (length(Line,10),
         isometric_phrase_extreme_guitar(major,[c,0,4],Direction,Extreme,Measure,Line,Tuning),
         comparison_arc(Direction,Extreme,Line)),Candidates)),
    length(Candidates,Rank), last(Candidates,Cantus-Tuning),
    ( Tuning=standard -> Low=40, TuningText='standard tuning'
    ; Low=38, TuningText='drop D' ),
    comparison_openings(Number,Openings),
    once((member(Opening,Openings),
          catch(call_with_time_limit(25,
              comparison_counterpoint(Number,Cantus,Low,Opening,Counterpoint)),
              time_limit_exceeded,fail))),
    ( Direction=up -> Kind=peak ; Kind=trough ),
    comparison_pitch_label(Extreme,ExtremeName),
    format(atom(Label),'Solution ~d: C major, ~w ~w in measure ~d (~w)',
           [Number,Kind,ExtremeName,Measure,TuningText]),
    format(user_error,'  selected opening ~d.~n',[Opening]).

% Alternatives retain the selected extreme while making florid search practical.
comparison_source_rank(4,4) :- !.
comparison_source_rank(10,4) :- !.
comparison_source_rank(19,2) :- !.
comparison_source_rank(_,1).
comparison_openings(Number,[12,0,7]) :- memberchk(Number,[3,4,5,6,7,8,9,10,15,20]), !.
comparison_openings(Number,[7,0,12]) :- memberchk(Number,[12,19]), !.
comparison_openings(_,[0,12,7]).
comparison_arc(down,[a,0,3],_) :- !.
comparison_arc(Direction,_,Line) :-
    maplist(note_value,Line,Values),
    ( Direction=up -> min_list(Values,48) ; max_list(Values,48) ).
comparison_counterpoint(Number,Cantus,Low,Opening,Counterpoint) :-
    ( nb_current(musicomp_forced_opening,Old) -> Previous=some(Old) ; Previous=none ),
    setup_call_cleanup(nb_setval(musicomp_forced_opening,Opening),
        once(comparison_florid_candidate(Number,Cantus,Low,Counterpoint)),
        comparison_restore_opening(Previous)).
% Include some prepared suspensions for review; use an untied alternative if
% a suitable suspension is not found within the bounded preference search.
comparison_florid_candidate(Number,Cantus,Low,Counterpoint) :-
    ( memberchk(Number,[1,4,9,12,16,18]),
      call_with_inference_limit(
          once((triple_florid_generate(stepwise,major,Cantus,above,Counterpoint),
                triple_florid_different_triplet_levels(Counterpoint),
                comparison_counterpoint_range(Low,Counterpoint))),
          5000000,Status), Status\==inference_limit_exceeded
    ; triple_counterpoint(major,Cantus,above,florid,Counterpoint),
      comparison_counterpoint_range(Low,Counterpoint) ).
comparison_counterpoint_range(Low,Counterpoint) :-
    forall((member(Bar,Counterpoint),member(note(Note,_,_),Bar)),
           isometric_note_within(Low,88,Note)).
comparison_restore_opening(some(Old)) :- nb_setval(musicomp_forced_opening,Old).
comparison_restore_opening(none) :- nb_delete(musicomp_forced_opening).
comparison_pitch_label([Name,Acc,Oct],Label) :-
    upcase_atom(Name,Upper), ( Acc=:=1 -> Suffix='#' ; Suffix='' ),
    format(atom(Label),'~w~w~d',[Upper,Suffix,Oct]).
