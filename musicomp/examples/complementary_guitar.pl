:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('../complementary_rhythm.pl').
:- ensure_loaded('guitar_diminution_counterpoint.pl').
:- use_module(library(filesex)).
:- initialization(complementary_main,main).

% Compare complete valid pairs for one fixed source, not changing the source
% while ranking. The bound makes this a sample, not a global optimum.
complementary_main :-
    make_directory_path('examples/florid_review'),
    Line = [[c,0,4],[b,0,3],[c,0,4],[f,0,4],
            [d,0,4],[e,0,4],[d,0,4],[c,0,4]],
    findnsols(8,Score-(Cantus-Counterpoint),
              distinct(Cantus-Counterpoint,
                       complementary_candidate(Line,Cantus,Counterpoint,Score)),Candidates),
    length(Candidates,Count), Count >= 3,
    keysort(Candidates,Ascending), reverse(Ascending,Ranked),
    format('Compared ~d pairs for source ~w~n',[Count,Line]),
    maplist(whole_bar,Line,Source),
    write_diminution_xml(Source,'examples/florid_review/complementary_source.xml',guitar,
                         'Isometric source for rhythm comparison'),
    forall((nth1(N,Ranked,Score-(Cantus-Counterpoint)), N =< 3),
           write_comparison(N,Score,Cantus,Counterpoint)).

complementary_candidate(Line,Cantus,Counterpoint,Score) :-
    florid_cantus(Line,Cantus), member(Opening,[12,7,0]),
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
        (nb_delete(musicomp_forced_opening), nb_delete(musicomp_rhythmic_cantus))),
    Status \== inference_limit_exceeded,
    complementary_rhythm_score(Cantus,Counterpoint,Score).

write_comparison(N,Score,Cantus,Counterpoint) :-
    format(atom(File),'examples/florid_review/complementary_pair_~d.xml',[N]),
    write_fifth_species_rhythmic_xml(Cantus,Counterpoint,above,File,guitar),
    format('Rank ~d: score ~d, ~w~nCantus: ~w~nCounterpoint: ~w~n',
           [N,Score,File,Cantus,Counterpoint]).
