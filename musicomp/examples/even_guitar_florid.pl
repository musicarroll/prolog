:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

% Written pitches sound one octave lower in the guitar score.
main :-
    make_directory_path('examples/florid_review'),
    Specs = [peak_f4-up-[f,0,4]-4, peak_g4-up-[g,0,4]-6,
             peak_a4-up-[a,0,4]-4, trough_g3-down-[g,0,3]-4,
             trough_f3-down-[f,0,3]-6, trough_e3-down-[e,0,3]-4],
    maplist(make_example, Specs).

make_example(Name-Direction-Extreme-Measure) :-
    format('Generating ~w...~n', [Name]),
    once((length(Cantus,10),
          isometric_phrase_extreme_guitar(major,[c,0,4],Direction,Extreme,Measure,Cantus,standard),
          member(Opening,[0,12,7]),
          setup_call_cleanup(nb_setval(musicomp_forced_opening,Opening),
              call_with_inference_limit(
                  once((fifth_species_base(major,Cantus,above,Counterpoint),
                        voice_preference_penalty(interior_unison,Cantus,fifth,Counterpoint,0),
                        forall((member(Bar,Counterpoint),member(note(P,_,_),Bar)),
                               fifth_pitch_in_range(40,88,P)))),
                  300000,Status),
              nb_delete(musicomp_forced_opening)),
          Status \== inference_limit_exceeded)),
    format(atom(File),'examples/florid_review/even_guitar_~w.xml',[Name]),
    format(atom(Title),'C major: ~w, measure ~d',[Name,Measure]),
    write_fifth_species_xml(Cantus,Counterpoint,above,File,guitar,Title),
    format('Wrote ~w~nCantus: ~w~nCounterpoint: ~w~n',[File,Cantus,Counterpoint]).
