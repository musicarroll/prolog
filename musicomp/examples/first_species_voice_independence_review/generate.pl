:- ensure_loaded('../../expert/search.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

% Four fixed examples make this review reproducible; D is the earlier UI example.
review_cantus([[c,0,4],[b,0,3],[c,0,4],[d,0,4],
               [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
review_line(a, [[c,0,5],[d,0,5],[a,0,4],[b,0,4],
                [a,0,4],[g,0,4],[b,0,4],[c,0,5]]).
review_line(b, [[g,0,4],[d,0,5],[c,0,5],[b,0,4],
                [a,0,4],[g,0,4],[f,0,4],[g,0,4]]).
review_line(c, [[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                [a,0,4],[g,0,4],[f,0,4],[g,0,4]]).
review_line(d, [[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                [e,0,4],[g,0,4],[b,0,4],[c,0,5]]).

whole_bar(Note,[note(Note,whole,none)]).
main :-
    source_file(main, Source), file_directory_name(Source, Directory),
    review_cantus(Cantus), maplist(whole_bar,Cantus,CantusBars),
    forall(review_line(Label, Counterpoint),
        ( once(first_species_base(major,Cantus,above,Counterpoint)),
          once(counterpoint_extreme_relation(Cantus,first,Counterpoint,_)),
          voice_preference_penalty(parallel_imperfects,Cantus,first,Counterpoint,Penalty),
          maplist(whole_bar,Counterpoint,CounterBars),
          format(atom(Name),'~w.musicxml',[Label]), directory_file_path(Directory,Name,Path),
          write_event_counterpoint_xml(CounterBars,CantusBars,Path,piano),
          format('Example ~w: parallel-imperfect penalty ~d~n',[Label,Penalty]),
          maplist(writeln,Counterpoint) )),
    halt.
