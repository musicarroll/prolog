:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    example_specs(Specs),
    findall(line(Label,Line),
            (nth1(Number,Specs,Spec),example_line(Number,Spec,Label,Line)),Lines),
    length(Lines,20),
    File = 'examples/triple_review/twenty_isometric_extremes.xml',
    write_triple_labeled_lines_xml(Lines,File,single),
    format('Wrote ~w~n',[File]),
    forall(member(line(Label,Line),Lines),
           (format('~n~w~n',[Label]),maplist(writeln,Line))).

% Fixed C-major tonic and ten-measure length; each extreme/location pair is
% distinct. Each pair provides a comparison at two interior positions.
example_specs([
    up-[f,0,4]-4, up-[f,0,4]-6,
    up-[g,0,4]-4, up-[g,0,4]-6,
    up-[a,0,4]-4, up-[a,0,4]-6,
    up-[b,0,4]-5, up-[b,0,4]-6,
    up-[c,0,5]-4, up-[c,0,5]-5,
    down-[g,0,3]-4, down-[g,0,3]-6,
    down-[f,0,3]-4, down-[f,0,3]-6,
    down-[e,0,3]-4, down-[e,0,3]-6,
    down-[d,0,3]-4, down-[d,0,3]-6,
    down-[c,0,3]-4, down-[c,0,3]-6
]).

example_line(Number,Direction-Extreme-Measure,Label,Line) :-
    length(Line,10),
    once((isometric_phrase_extreme(major,[c,0,4],Direction,Extreme,Measure,Line),
          maplist(note_value,Line,Values),
          ( Direction=up -> min_list(Values,48) ; max_list(Values,48) ))),
    ( Direction=up -> Kind=peak ; Kind=trough ), pitch_label(Extreme,ExtremeName),
    format(atom(Label),'Solution ~d: C major, ~w ~w in measure ~d',
           [Number,Kind,ExtremeName,Measure]).

pitch_label([Name,Acc,Oct],Label) :-
    upcase_atom(Name,Upper), ( Acc=:=1 -> Suffix='#' ; Suffix='' ),
    format(atom(Label),'~w~w~d',[Upper,Suffix,Oct]).
