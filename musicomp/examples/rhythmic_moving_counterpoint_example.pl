:- ensure_loaded('../musicomp.pl').
:- initialization(main,main).
main :-
 C = [[note([c,0,4],whole,none)],
      [note([b,0,3],dotted_half,none),note([b,0,3],quarter,none)],
      [note([c,0,4],whole,none)],
      [note([d,0,4],quarter,none),note([e,0,4],quarter,none),note([f,0,4],half,none)],
      [note([c,0,4],whole,none)],[note([e,0,4],whole,none)],
      [note([d,0,4],whole,none)],[note([c,0,4],whole,none)]],
 set_random(seed(42)),
 once((fifth_species_rhythmic_guitar(major,C,above,P),
       rhythmic_interior_unison_penalty(C,P,0),
       nth0(3,P,Bar), Bar = [note(_,quarter,none),note(A,eighth,none),note(B,eighth,none),note(_,half,_)],
       \+ third_consonant([e,0,4],A), third_consonant([e,0,4],B))),
 write_fifth_species_rhythmic_xml(C,P,above,'examples/florid_review/cantus_passing_counterpoint_moves.xml',guitar),
 writeln('Cantus:'), maplist(writeln,C),
 writeln('Counterpoint:'), maplist(writeln,P).
