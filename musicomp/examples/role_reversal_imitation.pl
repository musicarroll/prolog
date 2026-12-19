:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('florid_guitar_imitation.pl').
:- use_module(library(filesex)).
:- initialization(reversal_main,main).

% The upper voice leads first; the lower voice leads the contrasting theme.
% Each answer is an exact fifth away, followed by a two-measure appendix.
reversal_main :-
    make_directory_path('examples/imitation_review'),
    first_section(Upper1,Lower1),
    second_section(stepwise,Upper2,Lower2),
    write_work(stepwise,Upper1,Lower1,Upper2,Lower2),
    second_section(leaping,Upper3,Lower3),
    write_work(leaping,Upper1,Lower1,Upper3,Lower3).

first_section(Upper,Lower) :-
    T1=[[c,0,4],[d,0,4],[e,0,4]], T2=[[d,0,4],[e,0,4],[c,0,4]],
    I1=[[f,0,3],[g,0,3],[a,0,3]], I2=[[g,0,3],[a,0,3],[f,0,3]],
    maplist(transposed(-7),T1,I1), maplist(transposed(-7),T2,I2),
    three_notes(T1,Theme1), three_notes(T2,Theme2),
    three_notes(I1,Imit1), three_notes(I2,Imit2),
    neighbor_ornament([[d,0,4],[e,0,4],[c,0,4]],[d,0,4],Accomp1),
    neighbor_ornament([[b,0,3],[c,0,4],[a,0,3]],[b,0,3],Accomp2),
    response_ornament([[b,0,3],[c,0,4]],Response),
    two_notes([[g,0,3],[a,0,3]],Close),
    Upper=[Theme1,Theme2,Accomp1,Accomp2,Response,[note([c,0,4],whole,none)]],
    Lower=[[rest(whole)],[rest(whole)],Imit1,Imit2,Close,[note([f,0,3],whole,none)]].

second_section(Kind,Upper,Lower) :-
    second_material(Kind,T1,T2,I1,I2,A1,N1,A2,N2,Close,Final,Response,ResponseFinal),
    maplist(transposed(7),T1,I1), maplist(transposed(7),T2,I2),
    I1=[Final|_],
    three_notes(T1,Theme1), three_notes(T2,Theme2),
    three_notes(I1,Imit1), three_notes(I2,Imit2),
    neighbor_ornament(A1,N1,Accomp1), neighbor_ornament(A2,N2,Accomp2),
    two_notes(Close,CloseBar), response_ornament(Response,ResponseBar),
    Upper=[[rest(whole)],[rest(whole)],Imit1,Imit2,CloseBar,[note(Final,whole,none)]],
    Lower=[Theme1,Theme2,Accomp1,Accomp2,ResponseBar,[note(ResponseFinal,whole,none)]].

second_material(stepwise,
    [[f,0,3],[g,0,3],[a,0,3]], [[g,0,3],[f,0,3],[e,0,3]],
    [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[c,0,4],[b,0,3]],
    [[a,0,3],[b,0,3],[g,0,3]], [a,0,3],
    [[b,0,3],[a,0,3],[g,0,3]], [a,0,3],
    [[a,0,3],[d,0,4]], [c,0,4], [[f,0,3],[g,0,3]], [c,0,4]).
second_material(leaping,
    [[f,0,3],[a,0,3],[g,0,3]], [[e,0,3],[f,0,3],[g,0,3]],
    [[c,0,4],[e,0,4],[d,0,4]], [[b,0,3],[c,0,4],[d,0,4]],
    [[a,0,3],[c,0,4],[b,0,3]], [c,0,4],
    [[g,0,3],[a,0,3],[b,0,3]], [c,0,4],
    [[e,0,4],[d,0,4]], [c,0,4], [[c,0,4],[b,0,3]], [c,0,4]).

write_work(Name,Upper1,Lower1,Upper2,Lower2) :-
    midpoint_upper(Name,Upper1,AdjustedUpper1),
    append(AdjustedUpper1,Upper2,OriginalUpper), append(Lower1,Lower2,OriginalLower),
    maplist(octave_bar,OriginalUpper,Upper), maplist(octave_bar,OriginalLower,Lower),
    forall((member(Voice,[Upper,Lower]),member(Bar,Voice),member(note(P,_,_),Bar)),
           fifth_pitch_in_range(40,88,P)),
    append(UpperBefore,[[note([c,0,5],whole,none)]],Upper),
    append(LowerBefore,[[note([c,0,5],whole,none)]],Lower),
    checked_harmony(UpperBefore,LowerBefore),
    format(atom(File),'examples/imitation_review/guitar_role_reversal_~w.xml',[Name]),
    write_event_counterpoint_xml(Upper,Lower,File,guitar),
    format('Wrote ~w (12 measures).~n',[File]).

% At the stepwise midpoint, D over F replaces the original C over F.
midpoint_upper(stepwise,Upper,Adjusted) :-
    append(FirstFive,[[note([c,0,4],whole,none)]],Upper),
    append(FirstFive,[[note([d,0,4],whole,none)]],Adjusted).
midpoint_upper(leaping,Upper,Upper).

octave_bar(Bar,Raised) :- maplist(octave_event,Bar,Raised).
octave_event(rest(Duration),rest(Duration)).
octave_event(note([Name,Acc,Oct],Duration,Tie),note([Name,Acc,Next],Duration,Tie)) :-
    Next is Oct+1.
