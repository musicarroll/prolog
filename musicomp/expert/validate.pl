:- ensure_loaded('search.pl').

% Check a fully specified passage against the existing first-species engine.
% This is separate from the partial, location-aware explanation catalog.
% Sounding-pitch acceptance canonicalizes the counterpoint; exact acceptance
% also requires the generator's spelling. Neither checks other traditions or
% the separate isometric cantus-melody rules.
expert_validate(Scale,Cantus,Counterpoint,Position,Validation) :-
    expert_analyze(Scale,Cantus,Counterpoint,Position,Report),
    maplist(canonical_note,Counterpoint,Canonical),
    expert_search_keys(Keys), maplist(expert_save_key,Keys,Saved),
    setup_call_cleanup(maplist(expert_clear_key,Keys),
        ( expert_profile_acceptance(Scale,Cantus,Canonical,Position,Sounding),
          ( Counterpoint == Canonical -> Exact=Sounding ; Exact=rejected ) ),
        ( maplist(expert_clear_key,Keys), maplist(expert_restore_key,Saved) )),
    ( Counterpoint == Canonical -> Spelling=canonical ; Spelling=noncanonical ),
    Validation=validation{profile:existing_first_species,
        sounding_pitch_result:Sounding,exact_generator_result:Exact,
        counterpoint_spelling:Spelling,analysis:Report}.

expert_profile_acceptance(Scale,Cantus,Counterpoint,Position,Result) :-
    ( once((first_species_base(Scale,Cantus,Position,Counterpoint),
            counterpoint_extreme_relation(Cantus,first,Counterpoint,_))) ->
        Result=accepted
    ; Result=rejected ).
