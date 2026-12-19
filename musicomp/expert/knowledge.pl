% Initial catalog. Severity describes the existing first-species profile;
% the analyzer deliberately does not claim coverage of every existing rule.
expert_rule(parallel_perfect, hard,
    'Parallel perfect fifths or octaves',
    'Successive like perfect intervals in similar motion are prohibited.').
expert_rule(voice_crossing, hard,
    'Voice crossing',
    'The counterpoint must stay on the requested side of the cantus.').
expert_rule(interior_unison, hard,
    'Interior unison',
    'The existing first-species profile excludes interior unisons.').
expert_rule(contrary_motion, preference,
    'Contrary motion',
    'The voices move in opposite directions.').
expert_rule(parallel_imperfect_run, preference,
    'Extended parallel imperfect intervals',
    'A run of like thirds, sixths or tenths is penalized after three.').
expert_rule(direct_perfect, hard,
    'Similar motion into a perfect interval',
    'The existing first-species transition forbids similar motion into a perfect fifth, octave or unison.').
expert_rule(voice_overlap, hard,
    'Voice overlap',
    'The existing first-species transition checks each voice against the other voice’s previous pitch.').
expert_rule(vertical_consonance, hard,
    'Vertical consonance',
    'The existing first-species profile requires consonant sounding intervals.').
expert_rule(boundary_interval, hard,
    'Opening and final intervals',
    'The existing first-species profile restricts the opening and final intervals.').
expert_rule(cantus_cadence, hard,
    'Cantus endpoint and final step',
    'The cantus returns to its initial sounding pitch and approaches it by step.').
expert_rule(cadential_approach, hard,
    'Contrapuntal cadence',
    'The existing first-species profile uses specific contrary-step cadential patterns.').
expert_rule(melodic_interval, hard,
    'Permitted counterpoint intervals',
    'First-species counterpoint disallows repeated notes and certain melodic intervals; a minor sixth is permitted only upward.').
expert_rule(leap_recovery, hard,
    'Recovery after a leap',
    'After a counterpoint leap larger than a major third, the next motion must be an opposite step.').
expert_rule(mostly_stepwise, hard,
    'Mostly stepwise counterpoint',
    'More than half of the counterpoint intervals must be at most two semitones.').
expert_rule(voice_spacing, hard, 'Voice spacing',
    'The sounding pitches in a measure may span at most sixteen semitones.').
expert_rule(melodic_range, hard, 'Counterpoint range',
    'The counterpoint melody may span at most sixteen semitones.').
expert_rule(melodic_extreme, hard, 'Counterpoint extreme',
    'Each highest and lowest sounding pitch is unique, except for a matching pair at both endpoints.').
expert_rule(shared_voice_extreme, hard, 'Shared extreme pitch',
    'The two voices may not have the same highest or the same lowest sounding pitch.').
expert_rule(leading_tone_doubling, hard, 'Leading-tone doubling',
    'A cantus note one semitone below the tonic may not be doubled at the unison or octave.').
expert_rule(scale_membership, hard, 'Scale membership',
    'Notes must belong to the chosen scale, subject to the existing minor penultimate exception.').
expert_rule(scale_direction, hard, 'Melodic-minor direction',
    'The melodic-minor sixth and seventh forms follow the direction in which they are approached.').
expert_rule(shared_extreme_measure, preference, 'Extremes in the same measure',
    'The existing generator prefers the two voices to reach like extremes in different measures.').
