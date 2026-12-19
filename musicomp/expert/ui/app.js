'use strict';
const $ = id => document.getElementById(id);
const state = {revision: 0, busy: false, alternatives: [], pending: null, locks: [], cantusLocks: [], importedSource: null, exceptions: []};
const controls = ['analyze', 'generate', 'complete', 'try-note', 'export', 'keep-all', 'open-all', 'import-score', 'annotate-crossing', 'export-exceptions', 'import-exceptions', 'allow-exceptions'];

function pitch(text) {
  const match = /^([a-gA-G])([#b♯♭]?)([0-8])$/.exec(text.trim());
  if (!match) throw new Error(`“${text}” is not a pitch. Use C4, F#4, or Bb3.`);
  const accidental = match[2] === '#' || match[2] === '♯' ? 1 : match[2] === 'b' || match[2] === '♭' ? -1 : 0;
  const name=match[1].toLowerCase(), octave=Number(match[3]);
  const value=12*octave+({c:0,d:2,e:4,f:5,g:7,a:9,b:11})[name]+accidental;
  if (value<9 || value>96) throw new Error(`“${text}” is outside the supported piano range.`);
  return [name, accidental, octave];
}
function notes(value) {
  const tokens = value.trim().split(/[\s,]+/).filter(Boolean);
  if (tokens.length < 3 || tokens.length > 32) throw new Error('Enter between 3 and 32 notes per voice.');
  return tokens.map(pitch);
}
function pitchLabel(note) { return `${note[0].toUpperCase()}${note[1] === 1 ? '♯' : note[1] === -1 ? '♭' : ''}${note[2]}`; }
function pitchInput(note) { return `${note[0].toUpperCase()}${note[1] === 1 ? '#' : note[1] === -1 ? 'b' : ''}${note[2]}`; }
function clearImportedSource() { state.importedSource = null; $('import-details').hidden = true; }
function base(includeCounterpoint = true) {
  const out = {scale: $('scale').value, position: $('position').value, cantus: notes($('cantus').value)};
  if (includeCounterpoint) {
    out.counterpoint = notes($('counterpoint').value);
    if (out.cantus.length !== out.counterpoint.length) throw new Error('Both voices must have the same number of notes.');
  }
  return out;
}
function number(id, min, max, integer = false) {
  const value = $(id).valueAsNumber;
  if (!Number.isFinite(value) || value < min || value > max || (integer && !Number.isInteger(value)))
    throw new Error(`Please check the ${$(id).previousElementSibling.textContent.toLowerCase()} value.`);
  return value;
}
function status(message, error = false) { $('status').textContent = message; $('status').classList.toggle('error', error); }
function setBusy(value) {
  state.busy = value;
  controls.forEach(id => { $(id).disabled = value || (['export','complete','keep-all','open-all','annotate-crossing'].includes(id) && !!state.pending); });
  $('apply-note').disabled = value;
}
async function request(payload) {
  const response = await fetch('/api', {method:'POST', headers:{'Content-Type':'application/json'}, body:JSON.stringify(payload)});
  const data = await response.json();
  if (!response.ok || !data.ok) throw new Error(data.error || 'The request could not be completed.');
  return data;
}
async function run(action) {
  if (state.busy) return;
  const revision = state.revision;
  setBusy(true);
  try { await action(revision); }
  catch (error) { status(error.message || 'The request could not be completed.', true); }
  finally { setBusy(false); }
}
function renderPassage(cantus, counterpoint, preview = false) {
  const body = $('passage').tBodies[0]; body.replaceChildren();
  if (counterpoint.length && state.locks.length !== counterpoint.length) state.locks = counterpoint.map(() => true);
  if (cantus.length && state.cantusLocks.length !== cantus.length) state.cantusLocks = cantus.map(() => true);
  const voices = $('position').value === 'above' ? ['counterpoint', 'cantus'] : ['cantus', 'counterpoint'];
  const rows = [{label:'Measure', kind:'measure'}, ...voices.flatMap(voice => [
    {label:voice === 'cantus' ? 'Cantus' : 'Counterpoint', kind:'notes', voice},
    {label:voice === 'cantus' ? 'Keep cantus' : 'Keep counterpoint', kind:'locks', voice}
  ])];
  const count = Math.max(cantus.length, counterpoint.length);
  rows.forEach(({label, kind, voice}) => {
    const tr = document.createElement('tr'); const heading = document.createElement('th');
    heading.scope = 'row'; heading.textContent = label; tr.append(heading);
    for (let i = 0; i < count; i++) {
      const cell = document.createElement('td');
      cell.dataset.measure = i;
      const line = voice === 'cantus' ? cantus : counterpoint;
      if (kind === 'locks' && line[i]) {
        const cantusRow = voice === 'cantus', locks = cantusRow ? state.cantusLocks : state.locks;
        const box = document.createElement('input'); box.type = 'checkbox'; box.className = 'lock-box';
        box.checked = locks[i]; box.disabled = preview || cantus.length !== counterpoint.length;
        box.setAttribute('aria-label', `Keep ${cantusRow ? 'cantus' : 'counterpoint'} note in measure ${i + 1}`);
        box.addEventListener('change', () => { locks[i] = box.checked; locksChanged(); }); cell.append(box);
      } else if (kind === 'measure') {
        cell.textContent = state.importedSource && state.importedSource.measure_numbers[i] !== undefined ? `${i + 1} (source ${state.importedSource.measure_numbers[i]})` : String(i + 1);
      } else if (kind === 'notes') cell.textContent = line[i] ? pitchLabel(line[i]) : '—';
      tr.append(cell);
    }
    body.append(tr);
  });
  document.querySelector('.paper-note').textContent = preview ? 'PREVIEW · NOT APPLIED' : 'Whole notes · 2 voices';
}
function renderInputs() {
  let cantus = [], counterpoint = [];
  try { cantus = notes($('cantus').value); } catch (_) {}
  try { counterpoint = notes($('counterpoint').value); } catch (_) {}
  renderPassage(cantus, counterpoint);
  if (!cantus.length || !counterpoint.length || cantus.length !== counterpoint.length)
    document.querySelector('.paper-note').textContent = 'INCOMPLETE PASSAGE';
}
function renderFindings(report, explanations, validation = null) {
  const target = $('findings'); target.replaceChildren(); target.classList.remove('empty');
  if (validation) {
    const p = document.createElement('p'); p.className = 'finding-summary';
    const accepted = validation.sounding_pitch_result === 'accepted';
    p.textContent = accepted ? 'Passes the existing first-species generator checks by sounding pitch.' : 'Does not pass the existing first-species generator checks.';
    if (accepted && validation.exact_generator_result === 'rejected')
      p.textContent += ' The generator uses different spelling for at least one counterpoint note.';
    target.append(p);
  }
  const hard = explanations.filter(item => item.finding.severity === 'hard');
  const preferences = explanations.filter(item => item.finding.severity === 'preference');
  const summary = document.createElement('p'); summary.className = 'finding-summary';
  summary.textContent = `${hard.length} hard-rule finding${hard.length === 1 ? '' : 's'} · ${preferences.length} preference observation${preferences.length === 1 ? '' : 's'}`;
  target.append(summary);
  if (!explanations.length) {
    const p = document.createElement('p'); p.className = 'muted'; p.textContent = 'No findings in the evaluated rules. Other checks may remain.'; target.append(p);
  }
  for (const item of explanations) {
    const row = document.createElement('div'); row.className = 'finding';
    const tag = document.createElement('span'); tag.className = item.finding.severity === 'hard' ? 'finding-type hard' : 'finding-type preference';
    tag.textContent = item.finding.severity === 'hard' ? 'RULE' : 'PREFERENCE';
    const text = document.createElement('span'); text.textContent = item.text; row.append(tag,text); target.append(row);
  }
  if (report.not_evaluated && report.not_evaluated.length) {
    const p = document.createElement('p'); p.className = 'hint';
    p.textContent = `Not evaluated: ${report.not_evaluated.map(x => x.replaceAll('_',' ')).join(', ')}.`; target.append(p);
  }
}
function clearPending() { state.pending = null; $('apply-note').hidden = true; ['export','complete','keep-all','open-all','annotate-crossing'].forEach(id => { $(id).disabled = state.busy; }); }
function locksChanged() {
  stopAudio(); state.revision++; clearPending(); emptyAlternatives();
  status('Keep/open choices changed. Complete open notes to search for alternatives.');
}
for (const [id, keep] of [['keep-all',true],['open-all',false]]) {
  $(id).addEventListener('click', () => {
    if (!state.locks.length) return; state.locks.fill(keep); state.cantusLocks.fill(keep); locksChanged(); renderInputs();
  });
}
function emptyAlternatives() { $('search-provenance').hidden=true; state.alternatives = []; $('alternatives').className = 'empty'; $('alternatives').textContent = 'Generated solutions will appear here.'; }
// Local preview: two equal-length voices, four beats per measure, simple tones.
let audioContext = null, audioNodes = [], playbackFrame = null, audioStarting = false;
function highlightMeasure(index) {
  document.querySelectorAll('#passage td[data-measure]').forEach(cell => {
    cell.classList.toggle('playing-measure', Number(cell.dataset.measure) === index);
  });
}
function stopAudio(announce = false) {
  if (playbackFrame !== null) { cancelAnimationFrame(playbackFrame); playbackFrame = null; }
  highlightMeasure(-1);
  for (const node of audioNodes) { try { node.stop(); } catch (_) {} }
  audioNodes = []; $('play').setAttribute('aria-pressed','false'); $('play').textContent='▶  Play';
  if (announce) status('Playback stopped.');
}
async function playPassage() {
  if (audioNodes.length) { stopAudio(true); return; }
  if (audioStarting) return;
  const input=base(), revision=state.revision;
  if (state.pending) input.counterpoint=state.pending;
  const Audio = window.AudioContext || window.webkitAudioContext;
  if (!Audio) throw new Error('Audio playback is not available in this browser.');
  if (!audioContext) audioContext=new Audio();
  audioStarting=true;
  try { await audioContext.resume(); } finally { audioStarting=false; }
  if (revision !== state.revision) return;
  const start=audioContext.currentTime+0.05, duration=2.4;
  const offsets={c:0,d:2,e:4,f:5,g:7,a:9,b:11};
  [input.cantus,input.counterpoint].forEach(line => line.forEach((note,index) => {
    const midi=12*(note[2]+1)+offsets[note[0]]+note[1];
    const frequency=440*Math.pow(2,(midi-69)/12);
    const when=start+index*duration, end=when+duration;
    const gain=audioContext.createGain(); gain.connect(audioContext.destination);
    gain.gain.setValueAtTime(0,when); gain.gain.linearRampToValueAtTime(0.08,when+0.025);
    gain.gain.exponentialRampToValueAtTime(0.035,when+0.25);
    gain.gain.setValueAtTime(0.035,end-0.08); gain.gain.linearRampToValueAtTime(0,end);
    const oscillator=audioContext.createOscillator(); oscillator.type='sine';
    oscillator.frequency.value=frequency; oscillator.connect(gain);
    oscillator.start(when); oscillator.stop(end); audioNodes.push(oscillator);
  }));
  $('play').setAttribute('aria-pressed','true'); $('play').textContent='■  Stop';
  status('Playing the current passage with simple tones.');
  function followPlayback() {
    const elapsed = audioContext.currentTime - start;
    if (elapsed >= input.cantus.length * duration) { stopAudio(); status('Playback finished.'); return; }
    highlightMeasure(elapsed < 0 ? -1 : Math.floor(elapsed / duration));
    playbackFrame = requestAnimationFrame(followPlayback);
  }
  playbackFrame = requestAnimationFrame(followPlayback);
}
$('play').addEventListener('click',()=>{playPassage().catch(error=>status(error.message,true));});
window.addEventListener('beforeunload',()=>stopAudio());

function onEdit(event) {
  stopAudio(); state.revision++; clearPending(); emptyAlternatives();
  if (event.target.id === 'cantus' || event.target.id === 'counterpoint') clearImportedSource();
  $('findings').className = 'empty'; $('findings').textContent = 'Analyze the updated passage to see its findings.';
  renderInputs();
  status('Passage changed. Analyze or generate again.');
}
['cantus','counterpoint','scale','position','limit','seed','contrary','parallel'].forEach(id => $(id).addEventListener('input',onEdit));
['measure','replacement'].forEach(id => $(id).addEventListener('input',() => {
  stopAudio(); state.revision++; clearPending();
  renderInputs();
  $('findings').className='empty'; $('findings').textContent='Evaluate the updated proposal to see its findings.';
  status('Proposal changed. Evaluate it again.');
}));
$('import-file').addEventListener('change', () => { state.revision++; });

$('import-score').addEventListener('click', () => run(async revision => {
  const file = $('import-file').files[0];
  if (!file || file.size > 1024 * 1024) throw new Error('Choose a MusicXML file of at most 1 MB.');
  status('Reading MusicXML…');
  const dataUrl = await new Promise((resolve,reject) => {
    const reader = new FileReader(); reader.onload = () => resolve(reader.result);
    reader.onerror = () => reject(new Error('The file could not be read.')); reader.readAsDataURL(file);
  });
  const data = await request({operation:'import',filename:file.name,data:dataUrl.split(',')[1],position:$('position').value});
  if (revision !== state.revision) return;
  const imported = data.imported;
  stopAudio(); state.revision++; clearPending(); emptyAlternatives();
  state.importedSource = imported.source;
  $('cantus').value = imported.cantus.map(pitchInput).join(' ');
  $('counterpoint').value = imported.counterpoint.map(pitchInput).join(' ');
  state.cantusLocks = imported.cantus.map(() => true); state.locks = imported.counterpoint.map(() => true);
  renderPassage(imported.cantus,imported.counterpoint);
  $('findings').className='empty'; $('findings').textContent='Analyze the imported passage to see its findings.';
  $('import-details').hidden=false;
  $('import-details').textContent = `Imported ${imported.source.filename}, part ${imported.source.part_id}, ${imported.source.measure_numbers.length} measures. ${imported.warnings.join(' ')} Confirm the scale before analysis.`;
  status('Score imported. Confirm the scale, then analyze the passage.');
}));

function renderExceptions() {
  const target = $('exception-list'); target.replaceChildren();
  target.className = state.exceptions.length ? 'alternative-list' : 'empty';
  if (!state.exceptions.length) { target.textContent='No exceptions recorded.'; $('allow-exceptions').checked=false; return; }
  state.exceptions.forEach((item,index) => {
    const row=document.createElement('div'); row.className='finding';
    const text=document.createElement('span');
    const cantus=pitchLabel(item.cantus), counterpoint=pitchLabel(item.counterpoint);
    const overlaps=item.related_overlaps.map(f => `${f.measures.join('–')} (cantus ${f.cantus.map(pitchLabel).join(' → ')}, counterpoint ${f.counterpoint.map(pitchLabel).join(' → ')})`).join('; ');
    text.textContent=`Measure ${item.measures[0]}: voice crossing; cantus ${cantus}, counterpoint ${counterpoint}; ${item.scale.replaceAll('_',' ')} / ${item.position}. ${overlaps ? `Recorded adjacent overlaps: ${overlaps}. ` : ''}${item.rationale}`;
    const remove=document.createElement('button'); remove.className='button ghost'; remove.type='button'; remove.textContent='Remove';
    remove.addEventListener('click',()=>{state.exceptions.splice(index,1); state.revision++; emptyAlternatives(); renderExceptions(); status('Exception removed.');});
    row.append(text,remove); target.append(row);
  });
}
$('annotate-crossing').addEventListener('click',()=>run(async revision=>{
  const input=base(), measure=number('exception-measure',1,input.cantus.length,true);
  const rationale=$('exception-reason').value.trim();
  if (!rationale) throw new Error('Enter a reason for documenting the exception.');
  const origin=state.importedSource ? {kind:'imported_score',details:state.importedSource} : {kind:'workspace'};
  const data=await request({...input,operation:'annotate_crossing',measure,rationale,origin});
  if (revision !== state.revision) return;
  state.exceptions.push(data.annotation); state.revision++; emptyAlternatives(); renderExceptions();
  status('Exception recorded. Opt in before allowing it in generation.');
}));
$('allow-exceptions').addEventListener('change',()=>{state.revision++; emptyAlternatives(); status('Exception permissions changed.');});
$('export-exceptions').addEventListener('click',()=>{
  if (!state.exceptions.length) { status('There are no exception records to save.',true); return; }
  const url=URL.createObjectURL(new Blob([JSON.stringify({version:1,exceptions:state.exceptions},null,2)],{type:'application/json'}));
  const link=document.createElement('a'); link.href=url; link.download='musicomp-exceptions.json'; link.click();
  setTimeout(()=>URL.revokeObjectURL(url),1000); status('Exception records saved as JSON.');
});
$('exception-file').addEventListener('change',()=>{state.revision++;});
$('import-exceptions').addEventListener('click',()=>run(async revision=>{
  const file=$('exception-file').files[0];
  if (!file || file.size>1024*1024) throw new Error('Choose an exception JSON file of at most 1 MB.');
  let records;
  try { records=JSON.parse(await file.text()); } catch (_) { throw new Error('The exception file is not valid JSON.'); }
  if (!records || records.version!==1 || !Array.isArray(records.exceptions)) throw new Error('The exception file is not a supported Musicomp record.');
  const data=await request({operation:'validate_exceptions',exceptions:records.exceptions});
  if (revision!==state.revision) return;
  state.exceptions=data.exceptions; $('allow-exceptions').checked=false; state.revision++;
  emptyAlternatives(); renderExceptions(); status('Exception records restored. Opt in before using them in generation.');
}));

$('analyze').addEventListener('click', () => run(async revision => {
  const input = base(); status('Analyzing the passage…');
  const data = await request({...input,operation:'analyze'}); if (revision !== state.revision) return;
  clearPending(); renderPassage(input.cantus,input.counterpoint); renderFindings(data.report,data.explanations,data.validation);
  status('Analysis complete. Findings cover the implemented profile checks.');
}));
async function generate(revision, constrained) {
  const input = base(constrained), limit = number('limit',1,8,true), seed = number('seed',0,1000000,true);
  const weights = {contrary_motion:number('contrary',0,20),parallel_imperfect_run:number('parallel',0,20)};
  if (constrained && (state.locks.length !== input.counterpoint.length || state.cantusLocks.length !== input.cantus.length || (state.locks.every(Boolean) && state.cantusLocks.every(Boolean))))
    throw new Error('Open at least one note before completing.');
  const locked = constrained ? [...state.locks] : undefined;
  const cantus_locked = constrained ? [...state.cantusLocks] : undefined;
  const allow_exceptions = $('allow-exceptions').checked;
  if (allow_exceptions && !state.exceptions.length) throw new Error('Record an exception before allowing it in generation.');
  status(constrained ? 'Searching for completions…' : 'Searching for alternatives…');
  const data = await request({...input,operation:constrained ? 'complete' : 'generate',locked,cantus_locked,seed,candidate_limit:limit,weights,allow_exceptions,exceptions:allow_exceptions ? state.exceptions : undefined}); if (revision !== state.revision) return;
  clearPending(); if (!constrained) { state.locks = input.cantus.map(() => true); state.cantusLocks = input.cantus.map(() => true); }
  state.alternatives = data.result.candidates;
  const target = $('alternatives'); target.replaceChildren();
  if (!state.alternatives.length) { target.className = 'empty'; target.textContent = data.result.stop === 'exhausted' ? 'No solutions found under the current constraints.' : 'No solutions found within this search limit; a solution may still exist.'; }
  else {
    target.className = 'alternative-list';
    state.alternatives.forEach((candidate,index) => {
      const button = document.createElement('button'); button.type = 'button'; button.className = 'alternative';
      const appliedCount=(candidate.applied_exceptions || []).length;
      const title = document.createElement('span'); title.textContent = `Solution ${index + 1}${appliedCount ? ` · ${appliedCount} exception${appliedCount===1?'':'s'}` : ''}`;
      const score = document.createElement('span'); score.textContent = `Score ${candidate.score}`;
      button.append(title,score); button.addEventListener('click',() => {
        stopAudio(); state.revision++; clearPending(); clearImportedSource();
        const selectedCantus = candidate.cantus || input.cantus;
        $('cantus').value = selectedCantus.map(pitchInput).join(' ');
        $('counterpoint').value = candidate.counterpoint.map(pitchInput).join(' ');
        target.querySelectorAll('button').forEach(el => el.classList.remove('selected')); button.classList.add('selected');
        renderPassage(selectedCantus,candidate.counterpoint); renderFindings(candidate.analysis,candidate.explanations);
        for (const exception of candidate.applied_exceptions || []) {
          const p=document.createElement('p'); p.className='finding-summary';
          p.textContent=`Applied documented crossing exception at measure ${exception.measures[0]}: ${exception.rationale}`;
          $('findings').prepend(p);
        }
        $('provenance-text').textContent=candidate.provenance_explanation; $('search-provenance').hidden=false;
        const pieces = candidate.contributions.map(c => `${c.rule.replaceAll('_',' ')}: ${c.score}`).join(' · ');
        const applied=(candidate.applied_exceptions || []).length;
        status(`Solution ${index + 1} selected. ${pieces}. ${applied ? `${applied} documented exception${applied===1?'':'s'} applied. ` : ''}Extreme-measure preference is not scored.`);
      }); target.append(button);
    });
    target.querySelector('button').click();
  }
  const stops = {candidate_limit:'Candidate limit reached',inference_limit:'Inference limit reached',time_limit:'Time limit reached',exhausted:'Search exhausted'};
  const firstApplied=state.alternatives.length ? (state.alternatives[0].applied_exceptions || []).length : 0;
  const detail = state.alternatives.length ? ` Selected score: ${state.alternatives[0].contributions.map(c => `${c.rule.replaceAll('_',' ')} ${c.score}`).join(' · ')}.${firstApplied ? ` ${firstApplied} documented exception${firstApplied===1?'':'s'} applied.` : ''} Extreme-measure preference is not scored.` : '';
  status(`${stops[data.result.stop] || data.result.stop} · ${data.result.candidates_examined} distinct solutions found.${state.alternatives.length ? ' Scores rank this sample only.' : ''}${detail}`);
}
$('generate').addEventListener('click', () => run(revision => generate(revision,false)));
$('complete').addEventListener('click', () => run(revision => generate(revision,true)));
$('try-note').addEventListener('click', () => run(async revision => {
  const input = base(), measure = number('measure',1,input.counterpoint.length,true), note = pitch($('replacement').value);
  status('Evaluating the proposed note…');
  const data = await request({...input,operation:'replace',measure,note}); if (revision !== state.revision) return;
  stopAudio(); $('search-provenance').hidden=true; state.pending = data.evaluation.counterpoint; $('apply-note').hidden = false; ['export','complete','keep-all','open-all','annotate-crossing'].forEach(id => { $(id).disabled = true; });
  renderPassage(input.cantus,state.pending,true); renderFindings(data.evaluation.after,data.evaluation.explanations,data.validation);
  status(`Previewing ${pitchLabel(note)} in measure ${measure}. Apply the change to keep it.`);
}));
$('apply-note').addEventListener('click', () => {
  if (!state.pending) return;
  stopAudio(); $('counterpoint').value = state.pending.map(pitchInput).join(' '); state.revision++; clearImportedSource();
  clearPending(); emptyAlternatives();
  const input = base(); renderPassage(input.cantus,input.counterpoint);
  status('Change applied. The findings above describe the updated passage.');
});
$('export').addEventListener('click', () => run(async revision => {
  const input = base(); status('Preparing MusicXML…');
  const data = await request({...input,operation:'export'}); if (revision !== state.revision) return;
  const url = URL.createObjectURL(new Blob([data.musicxml],{type:'application/vnd.recordare.musicxml+xml'}));
  const link = document.createElement('a'); link.href=url; link.download='musicomp-first-species.musicxml'; link.click();
  setTimeout(() => URL.revokeObjectURL(url),1000); status('MusicXML ready. Open the downloaded file in MuseScore.');
}));
renderInputs();
