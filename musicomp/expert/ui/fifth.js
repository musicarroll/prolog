'use strict';
const $ = id => document.getElementById(id);
const state = {revision: 0, busy: false, position: $('position').value,
  cantusLocks: [], attackLocks: [], rhythm: null};
const durations = {e: 'eighth', q: 'quarter', h: 'half', w: 'whole'};
const shortDuration = {eighth: 'e', quarter: 'q', half: 'h', whole: 'w'};
const units = {eighth: 1, quarter: 2, half: 4, whole: 8};

function pitch(text) {
  const match = /^([a-gA-G])([#b♯♭]?)([0-8])$/.exec(text);
  if (!match) throw new Error(`“${text}” is not a pitch. Use C4, F#4, or Bb3.`);
  const name = match[1].toLowerCase(), accidental = ['#','♯'].includes(match[2]) ? 1 : ['b','♭'].includes(match[2]) ? -1 : 0;
  const octave = Number(match[3]), value = 12*octave + ({c:0,d:2,e:4,f:5,g:7,a:9,b:11})[name] + accidental;
  if (value < 9 || value > 96) throw new Error(`“${text}” is outside the supported piano range.`);
  return [name, accidental, octave];
}
function notes(text) {
  const tokens = text.trim().split(/[\s,]+/).filter(Boolean);
  if (tokens.length < 3 || tokens.length > 32) throw new Error('Enter between 3 and 32 cantus notes.');
  return tokens.map(pitch);
}
function label(note) { return `${note[0].toUpperCase()}${note[1] === 1 ? '#' : note[1] === -1 ? 'b' : ''}${note[2]}`; }
function sameNote(a,b) { return a && b && a.length === 3 && a.every((x,i) => x === b[i]); }
function eventLabel(event) {
  if (event.rest) return `rest:${shortDuration[event.rest]}`;
  return `${event.tie === 'stop' ? '~' : ''}${label(event.pitch)}:${shortDuration[event.duration]}${event.tie === 'start' ? '~' : ''}`;
}
function formatMeasures(measures) { return measures.map(bar => bar.map(eventLabel).join(' ')).join(' | '); }
function parseMeasures(text,count) {
  const bars = text.split('|');
  if (bars.length !== count) throw new Error(`Enter ${count} bars, separated by |.`);
  let pending = null;
  const measures = bars.map((bar,index) => {
    const tokens = bar.trim().split(/[\s,]+/).filter(Boolean);
    if (!tokens.length || tokens.length > 4) throw new Error(`Measure ${index+1} needs between one and four events.`);
    let total = 0;
    const events = tokens.map((token,eventIndex) => {
      const match = /^(~?)(rest|[a-gA-G][#b♯♭]?[0-8]):([whqe])(~?)$/i.exec(token);
      if (!match) throw new Error(`Check “${token}”. Use a pitch and duration, such as C4:q.`);
      const duration = durations[match[3].toLowerCase()], rest = match[2].toLowerCase() === 'rest';
      total += units[duration];
      if (rest) {
        if (match[1] || match[4] || pending) throw new Error(`Check the tie in measure ${index+1}.`);
        return {rest: duration};
      }
      const note = pitch(match[2]);
      if (match[1] && match[4]) throw new Error('A note cannot both start and stop a tie.');
      if (match[1]) {
        if (eventIndex !== 0 || !sameNote(note,pending)) throw new Error(`The tie in measure ${index+1} must match the preceding note.`);
        pending = null;
      } else if (pending) throw new Error(`The tie in measure ${index+1} needs a matching continuation.`);
      if (match[4]) {
        if (eventIndex !== tokens.length-1) throw new Error(`A tie must start at the end of measure ${index+1}.`);
        pending = note;
      }
      return {pitch: note, duration, tie: match[1] ? 'stop' : match[4] ? 'start' : 'none'};
    });
    if (total !== 8) throw new Error(`Measure ${index+1} must add up to one whole note.`);
    return events;
  });
  if (pending) throw new Error('The final tie has no continuation.');
  return measures;
}
function base(withCounter=true) {
  const input = {scale:$('scale').value, position:$('position').value, cantus:notes($('cantus').value)};
  if (withCounter) input.measures = parseMeasures($('counterpoint').value,input.cantus.length);
  return input;
}
function number(id,min,max) { const n=$(id).valueAsNumber; if (!Number.isInteger(n)||n<min||n>max) throw new Error(`Please check the ${id} value.`); return n; }
function status(message,error=false) { $('status').textContent=message; $('status').classList.toggle('error',error); }
async function request(payload) {
  const response=await fetch('/api',{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify(payload)});
  const data=await response.json(); if(!response.ok||!data.ok) throw new Error(data.error||'The request failed.'); return data;
}
async function run(action) {
  if(state.busy) return; state.busy=true;
  const controls=['generate','complete','export','position','keep-all','open-all'];
  for(const id of controls) $(id).disabled=true;
  const revision=state.revision;
  try { await action(revision); } catch(error) { status(error.message||'The request failed.',true); }
  finally { state.busy=false; for(const id of controls) $(id).disabled=false; }
}
function isAttack(event) { return !event.rest && event.tie!=='stop'; }
function lockBox(locks,index,description) {
  const box=document.createElement('input');
  box.type='checkbox'; box.className='lock-box'; box.checked=locks[index];
  box.setAttribute('aria-label',description);
  box.addEventListener('change',()=>{locks[index]=box.checked; locksChanged();});
  return box;
}
function render(cantus,measures) {
  if(cantus.length && state.cantusLocks.length!==cantus.length) state.cantusLocks=cantus.map(()=>true);
  if(measures.length) {
    const rhythm=measures.map(bar=>bar.map(event=>event.rest||`${event.duration}:${event.tie}`).join(',')).join('|');
    if(state.rhythm!==rhythm) {
      state.rhythm=rhythm;
      state.attackLocks=measures.flat().filter(isAttack).map(()=>true);
    }
  }
  const body=$('passage').tBodies[0]; body.replaceChildren();
  const voices=$('position').value==='above'?['counterpoint','cantus']:['cantus','counterpoint'];
  for(const voice of ['measure',...voices]) {
    const row=document.createElement('tr'), head=document.createElement('th');
    head.scope='row'; head.textContent=voice==='measure'?'Measure':voice==='cantus'?'Cantus':'Counterpoint'; row.append(head);
    let attack=0;
    cantus.forEach((note,i)=>{
      const cell=document.createElement('td'); cell.dataset.measure=i;
      if(voice==='measure') cell.textContent=String(i+1);
      else if(voice==='cantus') {
        cell.append(lockBox(state.cantusLocks,i,`Keep cantus ${label(note)} in measure ${i+1}`),label(note));
      } else if(measures[i]) {
        measures[i].forEach((event,j)=>{
          if(j>0) cell.append(' · ');
          if(isAttack(event)) {
            cell.append(lockBox(state.attackLocks,attack,
                `Keep counterpoint ${label(event.pitch)}, measure ${i+1}, event ${j+1}`));
            attack++;
          }
          cell.append(eventLabel(event));
        });
      } else cell.textContent='—';
      row.append(cell);
    });
    body.append(row);
  }
}
function renderInputs() { let c=[],m=[]; try { c=notes($('cantus').value); m=parseMeasures($('counterpoint').value,c.length); } catch(_) {} render(c,m); }
function clearAlternatives() { $('alternatives').className='empty'; $('alternatives').textContent='Generated solutions will appear here.'; }
function locksChanged() {
  stop(); state.revision++; clearAlternatives(); status('Note choices updated.');
}
for(const [id,keep] of [['keep-all',true],['open-all',false]]) {
  $(id).addEventListener('click',()=>{
    state.cantusLocks.fill(keep);
    state.attackLocks.fill(keep);
    locksChanged();
    renderInputs();
  });
}
async function generate(revision,complete=false) {
  const input=base(complete), candidate_limit=number('limit',1,8);
  let options;
  if(complete) {
    if(state.cantusLocks.every(Boolean) && state.attackLocks.every(Boolean)) {
      throw new Error('Open at least one note before completing.');
    }
    options={operation:'fifth_complete',locked:state.attackLocks,cantus_locked:state.cantusLocks};
  } else options={operation:'fifth_generate',seed:number('seed',0,1000000)};
  status(complete?'Searching for completions…':'Searching for counterpoint alternatives…');
  const data=await request({...input,...options,candidate_limit});
  if(revision!==state.revision) return null;
  const result=data.result, target=$('alternatives'); target.replaceChildren();
  if(!result.candidates.length) {
    target.className='empty';
    if(complete) target.textContent=result.stop==='exhausted'
      ?'No other completion fits these locks and rhythm.'
      :'No other completion was found within the search limit.';
    else target.textContent=result.stop==='exhausted'
      ?'No solutions found under the current constraints.'
      :'No solutions found within this search limit. A solution may still exist.';
  } else {
    target.className='alternative-list';
    result.candidates.forEach((candidate,i)=>{const button=document.createElement('button'); button.type='button'; button.className='alternative';
      const count=candidate.interior_unisons;
      const reused=candidate.rhythmic_reuse_measures;
      const transposed=candidate.transposed_reuse_measures;
      const details=[`Solution ${i+1}`];
      if(count) details.push(`${count} interior unison${count===1?'':'s'}`);
      if(reused.length) details.push(`Rhythm reused in ${reused.length===1?'m.':'mm.'} ${reused.join(', ')}`);
      if(transposed.length) details.push(`Melody transposed in ${transposed.length===1?'m.':'mm.'} ${transposed.join(', ')}`);
      button.textContent=details.join(' · ');
      button.addEventListener('click',()=>{
        stop(); state.revision++;
        if(!complete) state.rhythm=null;
        const cantus=candidate.cantus||input.cantus;
        if(candidate.cantus) $('cantus').value=cantus.map(label).join(' ');
        $('counterpoint').value=formatMeasures(candidate.measures);
        target.querySelectorAll('button').forEach(x=>x.classList.remove('selected'));
        button.classList.add('selected');
        render(cantus,candidate.measures);
        status(`Solution ${i+1} selected.`);
      });
      target.append(button);
    });
    target.querySelector('button').click();
  }
  const labels={candidate_limit:'Candidate limit reached',sample_limit:'Sample ranked',inference_limit:'Inference limit reached',time_limit:'Time limit reached',exhausted:'Search exhausted'};
  status(`${labels[result.stop]||result.stop} · ${result.candidates.length} of ${result.candidates_examined} solutions shown.`);
  return result;
}

let audio=null, nodes=[], frame=null, starting=false, voiceBuses={};
function highlight(index) { document.querySelectorAll('#passage td[data-measure]').forEach(e=>e.classList.toggle('playing-measure',Number(e.dataset.measure)===index)); }
function stop(announce=false) {
  if(frame!==null) cancelAnimationFrame(frame); frame=null; highlight(-1);
  for(const node of nodes) { try { node.stop(); } catch(_) {} } nodes=[];
  for(const bus of Object.values(voiceBuses)) bus.disconnect(); voiceBuses={};
  $('play').setAttribute('aria-pressed','false'); $('play').textContent='▶  Play'; if(announce) status('Playback stopped.');
}
for(const voice of ['cantus','counterpoint']) $(voice+'-volume').addEventListener('input',()=>{
  const level=Number($(voice+'-volume').value)/100; $(voice+'-volume-value').textContent=`${Math.round(level*100)}%`;
  if(voiceBuses[voice]) voiceBuses[voice].gain.setTargetAtTime(level,audio.currentTime,.02);
});
function counterpointEvents(measures,barDuration) {
  const events=[];
  measures.forEach((bar,i)=>{let offset=0; bar.forEach(event=>{
    const duration=units[event.rest||event.duration]*barDuration/8, when=i*barDuration+offset; offset+=duration;
    if(event.rest) return;
    if(event.tie==='stop') { const last=events[events.length-1]; if(!last||!sameNote(last.note,event.pitch)) throw new Error('A tie does not match its preparation.'); last.duration+=duration; }
    else events.push({note:event.pitch,when,duration});
  });}); return events;
}
async function play() {
  if(nodes.length) { stop(true); return; } if(starting) return;
  const input=base(), revision=state.revision, barDuration=2.4, events=counterpointEvents(input.measures,barDuration);
  const Audio=window.AudioContext||window.webkitAudioContext; if(!Audio) throw new Error('Audio playback is not available in this browser.');
  if(!audio) audio=new Audio(); starting=true; try { await audio.resume(); } finally { starting=false; } if(revision!==state.revision) return;
  const start=audio.currentTime+.05, offsets={c:0,d:2,e:4,f:5,g:7,a:9,b:11}, real=new Float32Array(6);
  const waves={cantus:audio.createPeriodicWave(real,new Float32Array([0,1,.3,.18,.1,.05])),counterpoint:audio.createPeriodicWave(real,new Float32Array([0,1,.65,.35,.2,.1]))};
  for(const voice of ['cantus','counterpoint']) { const bus=audio.createGain(); bus.gain.value=Number($(voice+'-volume').value)/100; bus.connect(audio.destination); voiceBuses[voice]=bus; }
  function sound(note,when,duration,voice) {
    const midi=12*(note[2]+1)+offsets[note[0]]+note[1], gain=audio.createGain(); gain.connect(voiceBuses[voice]);
    gain.gain.setValueAtTime(0,when); gain.gain.linearRampToValueAtTime(.08,when+.025); gain.gain.exponentialRampToValueAtTime(.035,when+.1); gain.gain.setValueAtTime(.035,when+duration-.08); gain.gain.linearRampToValueAtTime(0,when+duration);
    const oscillator=audio.createOscillator(); oscillator.setPeriodicWave(waves[voice]); oscillator.frequency.value=440*Math.pow(2,(midi-69)/12); oscillator.connect(gain); oscillator.start(when); oscillator.stop(when+duration); nodes.push(oscillator);
  }
  input.cantus.forEach((note,i)=>sound(note,start+i*barDuration,barDuration,'cantus'));
  events.forEach(event=>sound(event.note,start+event.when,event.duration,'counterpoint'));
  $('play').setAttribute('aria-pressed','true'); $('play').textContent='■  Stop'; status('Playing the current passage with sustained ties.');
  function follow() { const elapsed=audio.currentTime-start; if(elapsed>=input.cantus.length*barDuration) { stop(); status('Playback finished.'); return; } highlight(elapsed<0?-1:Math.floor(elapsed/barDuration)); frame=requestAnimationFrame(follow); }
  frame=requestAnimationFrame(follow);
}
$('play').addEventListener('click',()=>play().catch(error=>status(error.message,true)));
window.addEventListener('beforeunload',()=>stop());
for(const id of ['cantus','counterpoint','scale','seed','limit']) $(id).addEventListener('input',()=>{stop(); state.revision++; renderInputs(); clearAlternatives(); status('Passage changed. Generate again when ready.');});
$('generate').addEventListener('click',()=>run(revision=>generate(revision)));
$('complete').addEventListener('click',()=>run(revision=>generate(revision,true)));
$('export').addEventListener('click',()=>run(async revision=>{
  const input=base(); status('Preparing MusicXML…'); const data=await request({...input,operation:'fifth_export'}); if(revision!==state.revision) return;
  const url=URL.createObjectURL(new Blob([data.musicxml],{type:'application/vnd.recordare.musicxml+xml'})), link=document.createElement('a'); link.href=url; link.download='musicomp-fifth-species.musicxml'; link.click(); setTimeout(()=>URL.revokeObjectURL(url),1000); status('MusicXML ready. Open it in MuseScore.');
}));
$('position').addEventListener('input',()=>{
  const previous=state.position, requested=$('position').value; if(requested===previous) return;
  stop(); state.revision++; $('play').disabled=true;
  run(async revision=>{try { const result=await generate(revision); if(result&&result.candidates.length) { state.position=requested; return; }
      $('position').value=previous; renderInputs(); status(result?'No solution was found within this search. The previous counterpoint is still shown.':'Position change cancelled because the passage changed.',true);
    } catch(error) { $('position').value=previous; renderInputs(); throw error; } finally { $('play').disabled=false; }});
});
renderInputs();
