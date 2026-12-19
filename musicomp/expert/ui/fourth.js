'use strict';
const $ = id => document.getElementById(id);
const state={revision:0,busy:false,position:null,cantusLocks:[],attackLocks:[],lockShape:null,exceptions:[]};
function pitch(text){
  const m=/^([a-gA-G])([#b♯♭]?)([0-8])$/.exec(text.trim());
  if(!m)throw new Error(`“${text}” is not a pitch. Use C4, F#4, or Bb3.`);
  const n=m[1].toLowerCase(),a=['#','♯'].includes(m[2])?1:['b','♭'].includes(m[2])?-1:0,o=Number(m[3]);
  const value=12*o+({c:0,d:2,e:4,f:5,g:7,a:9,b:11})[n]+a;
  if(value<9||value>96)throw new Error(`“${text}” is outside the supported piano range.`);
  return [n,a,o];
}
function notes(text){const tokens=text.trim().split(/[\s,]+/).filter(Boolean);if(tokens.length<3||tokens.length>32)throw new Error('Enter between 3 and 32 cantus notes.');return tokens.map(pitch);}
function label(n){return `${n[0].toUpperCase()}${n[1]===1?'♯':n[1]===-1?'♭':''}${n[2]}`;}
function inputLabel(n){return `${n[0].toUpperCase()}${n[1]===1?'#':n[1]===-1?'b':''}${n[2]}`;}
function sameNote(a,b){return Array.isArray(a)&&Array.isArray(b)&&a.length===3&&b.length===3&&a.every((x,i)=>x===b[i]);}
function parseMeasures(text,count){
  const bars=text.split('|').map(bar=>bar.trim().split(/[\s,]+/).filter(Boolean));
  if(bars.length!==count)throw new Error(`Enter ${count} bars, separated by |.`);
  const parsed=bars.map((bar,i)=>bar.map(token=>{
    if(token.toLowerCase()==='rest')return 'rest';
    if(token.startsWith('~'))return {tie:pitch(token.slice(1))};
    return pitch(token);
  }));
  if(parsed[0].length!==2||parsed[0][0]!=='rest'||!Array.isArray(parsed[0][1]))throw new Error('The first bar must contain a half rest and one note, for example: rest C4.');
  let previous=parsed[0][1];
  for(let i=1;i<count-1;i++){
    const bar=parsed[i];if(bar.length!==2||!Array.isArray(bar[1]))throw new Error(`Bar ${i+1} needs two half notes.`);
    const first=bar[0];
    if(first&&typeof first==='object'&&!Array.isArray(first)&&first.tie){if(!sameNote(first.tie,previous))throw new Error(`The tie in bar ${i+1} must match the preceding note.`);}
    else if(i!==count-2||!Array.isArray(first))throw new Error(`Bar ${i+1} must start with a tie; only the penultimate bar may break it.`);
    previous=bar[1];
  }
  if(parsed[count-1].length!==1||!Array.isArray(parsed[count-1][0]))throw new Error('The final bar must contain one whole note.');
  return parsed;
}
function formatMeasures(measures){return measures.map(bar=>bar.map(event=>event==='rest'?'rest':Array.isArray(event)?inputLabel(event):`~${inputLabel(event.tie)}`).join(' ')).join(' | ');}
function base(withCounter=true){const out={scale:$('scale').value,position:$('position').value,cantus:notes($('cantus').value)};if(withCounter)out.measures=parseMeasures($('counterpoint').value,out.cantus.length);return out;}
function number(id,min,max){const n=$(id).valueAsNumber;if(!Number.isInteger(n)||n<min||n>max)throw new Error(`Please check the ${id} value.`);return n;}
function status(message,error=false){$('status').textContent=message;$('status').classList.toggle('error',error);}
async function request(payload){const r=await fetch('/api',{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify(payload)});const data=await r.json();if(!r.ok||!data.ok)throw new Error(data.error||'The request failed.');return data;}
async function run(action){if(state.busy)return;state.busy=true;for(const id of ['analyze','generate','generate-cantus','complete','keep-all','open-all','export','position','annotate-crossing','export-exceptions','import-exceptions','allow-exceptions','import-score','import-position'])$(id).disabled=true;const revision=state.revision;try{await action(revision);}catch(e){status(e.message||'The request failed.',true);}finally{state.busy=false;for(const id of ['analyze','generate','generate-cantus','complete','keep-all','open-all','export','position','annotate-crossing','export-exceptions','import-exceptions','allow-exceptions','import-score','import-position'])$(id).disabled=false;}}
function render(cantus,measures){
  if(cantus.length&&state.cantusLocks.length!==cantus.length)state.cantusLocks=cantus.map(()=>true);
  if(measures.length){const shape=measures.map(bar=>bar.map(event=>event==='rest'?'r':Array.isArray(event)?'n':'t').join('')).join('|');if(state.lockShape!==shape){state.lockShape=shape;state.attackLocks=measures.flat().filter(Array.isArray).map(()=>true);}}
  const body=$('passage').tBodies[0];body.replaceChildren();const voices=$('position').value==='above'?['counterpoint','cantus']:['cantus','counterpoint'];
  for(const voice of ['measure',...voices]){
    const tr=document.createElement('tr'),th=document.createElement('th');th.scope='row';th.textContent=voice==='measure'?'Measure':voice==='cantus'?'Cantus':'Counterpoint';tr.append(th);
    for(let i=0;i<cantus.length;i++){
      const td=document.createElement('td');td.dataset.measure=i;
      if(voice==='measure')td.textContent=String(i+1);else if(voice==='cantus')td.textContent=label(cantus[i]);
      else td.textContent=measures[i]?measures[i].map(event=>event==='rest'?'rest':Array.isArray(event)?label(event):`~${label(event.tie)}`).join('  ·  '):'—';
      tr.append(td);
    }body.append(tr);if(voice!=='measure')appendLockRow(body,voice,cantus,measures);
  }
}
function appendLockRow(body,voice,cantus,measures){
  const row=document.createElement('tr'),th=document.createElement('th');th.scope='row';th.textContent=voice==='cantus'?'Keep cantus':'Keep counterpoint';row.append(th);
  let attack=0;
  for(let i=0;i<cantus.length;i++){
    const td=document.createElement('td');td.dataset.measure=i;
    if(voice==='cantus')td.append(lockBox('cantusLocks',i,`Keep cantus note in measure ${i+1}`));
    else if(measures[i])measures[i].forEach((event,j)=>{
      if(Array.isArray(event)){td.append(lockBox('attackLocks',attack,`Keep counterpoint attack in measure ${i+1}, beat ${j===0?1:3}`));attack++;}
      else if(event!=='rest'){const tie=document.createElement('span');tie.textContent='↳';tie.title='Shares the preceding note’s keep choice';td.append(tie);}
    });row.append(td);
  }body.append(row);
}
function lockBox(key,index,description){
  const box=document.createElement('input');box.type='checkbox';box.className='lock-box';box.checked=state[key][index];box.setAttribute('aria-label',description);
  box.addEventListener('change',()=>{state[key][index]=box.checked;locksChanged();});return box;
}
function locksChanged(){stop();state.revision++;$('alternatives').className='empty';$('alternatives').textContent='Generated solutions will appear here.';status('Keep/open choices changed. Complete open notes to search for alternatives.');}
for(const [id,keep] of [['keep-all',true],['open-all',false]])$(id).addEventListener('click',()=>{state.cantusLocks.fill(keep);state.attackLocks.fill(keep);locksChanged();renderInputs();});
function renderInputs(){let c=[],p=[];try{c=notes($('cantus').value);p=parseMeasures($('counterpoint').value,c.length);}catch(_){}render(c,p);}
function renderFindings(report,explanations,applied=[]){
  const target=$('findings');target.replaceChildren();target.classList.remove('empty');
  const summary=document.createElement('p');summary.className='finding-summary';summary.textContent=`${explanations.length} finding(s) in the selected checks · partial analysis`;target.append(summary);
  for(const item of explanations){const row=document.createElement('p');row.className='finding';row.textContent=item.text;target.append(row);}
  for(const item of applied){const row=document.createElement('p');row.className='finding-summary';row.textContent=`Documented crossing used at measure ${item.measure}, beat ${item.beat}: ${item.rationale}`;target.append(row);}
  const heading=document.createElement('p');heading.className='finding-summary';heading.textContent='Cantus melody observations (preferences)';target.append(heading);
  if(!report.cantus_melody.findings.length){const row=document.createElement('p');row.className='muted';row.textContent='No concerns in the selected melody checks.';target.append(row);}
  for(const item of report.cantus_melody.findings){const row=document.createElement('p');row.className='finding';row.textContent=`Measures ${item.measures.join('–')}: ${item.text}`;target.append(row);}
  const note=document.createElement('p');note.className='hint';note.textContent='Other rules and preferences are not evaluated by this catalog.';target.append(note);
}
function clearExceptionResults(){$('alternatives').className='empty';$('alternatives').textContent='Generated solutions will appear here.';}
function renderExceptions(){
  const target=$('exception-list');target.replaceChildren();target.className=state.exceptions.length?'alternative-list':'empty';
  if(!state.exceptions.length){target.textContent='No exceptions recorded.';$('allow-exceptions').checked=false;return;}
  state.exceptions.forEach((item,index)=>{const row=document.createElement('div');row.className='finding';const description=document.createElement('span');
    description.textContent=`Measure ${item.measure}, beat ${item.beat}: ${label(item.counterpoint)} against ${label(item.cantus)} · ${item.related_overlaps.length} adjacent overlap(s) · ${item.rationale}${item.related_overlaps.map(t=>` · ${t.from.join(':')}–${t.to.join(':')}: ${t.cantus.map(label).join('–')} / ${t.counterpoint.map(label).join('–')}`).join('')}`;
    const remove=document.createElement('button');remove.type='button';remove.className='button ghost';remove.textContent='Remove';remove.addEventListener('click',()=>{state.exceptions.splice(index,1);state.revision++;clearExceptionResults();renderExceptions();status('Exception removed.');});row.append(description,remove);target.append(row);});
}
$('annotate-crossing').addEventListener('click',()=>run(async revision=>{
  const input=base(),measure=number('exception-measure',1,input.cantus.length),beat=number('exception-beat',1,3),rationale=$('exception-reason').value.trim();
  if(![1,3].includes(beat))throw new Error('Choose beat 1 or 3.');if(!rationale)throw new Error('Enter a reason for documenting the crossing.');
  const data=await request({...input,operation:'fourth_annotate_crossing',measure,beat,rationale});if(revision!==state.revision)return;
  if(state.exceptions.some(e=>e.measure===measure&&e.beat===beat))throw new Error('A crossing is already recorded for this measure and beat.');
  state.exceptions.push(data.annotation);state.revision++;clearExceptionResults();renderExceptions();status('Crossing recorded. Enable it explicitly to use it in a search.');
}));
$('allow-exceptions').addEventListener('change',()=>{state.revision++;clearExceptionResults();status('Exception permissions changed.');});
$('export-exceptions').addEventListener('click',()=>{
  if(!state.exceptions.length){status('There are no exception records to save.',true);return;}
  const url=URL.createObjectURL(new Blob([JSON.stringify({version:1,exceptions:state.exceptions},null,2)],{type:'application/json'}));const a=document.createElement('a');a.href=url;a.download='musicomp-fourth-crossings.json';a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);status('Crossing records saved.');
});
$('import-exceptions').addEventListener('click',()=>run(async revision=>{
  const file=$('exception-file').files[0];if(!file||file.size>1024*1024)throw new Error('Choose a crossing record file of at most 1 MB.');
  let records;try{records=JSON.parse(await file.text());}catch(_){throw new Error('The crossing record file is not valid JSON.');}
  if(!records||records.version!==1||!Array.isArray(records.exceptions))throw new Error('The crossing record file is not supported.');
  const data=await request({operation:'fourth_validate_exceptions',exceptions:records.exceptions});if(revision!==state.revision)return;
  state.exceptions=data.exceptions;$('allow-exceptions').checked=false;state.revision++;clearExceptionResults();renderExceptions();status('Crossings restored. Enable them explicitly before searching.');
}));
$('exception-file').addEventListener('change',()=>{state.revision++;});
let audio=null,nodes=[],frame=null,starting=false,voiceBuses={};
function highlight(i){document.querySelectorAll('#passage td[data-measure]').forEach(e=>e.classList.toggle('playing-measure',Number(e.dataset.measure)===i));}
function stop(announce=false){if(frame!==null)cancelAnimationFrame(frame);frame=null;highlight(-1);for(const n of nodes){try{n.stop();}catch(_){}}nodes=[];for(const bus of Object.values(voiceBuses))bus.disconnect();voiceBuses={};$('play').setAttribute('aria-pressed','false');$('play').textContent='▶  Play';if(announce)status('Playback stopped.');}
for(const voice of ['cantus','counterpoint'])$(voice+'-volume').addEventListener('input',()=>{const level=Number($(voice+'-volume').value)/100;$(voice+'-volume-value').textContent=`${Math.round(level*100)}%`;if(voiceBuses[voice])voiceBuses[voice].gain.setTargetAtTime(level,audio.currentTime,.02);});
// Merge a tied continuation into the preceding attack; it is not reattacked.
function counterpointEvents(measures,barDuration){
  const events=[];
  measures.forEach((bar,i)=>bar.forEach((event,j)=>{
    const when=i*barDuration+j*barDuration/2,duration=i===measures.length-1?barDuration:barDuration/2;
    if(event==='rest')return;
    if(!Array.isArray(event)){const last=events[events.length-1];if(!last||!sameNote(last.note,event.tie))throw new Error('A tied note does not match its preparation.');last.duration+=duration;}
    else events.push({note:event,when,duration});
  }));return events;
}
async function play(){
  if(nodes.length){stop(true);return;}if(starting)return;const input=base(),revision=state.revision,events=counterpointEvents(input.measures,2.4);
  const Audio=window.AudioContext||window.webkitAudioContext;if(!Audio)throw new Error('Audio playback is not available in this browser.');if(!audio)audio=new Audio();starting=true;try{await audio.resume();}finally{starting=false;}if(revision!==state.revision)return;
  const start=audio.currentTime+.05,barDuration=2.4,offsets={c:0,d:2,e:4,f:5,g:7,a:9,b:11},real=new Float32Array(6);
  const waves={cantus:audio.createPeriodicWave(real,new Float32Array([0,1,.3,.18,.1,.05])),counterpoint:audio.createPeriodicWave(real,new Float32Array([0,1,.65,.35,.2,.1]))};
  for(const voice of ['cantus','counterpoint']){const bus=audio.createGain();bus.gain.value=Number($(voice+'-volume').value)/100;bus.connect(audio.destination);voiceBuses[voice]=bus;}
  function sound(note,when,duration,voice){const midi=12*(note[2]+1)+offsets[note[0]]+note[1],gain=audio.createGain();gain.connect(voiceBuses[voice]);gain.gain.setValueAtTime(0,when);gain.gain.linearRampToValueAtTime(.08,when+.025);gain.gain.exponentialRampToValueAtTime(.035,when+.25);gain.gain.setValueAtTime(.035,when+duration-.08);gain.gain.linearRampToValueAtTime(0,when+duration);const osc=audio.createOscillator();osc.setPeriodicWave(waves[voice]);osc.frequency.value=440*Math.pow(2,(midi-69)/12);osc.connect(gain);osc.start(when);osc.stop(when+duration);nodes.push(osc);}
  input.cantus.forEach((n,i)=>sound(n,start+i*barDuration,barDuration,'cantus'));
  events.forEach(e=>sound(e.note,start+e.when,e.duration,'counterpoint'));
  $('play').setAttribute('aria-pressed','true');$('play').textContent='■  Stop';status('Playing the current passage with sustained ties.');
  function follow(){const elapsed=audio.currentTime-start;if(elapsed>=input.cantus.length*barDuration){stop();status('Playback finished.');return;}highlight(elapsed<0?-1:Math.floor(elapsed/barDuration));frame=requestAnimationFrame(follow);}frame=requestAnimationFrame(follow);
}
$('play').addEventListener('click',()=>play().catch(e=>status(e.message,true)));window.addEventListener('beforeunload',()=>stop());
for(const id of ['cantus','counterpoint','scale','seed','limit'])$(id).addEventListener('input',()=>{stop();state.revision++;renderInputs();$('findings').className='empty';$('findings').textContent='Analyze the updated passage to see findings.';$('alternatives').className='empty';$('alternatives').textContent='Generated solutions will appear here.';status('Passage changed. Generate again when ready.');});
async function generate(revision,mode='counterpoint'){
  const complete=mode==='complete',cantusSearch=mode==='cantus';
  const input=base(complete||cantusSearch),seed=number('seed',0,1000000),candidate_limit=number('limit',1,8);
  const allow_exceptions=$('allow-exceptions').checked,exceptions=allow_exceptions?state.exceptions:[];
  if(allow_exceptions&&!exceptions.length)throw new Error('Record an exception before allowing it in generation.');
  if(exceptions.some(e=>e.scale!==input.scale||e.position!==input.position||e.source.cantus.length!==input.cantus.length))throw new Error('Enabled crossing records must match the scale, position, and number of measures. Disable them to search with different settings.');
  if(complete&&(state.cantusLocks.length!==input.cantus.length||state.attackLocks.length!==input.measures.flat().filter(Array.isArray).length||(state.cantusLocks.every(Boolean)&&state.attackLocks.every(Boolean))))throw new Error('Open at least one note before completing.');
  status(complete?'Searching for completions…':cantusSearch?'Searching for cantus alternatives…':'Searching for counterpoint alternatives…');
  const locks=complete?{locked:[...state.attackLocks],cantus_locked:[...state.cantusLocks]}:{};
  const data=await request({...input,...locks,operation:complete?'fourth_complete':cantusSearch?'fourth_generate_cantus':'fourth_generate',seed,candidate_limit,allow_exceptions,exceptions});if(revision!==state.revision)return null;
  const result=data.result,target=$('alternatives');target.replaceChildren();
  if(!result.candidates.length){target.className='empty';target.textContent=result.stop==='exhausted'?'No solutions found under the current constraints.':'No solutions found within this search limit; a solution may still exist.';}
  else{if(mode==='counterpoint'){state.lockShape=null;state.cantusLocks=[];state.attackLocks=[];}target.className='alternative-list';result.candidates.forEach((candidate,i)=>{const b=document.createElement('button');b.type='button';b.className='alternative';b.textContent=`Solution ${i+1} · ${candidate.interior_unisons} interior unison(s)${cantusSearch?` · score ${candidate.score}`:''}${candidate.applied_exceptions.length?` · ${candidate.applied_exceptions.length} crossing exception(s)`:''}`;b.addEventListener('click',()=>{stop();state.revision++;$('counterpoint').value=formatMeasures(candidate.measures);if(candidate.cantus)$('cantus').value=candidate.cantus.map(inputLabel).join(' ');target.querySelectorAll('button').forEach(x=>x.classList.remove('selected'));b.classList.add('selected');render(candidate.cantus||input.cantus,candidate.measures);renderFindings(candidate.analysis,candidate.explanations,candidate.applied_exceptions);status(`Solution ${i+1} selected · ${candidate.interior_unisons} interior unison(s).`);});target.append(b);});target.querySelector('button').click();}
  const labels={candidate_limit:'Candidate limit reached',inference_limit:'Inference limit reached',time_limit:'Time limit reached',exhausted:'Search exhausted'};status(`${labels[result.stop]||result.stop} · ${result.candidates_examined} distinct solutions examined.${cantusSearch?' Scores rank the sampled cantus alternatives only.':' Results are not globally ranked.'}`);return result;
}
$('score-file').addEventListener('change',()=>{state.revision++;});
$('import-position').addEventListener('input',()=>{state.revision++;});
$('import-score').addEventListener('click',()=>run(async revision=>{
  const file=$('score-file').files[0];if(!file||file.size>1024*1024)throw new Error('Choose a MusicXML or MXL file of at most 1 MB.');
  const importPosition=$('import-position').value;
  const data=await new Promise((resolve,reject)=>{const reader=new FileReader();reader.onerror=()=>reject(new Error('The score could not be read.'));reader.onload=()=>resolve(String(reader.result).split(',')[1]);reader.readAsDataURL(file);});
  if(revision!==state.revision)return;status('Importing the score…');const result=await request({operation:'fourth_import',data,filename:file.name,position:importPosition});if(revision!==state.revision)return;
  stop();state.revision++;state.lockShape=null;state.cantusLocks=[];state.attackLocks=[];$('allow-exceptions').checked=false;$('position').value=importPosition;state.position=importPosition;
  $('cantus').value=result.imported.cantus.map(inputLabel).join(' ');$('counterpoint').value=formatMeasures(result.imported.measures);renderInputs();clearExceptionResults();
  $('findings').className='empty';$('findings').textContent='Analyze the imported passage to see findings.';status(`Imported ${file.name}. Check the scale; the score has not been analyzed.`);
}));
$('analyze').addEventListener('click',()=>run(async revision=>{const input=base();status('Analyzing the passage…');const result=await request({...input,operation:'fourth_analyze'});if(revision!==state.revision)return;render(input.cantus,input.measures);renderFindings(result.report,result.explanations);status('Analysis complete. The explanation catalog is partial.');}));
$('generate').addEventListener('click',()=>run(revision=>generate(revision)));
$('complete').addEventListener('click',()=>run(revision=>generate(revision,'complete')));
$('generate-cantus').addEventListener('click',()=>run(revision=>generate(revision,'cantus')));
$('export').addEventListener('click',()=>run(async revision=>{const input=base();status('Preparing MusicXML…');const data=await request({...input,operation:'fourth_export'});if(revision!==state.revision)return;const url=URL.createObjectURL(new Blob([data.musicxml],{type:'application/vnd.recordare.musicxml+xml'})),a=document.createElement('a');a.href=url;a.download='musicomp-fourth-species.musicxml';a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);status('MusicXML ready. Open it in MuseScore.');}));
state.position=$('position').value;
$('position').addEventListener('input',()=>{const previous=state.position,requested=$('position').value;if(requested===previous)return;stop();state.revision++;$('play').disabled=true;run(async revision=>{try{const result=await generate(revision);if(!result){$('position').value=previous;renderInputs();status('Position change cancelled because the passage changed.');return;}if(result.candidates.length){state.position=requested;$('import-position').value=requested;return;}$('position').value=previous;renderInputs();const reason=result.stop==='exhausted'?'No solution was found for this cantus.':'The search reached its limit before finding a solution.';status(`${reason} The previous ${previous} counterpoint is still shown.`,true);}catch(error){$('position').value=previous;renderInputs();throw error;}finally{$('play').disabled=false;}});});
renderInputs();
