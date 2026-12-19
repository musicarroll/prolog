'use strict';
const $ = id => document.getElementById(id);
const state={revision:0,busy:false,position:null,locks:[],cantusLocks:[]};
function pitch(text) {
  const m=/^([a-gA-G])([#b♯♭]?)([0-8])$/.exec(text.trim());
  if (!m) throw new Error(`“${text}” is not a pitch. Use C4, F#4, or Bb3.`);
  const n=m[1].toLowerCase(), a=['#','♯'].includes(m[2])?1:['b','♭'].includes(m[2])?-1:0, o=Number(m[3]);
  const value=12*o+({c:0,d:2,e:4,f:5,g:7,a:9,b:11})[n]+a;
  if(value<9 || value>96) throw new Error(`“${text}” is outside the supported piano range.`);
  return [n,a,o];
}
function notes(text,max) {
  const tokens=text.trim().split(/[\s,]+/).filter(Boolean);
  if(tokens.length<3 || tokens.length>max) throw new Error(`Enter between 3 and ${max} notes.`);
  return tokens.map(pitch);
}
function label(n) {return `${n[0].toUpperCase()}${n[1]===1?'♯':n[1]===-1?'♭':''}${n[2]}`;}
function inputLabel(n) {return `${n[0].toUpperCase()}${n[1]===1?'#':n[1]===-1?'b':''}${n[2]}`;}
function base(withCounter=true) {
  const result={scale:$('scale').value,position:$('position').value,cantus:notes($('cantus').value,32)};
  if(withCounter) {result.counterpoint=notes($('counterpoint').value,63);if(result.counterpoint.length!==2*result.cantus.length-1) throw new Error('Counterpoint must have two notes per cantus measure, except one in the final measure.');}
  return result;
}
function number(id,min,max,integer=false) {const n=$(id).valueAsNumber;if(!Number.isFinite(n)||n<min||n>max||(integer&&!Number.isInteger(n))) throw new Error(`Please check the ${id} value.`);return n;}
function status(message,error=false) {$('status').textContent=message;$('status').classList.toggle('error',error);}
async function request(payload) {const r=await fetch('/api',{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify(payload)});const data=await r.json();if(!r.ok||!data.ok) throw new Error(data.error||'The request failed.');return data;}
async function run(action) {if(state.busy)return;state.busy=true;for(const id of ['analyze','generate','generate-cantus','complete','keep-all','open-all','export','position'])$(id).disabled=true;const revision=state.revision;try{await action(revision);}catch(e){status(e.message||'The request failed.',true);}finally{state.busy=false;for(const id of ['analyze','generate','generate-cantus','complete','keep-all','open-all','export','position'])$(id).disabled=false;}}
function render(cantus,counterpoint) {
  const body=$('passage').tBodies[0];body.replaceChildren();
  const voices=$('position').value==='above'?['counterpoint','cantus']:['cantus','counterpoint'];
  for(const voice of ['measure',...voices]) {
    const tr=document.createElement('tr'),th=document.createElement('th');th.scope='row';th.textContent=voice==='measure'?'Measure':voice==='cantus'?'Cantus':'Counterpoint';tr.append(th);
    for(let i=0;i<cantus.length;i++){const td=document.createElement('td');td.dataset.measure=i;
      if(voice==='measure')td.textContent=String(i+1);
      else if(voice==='cantus')td.textContent=label(cantus[i]);
      else {const first=counterpoint[2*i],second=counterpoint[2*i+1];td.textContent=first?(i===cantus.length-1?label(first):`${label(first)}  ·  ${second?label(second):'—'}`):'—';}
      tr.append(td);}body.append(tr);if(voice!=='measure')appendSpeciesLockRow(body,voice,cantus,counterpoint,2);
  }
}
function renderInputs(){let c=[],p=[];try{c=notes($('cantus').value,32);}catch(_){}try{p=notes($('counterpoint').value,63);}catch(_){}render(c,p);}
function renderFindings(report,explanations,validation){const target=$('findings');target.replaceChildren();target.classList.remove('empty');
  if(validation){const p=document.createElement('p');p.className='finding-summary';p.textContent=validation.sounding_pitch_result==='accepted'?'Passes the existing second-species generator checks by sounding pitch.':'Does not pass the existing second-species generator checks.';if(validation.sounding_pitch_result==='accepted'&&validation.exact_generator_result==='rejected')p.textContent+=' The generator uses different spelling for at least one counterpoint note.';target.append(p);}
  if(!explanations.length){const p=document.createElement('p');p.className='muted';p.textContent='No findings in the evaluated checks. Other checks may remain.';target.append(p);}
  for(const item of explanations){const p=document.createElement('p');p.className='finding';p.textContent=item.text;target.append(p);}
  if(report.cantus_melody){const heading=document.createElement('p');heading.className='finding-summary';heading.textContent='Cantus melody observations (preferences)';target.append(heading);if(!report.cantus_melody.findings.length){const p=document.createElement('p');p.textContent='No concerns in the selected melody checks.';target.append(p);}for(const f of report.cantus_melody.findings){const p=document.createElement('p');p.className='finding';p.textContent=`Measures ${f.measures.join('–')}: ${f.text}`;target.append(p);}const note=document.createElement('p');note.className='hint';note.textContent='Melody assessment is partial. These observations affect ranking when finding cantus alternatives; they do not prohibit a line.';target.append(note);}
  const p=document.createElement('p');p.className='hint';p.textContent=`Not evaluated by the explanation catalog: ${report.not_evaluated.map(x=>x.replaceAll('_',' ')).join(', ')}.`;target.append(p);
}
let audio=null,nodes=[],frame=null,starting=false,voiceBuses={};
function highlight(i){document.querySelectorAll('#passage td[data-measure]').forEach(e=>e.classList.toggle('playing-measure',Number(e.dataset.measure)===i));}
function stop(announce=false){if(frame!==null)cancelAnimationFrame(frame);frame=null;highlight(-1);for(const n of nodes){try{n.stop();}catch(_){}}nodes=[];for(const bus of Object.values(voiceBuses))bus.disconnect();voiceBuses={};$('play').setAttribute('aria-pressed','false');$('play').textContent='▶  Play';if(announce)status('Playback stopped.');}
for(const voice of ['cantus','counterpoint'])$(voice+'-volume').addEventListener('input',()=>{
  const level=number(voice+'-volume',0,200)/100;
  $(voice+'-volume-value').textContent=`${Math.round(level*100)}%`;
  if(voiceBuses[voice])voiceBuses[voice].gain.setTargetAtTime(level,audio.currentTime,.02);
});
async function play(){if(nodes.length){stop(true);return;}if(starting)return;const input=base(),revision=state.revision;const Audio=window.AudioContext||window.webkitAudioContext;if(!Audio)throw new Error('Audio playback is not available in this browser.');if(!audio)audio=new Audio();starting=true;try{await audio.resume();}finally{starting=false;}if(revision!==state.revision)return;
  const start=audio.currentTime+.05,measureDuration=2.4,offsets={c:0,d:2,e:4,f:5,g:7,a:9,b:11};
  const real=new Float32Array(6);
  const waves={cantus:audio.createPeriodicWave(real,new Float32Array([0,1,.3,.18,.1,.05])),
               counterpoint:audio.createPeriodicWave(real,new Float32Array([0,1,.65,.35,.2,.1]))};
  for(const voice of ['cantus','counterpoint']){
    const bus=audio.createGain();bus.gain.value=number(voice+'-volume',0,200)/100;bus.connect(audio.destination);voiceBuses[voice]=bus;
  }
  function sound(note,when,duration,voice){const midi=12*(note[2]+1)+offsets[note[0]]+note[1],gain=audio.createGain();gain.connect(voiceBuses[voice]);gain.gain.setValueAtTime(0,when);gain.gain.linearRampToValueAtTime(.08,when+.025);gain.gain.exponentialRampToValueAtTime(.035,when+.25);gain.gain.setValueAtTime(.035,when+duration-.08);gain.gain.linearRampToValueAtTime(0,when+duration);const osc=audio.createOscillator();osc.setPeriodicWave(waves[voice]);osc.frequency.value=440*Math.pow(2,(midi-69)/12);osc.connect(gain);osc.start(when);osc.stop(when+duration);nodes.push(osc);}
  input.cantus.forEach((n,i)=>sound(n,start+i*measureDuration,measureDuration,'cantus'));
  input.counterpoint.forEach((n,i)=>{const last=i===input.counterpoint.length-1; sound(n,start+(last?(input.cantus.length-1)*measureDuration:i*measureDuration/2),last?measureDuration:measureDuration/2,'counterpoint');});
  $('play').setAttribute('aria-pressed','true');$('play').textContent='■  Stop';status('Playing the current passage with simple tones.');
  function follow(){const elapsed=audio.currentTime-start;if(elapsed>=input.cantus.length*measureDuration){stop();status('Playback finished.');return;}highlight(elapsed<0?-1:Math.floor(elapsed/measureDuration));frame=requestAnimationFrame(follow);}frame=requestAnimationFrame(follow);
}
$('play').addEventListener('click',()=>play().catch(e=>status(e.message,true)));window.addEventListener('beforeunload',()=>stop());
for(const id of ['cantus','counterpoint','scale','seed','limit','contrary','parallel'])$(id).addEventListener('input',()=>{stop();state.revision++;renderInputs();$('alternatives').className='empty';$('alternatives').textContent='Generated solutions will appear here.';$('findings').className='empty';$('findings').textContent='Analyze the updated passage to see its findings.';status('Passage changed. Analyze or generate again.');});
$('analyze').addEventListener('click',()=>run(async revision=>{const input=base();status('Analyzing the passage…');const result=await request({...input,operation:'second_analyze'});if(revision!==state.revision)return;render(input.cantus,input.counterpoint);renderFindings(result.report,result.explanations,result.validation);status('Analysis complete. Findings cover the listed checks.');}));
async function generate(revision,mode='counterpoint'){const input=mode==='complete'?completionInput():base(mode==='cantus'),seed=number('seed',0,1000000,true),candidate_limit=number('limit',1,8,true),weights={contrary_motion:number('contrary',0,20),parallel_imperfect_run:number('parallel',0,20)};status(mode==='complete'?'Searching for completions…':mode==='cantus'?'Searching for cantus alternatives…':'Searching for counterpoint alternatives…');const response=await request({...input,operation:mode==='complete'?'second_complete':mode==='cantus'?'second_generate_cantus':'second_generate',seed,candidate_limit,weights});if(revision!==state.revision)return null;const result=response.result,target=$('alternatives');target.replaceChildren();
  if(!result.candidates.length){target.className='empty';target.textContent=result.stop==='exhausted'?'No solutions found under the current constraints.':'No solutions found within this search limit; a solution may still exist.';}
  else{if(mode==='counterpoint'){state.locks=[];state.cantusLocks=[];}target.className='alternative-list';result.candidates.forEach((candidate,i)=>{const b=document.createElement('button');b.type='button';b.className='alternative';b.textContent=`Solution ${i+1} · Score ${candidate.score}`;b.addEventListener('click',()=>{stop();state.revision++;$('counterpoint').value=candidate.counterpoint.map(inputLabel).join(' ');if(candidate.cantus)$('cantus').value=candidate.cantus.map(inputLabel).join(' ');target.querySelectorAll('button').forEach(x=>x.classList.remove('selected'));b.classList.add('selected');render(candidate.cantus||input.cantus,candidate.counterpoint);renderFindings(candidate.analysis,candidate.explanations,null);const pieces=candidate.contributions.map(c=>`${c.rule.replaceAll('_',' ')}: ${c.score}`).join(' · ');const breakdown=document.createElement('p');breakdown.className='finding-summary';breakdown.textContent=`Score ${candidate.score} · ${pieces}`;$('findings').prepend(breakdown);status(`Solution ${i+1} selected. ${pieces}. Scores rank this sample only.`);});target.append(b);});target.querySelector('button').click();}
  const labels={candidate_limit:mode==='cantus'?'Candidate sample limit reached':'Candidate limit reached',inference_limit:'Inference limit reached',time_limit:'Time limit reached',exhausted:'Search exhausted'};status(`${labels[result.stop]||result.stop} · ${result.candidates_examined} distinct solutions examined${mode==='cantus'?` · ${result.candidates.length} shown`:''}. Scores rank this sample only.`);return result;
}
$('generate').addEventListener('click',()=>run(revision=>generate(revision)));
$('complete').addEventListener('click',()=>run(revision=>generate(revision,'complete')));
$('generate-cantus').addEventListener('click',()=>run(revision=>generate(revision,'cantus')));
$('export').addEventListener('click',()=>run(async revision=>{const input=base();status('Preparing MusicXML…');const data=await request({...input,operation:'second_export'});if(revision!==state.revision)return;const url=URL.createObjectURL(new Blob([data.musicxml],{type:'application/vnd.recordare.musicxml+xml'})),a=document.createElement('a');a.href=url;a.download='musicomp-second-species.musicxml';a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);status('MusicXML ready. Open it in MuseScore.');}));
state.position=$('position').value;
$('position').addEventListener('input',()=>{
  const previous=state.position, requested=$('position').value;
  if(requested===previous)return;
  stop();state.revision++;
  $('play').disabled=true;
  $('findings').className='empty';$('findings').textContent='Analyze the new passage to see its findings.';
  run(async revision=>{
    try {
      const result=await generate(revision);
      if(!result){$('position').value=previous;renderInputs();status('Position change cancelled because the passage changed.');return;}
      if(result.candidates.length){state.position=requested;return;}
      $('position').value=previous;renderInputs();
      const reason=result.stop==='exhausted'?'No solution was found for this cantus.':'The search reached its limit before finding a solution.';
      status(`${reason} The previous ${previous} counterpoint is still shown.`,true);
    } catch(error) {
      $('position').value=previous;renderInputs();
      throw error;
    } finally {
      $('play').disabled=false;
    }
  });
});
renderInputs();
