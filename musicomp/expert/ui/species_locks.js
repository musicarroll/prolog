'use strict';
// Shared by the second- and third-species measure tables.
function appendSpeciesLockRow(body, voice, cantus, counterpoint, beats) {
  const cantusRow=voice==='cantus',line=cantusRow?cantus:counterpoint;
  const key=cantusRow?'cantusLocks':'locks';
  if(state[key].length!==line.length)state[key]=line.map(()=>true);
  const row=document.createElement('tr'),heading=document.createElement('th');
  heading.scope='row';heading.textContent=cantusRow?'Keep cantus':'Keep counterpoint';row.append(heading);
  for(let i=0;i<cantus.length;i++){
    const cell=document.createElement('td');cell.dataset.measure=i;
    const start=cantusRow?i:beats*i,count=cantusRow||i===cantus.length-1?1:beats;
    for(let beat=0;beat<count;beat++){
      const index=start+beat;if(!line[index])continue;
      const box=document.createElement('input');box.type='checkbox';box.className='lock-box';box.checked=state[key][index];
      box.disabled=counterpoint.length!==beats*(cantus.length-1)+1;
      box.setAttribute('aria-label',`Keep ${voice} note, measure ${i+1}${cantusRow?'':`, beat ${beat+1}`}`);
      box.addEventListener('change',()=>{state[key][index]=box.checked;speciesLocksChanged();});cell.append(box);
    }
    row.append(cell);
  }
  body.append(row);
}
function speciesLocksChanged(){
  stop();state.revision++;
  $('alternatives').className='empty';$('alternatives').textContent='Generated solutions will appear here.';
  status('Keep/open choices changed. Complete open notes to search for alternatives.');
}
for(const [id,keep] of [['keep-all',true],['open-all',false]]){
  document.addEventListener('DOMContentLoaded',()=>$(id).addEventListener('click',()=>{
    state.locks.fill(keep);state.cantusLocks.fill(keep);speciesLocksChanged();renderInputs();
  }));
}
function completionInput(){
  const input=base();
  if(state.locks.length!==input.counterpoint.length || state.cantusLocks.length!==input.cantus.length ||
     (state.locks.every(Boolean)&&state.cantusLocks.every(Boolean)))throw new Error('Open at least one note before completing.');
  return {...input,locked:[...state.locks],cantus_locked:[...state.cantusLocks]};
}
