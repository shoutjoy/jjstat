'use strict';
(() => {
  const cfg=window.MDPRO_CONFIG||{},$=id=>document.getElementById(id);
  const origin='https://mdproviewer.vercel.app',viewer=$('viewer');
  const heading='# R AI · '+String(cfg.provider||'AI').toUpperCase()+'\n';
  const url=new URL(origin+'/');
  // A dedicated new document avoids writing into a recovered personal document.
  url.searchParams.set('content',heading);url.searchParams.set('title','R-AI-'+new Date().toISOString().replace(/[:.]/g,'-')+'.md');
  $('question').src=cfg.question_url;
  $('title').textContent=String(cfg.provider||'R AI').toUpperCase()+' · AI 질문창';
  let loaded=false,frameSeen=false,failed=false,enabled=true,fetching=false,busy=false,active=false;
  let sequence=0,pending=null,lastCursor=null,total=0,archive=heading,job=null,viewerTouched=false;
  const jobs=new Map(),queue=[];
  function status(text,error=false){$('connection').textContent=text;$('connection').dataset.error=String(error);}
  function lock(value){if(viewer.inert!==value)viewer.inert=value;viewer.style.pointerEvents=value?'none':'';$('lock').hidden=!value;}
  function trackViewerInteraction(){if(loaded&&!active&&!busy&&document.activeElement===viewer)viewerTouched=true;}
  window.addEventListener('blur',()=>setTimeout(trackViewerInteraction,0));
  function setMDPro(open){document.body.classList.toggle('mdpro-collapsed',!open);$('mdpro-toggle').setAttribute('aria-expanded',String(open));$('mdpro-toggle').title=open?'MD Pro Viewer 접기':'MD Pro Viewer 열기';}
  $('mdpro-toggle').onclick=()=>setMDPro(document.body.classList.contains('mdpro-collapsed'));
  setMDPro(false);
  function fail(message){failed=true;status(message+' · 왼쪽 질문창은 계속 사용할 수 있습니다.',true);lock(false);$('toggle').disabled=true;}
  function send(markdown,mode,probe=false,resync=false) {
    return new Promise((resolve,reject)=>{
      const requestId='r-ai-'+Date.now()+'-'+(++sequence);
      const timer=setTimeout(()=>{pending=null;reject(Error('Viewer 수신 확인 시간이 초과되었습니다. 중복 삽입 방지를 위해 재전송하지 않습니다'));},15000);
      pending={requestId,resolve,reject,timer,probe,expected:probe||resync?null:(lastCursor===null?heading.length:lastCursor)+markdown.length};
      viewer.contentWindow.postMessage({source:'ai-jena-mdpro-parent',action:'insert',requestId,payload:{markdown,mode}},origin);
    });
  }
  window.addEventListener('message',event=>{
    const msg=event.data;
    if(event.origin!==origin||event.source!==viewer.contentWindow||!pending||!msg||msg.source!=='ai-jena-mdpro-frame'||msg.requestId!==pending.requestId)return;
    const sent=pending;pending=null;clearTimeout(sent.timer);
    const cursor=msg.result?.cursor;
    if(!msg.ok||!Number.isInteger(cursor))return sent.reject(Error(msg.error||'Viewer 문서에 기록하지 못했습니다'));
    if(sent.expected!==null&&cursor!==sent.expected){console.error('MDPro cursor mismatch',{expected:sent.expected,actual:cursor,previous:lastCursor});return sent.reject(Error('Viewer 커서가 변경되어 문서 전송을 중단했습니다'));}
    if(!sent.probe)lastCursor=cursor;sent.resolve(cursor);
  });
  function consume(snapshot) {
    const id=snapshot.job_id||snapshot.id||(snapshot.markdown?'restored':null);
    active=!!snapshot.running;
    if(!id)return;
    const text=String(snapshot.markdown||'');
    if(!jobs.has(id)) {
      const parent=snapshot.continued_from&&jobs.get(snapshot.continued_from);
      // Continue only when the preceding answer is already the document's last entry.
      const parentText=parent&&(parent.latest||parent.text);
      const continued=parent&&!viewerTouched&&job===snapshot.continued_from&&text.startsWith(parentText);
      const entry={id,text:continued?parentText:'',header:continued?'':'\n\n## '+String(snapshot.provider||cfg.provider||'AI').toUpperCase()+' · '+String(snapshot.question||'복원된 응답').replace(/\r?\n/g,' ')+'\n\n',started:!!continued};
      entry.resync=viewerTouched;viewerTouched=false;
      jobs.set(id,entry);queue.push(entry);
    }
    const entry=jobs.get(id);
    if(!text.startsWith(entry.text))return fail('이미 전달한 응답의 원문이 변경되었습니다');
    entry.latest=text;job=id;
  }
  async function flush() {
    if(busy||!loaded||failed||!enabled)return;
    busy=true;
    try {
      while(queue.length&&!failed&&enabled) {
        const entry=queue[0];
        const delta=(entry.latest||entry.text).slice(entry.text.length);
        if(!entry.started||delta) {
          lock(true);
          const chunk=(entry.started?'':entry.header)+delta;
          await send(chunk,lastCursor===null||entry.resync?'document-end':'cursor',false,entry.resync);
          entry.resync=false;
          entry.started=true;entry.text+=delta;archive+=chunk;total+=delta.length;
          $('count').textContent=total.toLocaleString()+'자 전달';
        }
        if(queue.length>1)queue.shift();else break;
      }
      if(!failed) {
        // Never unlock while a generated delta or its acknowledgement is outstanding.
        lock(active);
        status(active?'실시간 기록 중…':total?'전달 완료 · 다음 질문도 같은 문서에 누적됩니다':'연결됨 · 왼쪽 질문창에서 질문을 실행하세요');
      }
    } catch(e){fail(e.message);} finally{busy=false;}
  }
  async function poll() {
    if(fetching||failed)return;fetching=true;
    try {
      trackViewerInteraction();
      const response=await fetch('api/state',{cache:'no-store'});
      if(!response.ok)throw Error('질문창 상태를 가져오지 못했습니다');
      const snapshot=await response.json();
      if(enabled&&!failed){
        for(const record of snapshot.completed||[]){consume(record);if(failed)return;}
        consume(snapshot);if(failed)return;
        if(active)lock(true);await flush();
      }
    }catch(e){fail(e.message);}finally{fetching=false;}
  }
  viewer.addEventListener('load',async()=>{
    if(frameSeen)return fail('Viewer가 새로 열려 문서 연결을 중단했습니다. 누적 MD를 저장하고 새 연결 창을 여세요');
    frameSeen=true;status('Viewer 문서 초기화 확인 중…');
    // Viewer has an async onload: iframe load fires BEFORE its URL document is
    // installed. Empty document-end writes read its end cursor without changing
    // either the initially empty textarea or our newline-terminated heading.
    // A matching cursor acknowledges URL import completion, not merely transport.
    const deadline=Date.now()+45000;
    try {
      while(!failed&&Date.now()<deadline) {
        const cursor=await send('','document-end',true);
        if(failed)return;
        if(cursor===heading.length){loaded=true;$('toggle').disabled=false;await flush();return;}
        await new Promise(resolve=>setTimeout(resolve,220));
      }
      if(!failed)fail('Viewer 문서 초기화를 확인하지 못했습니다');
    }catch(e){fail(e.message);}
  });
  // Disable interaction before loading; its receiver focuses its editor on every delta.
  lock(true);viewer.src=url.href;
  $('toggle').onclick=()=>{
    if(busy||active){status('현재 응답을 왼쪽에서 중지하거나 완료한 뒤 연결을 끊어 주세요');return;}
    enabled=false;$('toggle').textContent='연결 해제됨';$('toggle').disabled=true;
    lock(false);status('연결 해제됨 · Viewer에서 문서를 편집·저장할 수 있습니다. 새 연결은 R에서 *_md()를 실행하세요');
  };
  $('download').onclick=()=>{
    const href=URL.createObjectURL(new Blob([archive],{type:'text/markdown;charset=utf-8'}));
    const a=document.createElement('a');a.href=href;a.download='R-AI-'+new Date().toISOString().replace(/[:.]/g,'-')+'.md';a.click();setTimeout(()=>URL.revokeObjectURL(href),1000);
  };
  // Resizing changes only the shell layout; question/Viewer state is preserved.
  const divider=$('divider'),main=document.querySelector('main');
  const size=event=>{const rect=main.getBoundingClientRect();if(innerWidth>850){const x=Math.max(25,Math.min(65,(event.clientX-rect.left)/rect.width*100));main.style.gridTemplateColumns=x+'fr 8px '+(100-x)+'fr';}else{const y=Math.max(25,Math.min(65,(event.clientY-rect.top)/rect.height*100));main.style.gridTemplateRows=y+'fr 7px '+(100-y)+'fr';}};
  divider.onpointerdown=e=>{divider.setPointerCapture(e.pointerId);divider.onpointermove=size;};
  divider.onpointerup=()=>{divider.onpointermove=null;};
  divider.onkeydown=e=>{if(!['ArrowLeft','ArrowRight','ArrowUp','ArrowDown'].includes(e.key))return;e.preventDefault();const rect=main.getBoundingClientRect(),d=divider.getBoundingClientRect(),sign=['ArrowLeft','ArrowUp'].includes(e.key)?-30:30;size({clientX:d.x+sign,clientY:d.y+sign});};
  window.addEventListener('resize',()=>{main.style.gridTemplateColumns='';main.style.gridTemplateRows='';});
  window.MDProMirror={get state(){return {loaded,failed,enabled,total,archive,active};}};
  poll();setInterval(poll,220);
})();
