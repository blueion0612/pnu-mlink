(() => {
 const get=id=>document.getElementById(id)
 const tick=()=>{get('clock').textContent=new Intl.DateTimeFormat('ko-KR',{timeZone:'Asia/Seoul',month:'long',day:'numeric',weekday:'short',hour:'2-digit',minute:'2-digit',hourCycle:'h23'}).format(new Date())+' KST'}
 tick();setInterval(tick,15000)
 const sendDay=()=>Shiny.setInputValue('ride_day',get('day').value,{priority:'event'})
 get('day').addEventListener('change',sendDay)
 $(document).on('shiny:connected',()=>{
   sendDay()
   for(const field of ['walk','buffer']){
     const el=get(field)
     try {let x=localStorage.getItem('mlink-'+field)
       if(x!==null&&/^\d+$/.test(x)&&Number(x)<=120){el.value=x;$(el).trigger('change')}
     } catch{}
     $(el).on('change',()=>{try{localStorage.setItem('mlink-'+field,el.value)}catch{}})
   }
 })
 Shiny.addCustomMessageHandler('setDay',v=>{get('day').value=v;sendDay()})
 Shiny.addCustomMessageHandler('focusResult',flag=>{if(flag&&innerWidth<850)get('results').scrollIntoView({behavior:'smooth'})})
 document.addEventListener('click',async e=>{
   const btn=e.target.closest('[data-copy]')
   if(!btn)return
   const value=btn.dataset.copy,old=btn.innerHTML
   try {await navigator.clipboard.writeText(value);btn.textContent='복사 완료'}
   catch {window.prompt('열차 정보를 복사하세요',value)}
   setTimeout(()=>{btn.innerHTML=old},1700)
 })
})()
