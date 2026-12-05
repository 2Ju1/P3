(function(){
function init(){
 if(document.documentElement.dataset.prismTalkBound==='true')return;
 document.documentElement.dataset.prismTalkBound='true';
 var scenes=Array.from(document.querySelectorAll('.talk-scene'));if(!scenes.length)return;
 var seconds=[45,75,60,90,85,90,65,55,35],step=0;
 function time(s){return Math.floor(s/60)+':'+String(s%60).padStart(2,'0');}
 function show(n){step=Math.max(0,Math.min(scenes.length-1,n));scenes.forEach(function(el,i){el.classList.toggle('is-current',i===step);el.hidden=i!==step;});
 document.querySelectorAll('[data-talk-go]').forEach(function(el,i){el.classList.toggle('is-current',i===step);el.setAttribute('aria-current',i===step?'step':'false');});
 var start=seconds.slice(0,step).reduce(function(a,b){return a+b;},0);document.getElementById('talk-position').textContent=String(step+1).padStart(2,'0')+' / 09 · '+time(start)+'–'+time(start+seconds[step]);
 document.getElementById('talk-prev').disabled=step===0;document.getElementById('talk-next').disabled=step===scenes.length-1;
 window.scrollTo(0,0);requestAnimationFrame(function(){if(window.jQuery)jQuery(window).trigger('resize');});}
 document.getElementById('talk-prev').addEventListener('click',function(){show(step-1);});document.getElementById('talk-next').addEventListener('click',function(){show(step+1);});
 document.querySelectorAll('[data-talk-go]').forEach(function(el){el.addEventListener('click',function(){show(Number(el.dataset.talkGo));});});
 document.getElementById('talk-mode-toggle').addEventListener('click',function(){var presenting=document.documentElement.classList.toggle('presentation-active');this.textContent=presenting?'상세 분석 보기':'10분 발표로 돌아가기';this.setAttribute('aria-pressed',String(!presenting));window.scrollTo(0,0);if(window.jQuery)jQuery(window).trigger('resize');});
 document.addEventListener('keydown',function(e){if(!document.documentElement.classList.contains('presentation-active')||e.altKey||e.ctrlKey||e.metaKey||/INPUT|TEXTAREA|SELECT|BUTTON/.test(e.target.tagName)||e.target.isContentEditable)return;if(e.key==='ArrowRight'){e.preventDefault();show(step+1);}if(e.key==='ArrowLeft'){e.preventDefault();show(step-1);}});
 show(0);
}
if(document.readyState==='loading')document.addEventListener('DOMContentLoaded',init);else init();
})();
