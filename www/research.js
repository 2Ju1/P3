// Navigation state and focus feedback only; all statistical filtering stays in R.
(function(){
  function update(value){document.querySelectorAll('.story-nav-item').forEach(function(el){
    var active=el.dataset.section===value;el.classList.toggle('active',active);
    if(active)el.setAttribute('aria-current','page');else el.removeAttribute('aria-current');
  });}
  $(document).on('shiny:inputchanged',function(e){if(e.name==='story_nav'){update(e.value);requestAnimationFrame(function(){document.querySelectorAll('.bslib-sidebar-layout > .main').forEach(function(x){x.scrollTop=0;});window.scrollTo(0,0);});}});
  document.addEventListener('click',function(e){var a=e.target.closest('.story-nav-item');if(a){update(a.dataset.section);if(matchMedia('(max-width: 767px)').matches){var toggle=document.querySelector('.bslib-sidebar-layout > .collapse-toggle');if(toggle&&toggle.getAttribute('aria-expanded')==='true')toggle.click();}}});
})();
