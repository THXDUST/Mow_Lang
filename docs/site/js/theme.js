(function(){
  const root = document.documentElement;
  const saved = localStorage.getItem('mowTheme');
  if(saved){ root.setAttribute('data-theme', saved); }
  const btn = document.getElementById('themeToggle');
  const year = document.getElementById('year');
  if(year){ year.textContent = new Date().getFullYear(); }
  if(!btn) return;
  btn.addEventListener('click', () => {
    const current = root.getAttribute('data-theme') || 'dark';
    const next = current === 'dark' ? 'light' : 'dark';
    root.setAttribute('data-theme', next);
    localStorage.setItem('mowTheme', next);
  });
})();
