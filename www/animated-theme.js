/* ANWS Living-Sky Animated Theme Controller (v48) */
(function () {
  if (window.__anwsAnimatedThemeLoaded) return;
  window.__anwsAnimatedThemeLoaded = true;

  function ensureBackdrop() {
    if (document.getElementById('anws-sky-backdrop')) return;
    const sky = document.createElement('div');
    sky.id = 'anws-sky-backdrop';
    sky.innerHTML = '<div class="anws-aurora-blob b1"></div><div class="anws-aurora-blob b2"></div><div class="anws-aurora-blob b3"></div>';
    document.body.prepend(sky);

    const particles = document.createElement('div');
    particles.id = 'anws-particles';
    document.body.prepend(particles);
  }

  function detectSkyState() {
    const h = new Date().getHours();
    const txt = (document.body.innerText || '').toLowerCase();
    if (txt.includes('heavy rain') || txt.includes('drizzle') || txt.includes('shower') || txt.includes('thunder')) {
      return 'rain';
    }
    if (h >= 5 && h < 8 || h >= 17 && h < 19) return 'dawn';
    if (h >= 8 && h < 17) return 'day';
    return 'night';
  }

  function renderParticles(state) {
    const container = document.getElementById('anws-particles');
    if (!container) return;
    container.innerHTML = '';
    const count = state === 'rain' ? 28 : (state === 'night' ? 32 : 0);
    for (let i = 0; i < count; i++) {
      const el = document.createElement('div');
      if (state === 'rain') {
        el.className = 'anws-rain-drop';
        el.style.left = (Math.random() * 100) + '%';
        el.style.animationDuration = (0.7 + Math.random() * 0.6) + 's';
        el.style.animationDelay = (-Math.random() * 2) + 's';
      } else {
        el.className = 'anws-star';
        el.style.left = (Math.random() * 100) + '%';
        el.style.top = (Math.random() * 65) + '%';
        el.style.animationDuration = (2.8 + Math.random() * 3.2) + 's';
        el.style.animationDelay = (-Math.random() * 4) + 's';
      }
      container.appendChild(el);
    }
  }

  function applySkyTheme() {
    const state = detectSkyState();
    const body = document.body;
    body.classList.remove('anws-sky-night', 'anws-sky-dawn', 'anws-sky-day', 'anws-sky-overcast', 'anws-sky-rain');
    body.classList.add('anws-sky-' + state);
    renderParticles(state);
  }

  function revealCards() {
    const cards = document.querySelectorAll('.box, .info-box, .small-box, .glass-card');
    cards.forEach((el, idx) => {
      el.classList.remove('anws-reveal');
      el.style.animationDelay = Math.min(idx * 35, 320) + 'ms';
      // trigger reflow
      void el.offsetWidth;
      el.classList.add('anws-reveal');
    });
  }

  document.addEventListener('visibilitychange', () => {
    document.body.classList.toggle('anws-paused', document.hidden);
  });

  window.addEventListener('load', () => {
    ensureBackdrop();
    applySkyTheme();
    revealCards();
    // Re-evaluate sky every 5 minutes
    setInterval(applySkyTheme, 300000);
    // Re-apply subtle card reveal on sidebar/bottom-nav tab clicks
    document.addEventListener('click', (e) => {
      if (e.target.closest('a[data-toggle="tab"], .mobile-nav-btn')) {
        setTimeout(revealCards, 90);
      }
    });
  });
})();
