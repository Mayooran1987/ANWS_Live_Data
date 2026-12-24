/* ANWS Last-Known Offline Snapshot Saver (v50) */
(function () {
  if (window.__anwsOfflineSaverLoaded) return;
  window.__anwsOfflineSaverLoaded = true;

  function saveSnapshot() {
    try {
      const nowCard = document.querySelector('.now-card');
      if (!nowCard) return;
      const tempEl = nowCard.querySelector('.now-big-temp');
      const degEl = nowCard.querySelector('.now-deg');
      const condEl = nowCard.querySelector('.now-condition');
      if (!tempEl || !tempEl.textContent.trim() || tempEl.textContent.trim() === '—') return;

      const pills = [];
      nowCard.querySelectorAll('.summary-pill').forEach((el) => {
        const txt = (el.textContent || '').trim();
        if (!txt) return;
        const parts = txt.split(':');
        if (parts.length >= 2) {
          pills.push({ label: parts[0].trim(), value: parts.slice(1).join(':').trim() });
        } else {
          pills.push({ label: 'Info', value: txt });
        }
      });

      const locSelect = document.getElementById('selected_location');
      const location = locSelect ? (locSelect.value || 'Ariviyal Nagar Weather Station') : 'Ariviyal Nagar Weather Station';

      const snap = {
        savedAt: new Date().toISOString(),
        location: location,
        temp: tempEl.textContent.trim() + (degEl ? degEl.textContent.trim() : '°C'),
        condition: condEl ? condEl.textContent.trim() : 'Live Snapshot',
        pills: pills.slice(0, 6)
      };
      localStorage.setItem('anws_last_snapshot', JSON.stringify(snap));
    } catch (e) {
      // Ignore storage quota or privacy-mode errors
    }
  }

  window.addEventListener('load', () => {
    setTimeout(saveSnapshot, 2500);
    setInterval(saveSnapshot, 60000);
  });

  // Also capture whenever Shiny finishes updating outputs
  document.addEventListener('shiny:value', (e) => {
    if (e && e.name === 'now_card_ui') {
      setTimeout(saveSnapshot, 250);
    }
  });
})();
