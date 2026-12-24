// Content pages follow the day or night choice made on the map.
try {
  const saved = localStorage.getItem('theme');
  if (saved === 'day' || saved === 'night') document.documentElement.dataset.theme = saved;
} catch { /* private mode */ }
