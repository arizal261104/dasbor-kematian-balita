// Membuat infografis_v1.png (A3, 300 dpi) dan infografis_v1.pdf dari infografis_v1.html.
// Jalankan dari folder repositori: node infografis/render.js
// Butuh: Playwright, Python 3, dan infografis/lib/plotly.min.js (salin dari paket R plotly).
const { chromium } = require('playwright');
const { spawn } = require('child_process');
const path = require('path');
(async () => {
  const akar = path.resolve(__dirname, '..');
  const server = spawn('python3', ['-m', 'http.server', '8799', '--bind', '127.0.0.1'], { cwd: akar, stdio: 'ignore' });
  await new Promise(r => setTimeout(r, 800));
  const b = await chromium.launch();
  const p = await b.newPage({ viewport: { width: 1754, height: 1240 }, deviceScaleFactor: 2 });
  const galat = [];
  p.on('console', m => m.type() === 'error' && galat.push(m.text()));
  p.on('pageerror', e => galat.push(e.message));
  await p.goto('http://127.0.0.1:8799/infografis/infografis_v1.html');
  await p.waitForSelector('body[data-siap="1"]', { timeout: 20000 });
  await p.evaluate(() => document.fonts.ready);
  await p.waitForTimeout(1500);
  const luber = await p.evaluate(() => [...document.querySelectorAll('.kartu, .faktor, .langkah')]
    .filter(e => e.scrollHeight > e.clientHeight + 1).map(e => (e.querySelector('.kartu-label, h4, .faktor-tag')?.textContent || e.className) + ' +' + (e.scrollHeight - e.clientHeight)));
  await p.screenshot({ path: path.join(__dirname, 'infografis_v1.png') });
  await p.pdf({ path: path.join(__dirname, 'infografis_v1.pdf'), width: '1754px', height: '1240px', printBackground: true, pageRanges: '1' });
  console.log('galat:', galat.length ? galat : 'tidak ada', '| isi terpotong:', luber.length ? luber : 'tidak ada');
  await b.close(); server.kill();
})();
