// Membuat PNG (300 dpi, A3) dan PDF dari berkas infografis HTML.
// Jalankan dari folder repositori:
//   node infografis/render.js infografis_v1 1754 1240   (A3 lanskap)
//   node infografis/render.js infografis_v2 1400 1980   (A3 potret)
//   TRANSPARAN=1 node infografis/render.js peta_kematian_balita 800 392 4   (argumen ke-4: faktor skala; tanpa itu sisi pendek = 3508 px)
// Butuh Playwright, Python 3, dan folder infografis/lib/ (plotly.min.js dari paket R plotly,
// fa/ dari paket R fontawesome).
const { chromium } = require('playwright');
const { spawn } = require('child_process');
const path = require('path');
const [nama = 'infografis_v2', lebar = '1400', tinggi = '1980', faktor] = process.argv.slice(2);
(async () => {
  const W = +lebar, H = +tinggi, skala = faktor ? +faktor : 3508 / Math.min(W, H);   // bawaan: sisi pendek = 3508 px (A3, 300 dpi)
  const server = spawn('python3', ['-m', 'http.server', '8799', '--bind', '127.0.0.1'], { cwd: path.resolve(__dirname, '..'), stdio: 'ignore' });
  await new Promise(r => setTimeout(r, 800));
  const b = await chromium.launch();
  const p = await b.newPage({ viewport: { width: W, height: H }, deviceScaleFactor: skala });
  const galat = [];
  p.on('console', m => m.type() === 'error' && galat.push(m.text()));
  p.on('pageerror', e => galat.push(e.message));
  p.on('requestfailed', r => galat.push('gagal: ' + r.url()));
  await p.goto(`http://127.0.0.1:8799/infografis/${nama}.html`);
  await p.waitForSelector('body[data-siap="1"]', { timeout: 20000 });
  await p.evaluate(() => document.fonts.ready);
  await p.waitForTimeout(1500);
  const luber = await p.evaluate(() => [...document.querySelectorAll('.kartu, .faktor, .langkah, .paham, .cek')]
    .filter(e => e.scrollHeight > e.clientHeight + 1).map(e => (e.querySelector('.kartu-label, h3, h4')?.textContent || e.className).slice(0, 40) + ' +' + (e.scrollHeight - e.clientHeight)));
  await p.screenshot({ path: path.join(__dirname, nama + '.png'), omitBackground: !!process.env.TRANSPARAN });   // TRANSPARAN=1: latar luar kartu transparan
  await p.pdf({ path: path.join(__dirname, nama + '.pdf'), width: W + 'px', height: H + 'px', printBackground: true, pageRanges: '1' });
  console.log('galat:', galat.length ? galat : 'tidak ada', '| isi terpotong:', luber.length ? luber : 'tidak ada');
  await b.close(); server.kill();
})();
