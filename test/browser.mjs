// Reads the sample screenshots in Chromium and compares the page with their labels.
// Usage: node test/browser.mjs [samples directory] [directory for pictures of the page]
// Needs `npm run data` and `npm run build` first.
import {createServer} from 'node:http';
import {readFile, readdir} from 'node:fs/promises';
import {extname, join, normalize} from 'node:path';
import {chromium} from 'playwright';

const [samples = 'samples/screenshots', pictures] = process.argv.slice(2);
const site = 'resources/public';
const types = {'.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.json': 'application/json'};

const server = createServer(async (request, response) => {
  const asked = normalize(new URL(request.url, 'http://localhost').pathname);
  const path = asked === '/' ? '/index.html' : asked;
  try {
    const body = await readFile(join(site, path));
    response.writeHead(200, {'content-type': types[extname(path)] ?? 'application/octet-stream'});
    response.end(body);
  } catch {
    response.writeHead(404).end();
  }
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));

function labels(edn) {
  const field = name => edn.match(new RegExp(`:${name}\\s+:?([\\w-]+)`))[1];
  const solo = ['scenario', 'case'].includes(field('mode'));
  const team = field('team');
  const colours = {mine: solo ? 'gold' : team, theirs: team === 'red' ? 'blue' : 'red'};
  const cards = [...edn.matchAll(/\[(?:"([^"]*)"|nil)((?: :[\w-]+)*)\]/g)].map(([, word = '', rest]) => {
    const [owner = 'unknown', revealed] = rest.trim().split(' ').filter(Boolean).map(s => s.slice(1));
    return {word, colour: colours[owner] ?? owner, revealed: revealed === 'revealed'};
  });
  return {columns: Number(field('cols')), role: field('role'), cards};
}

function shown() {
  const known = ['red', 'blue', 'gold', 'neutral', 'assassin', 'unknown'];
  return {
    columns: getComputedStyle(document.querySelector('.board')).gridTemplateColumns.split(' ').length,
    cards: [...document.querySelectorAll('.board .card')].map(card => ({
      word: card.querySelector('input')?.value ?? card.querySelector('span').textContent,
      colour: known.find(colour => card.classList.contains(colour)),
      revealed: card.classList.contains('revealed'),
    })),
  };
}

// Words whose text reaches outside the pale strip on their card.
function overflowing() {
  return [...document.querySelectorAll('.board .card span')].filter(span => {
    const range = document.createRange();
    range.selectNodeContents(span);
    const text = range.getBoundingClientRect();
    const strip = span.getBoundingClientRect();
    return text.width > 0 && (text.left < strip.left - 0.5 || text.right > strip.right + 0.5
      || text.top < strip.top - 0.5 || text.bottom > strip.bottom + 0.5);
  }).map(span => `${span.textContent} at ${span.style.fontSize}`);
}

const browser = await chromium.launch();
let failed = false;

async function check(name, [view, viewport]) {
  const wanted = labels(await readFile(join(samples, `${name}.edn`), 'utf8'));
  const page = await browser.newPage({viewport});
  const problems = [];
  page.on('pageerror', error => problems.push(`page error: ${error.message}`));
  page.on('console', message => message.type() === 'error' && problems.push(`console: ${message.text()}`));
  try {
    await page.goto(`http://127.0.0.1:${server.address().port}/`);
    await page.locator('input[type=file]:enabled').setInputFiles(join(samples, `${name}.png`), {timeout: 60000});
    const status = page.locator('p.screenshot:not(.tip)');
    await status.waitFor({timeout: 60000});
    await page.locator(wanted.role === 'spymaster' ? '.answers ol li' : '.guesses li').first().waitFor({timeout: 60000});
    const found = await page.evaluate(shown);
    if (found.columns !== wanted.columns) problems.push(`${found.columns} columns, not ${wanted.columns}`);
    if (found.cards.length !== wanted.cards.length) problems.push(`${found.cards.length} cards, not ${wanted.cards.length}`);
    wanted.cards.forEach((card, i) => {
      if (JSON.stringify(card) !== JSON.stringify(found.cards[i])) {
        problems.push(`card ${i + 1}: ${JSON.stringify(found.cards[i])}, not ${JSON.stringify(card)}`);
      }
    });
    const turned = {width: viewport.height, height: viewport.width};
    for (const [mode, size] of [['Type words', viewport], ['Type words', turned], [/Colour cards|Mark guessed/, viewport]]) {
      await page.setViewportSize(size);
      await page.getByRole('button', {name: mode}).click();
      await page.evaluate(() => new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done))));
      const cut = await page.evaluate(overflowing);
      if (cut.length) problems.push(`${mode} at ${size.width}px, cut off: ${cut.join(', ')}`);
      if (pictures) await page.locator('.board').screenshot({path: join(pictures, `${name}-${view}-${size.width}-${mode === 'Type words' ? 'words' : 'colours'}.png`)});
    }
    const overflow = await page.evaluate(() => document.documentElement.scrollWidth - innerWidth);
    if (overflow > 0) problems.push(`page is ${overflow}px too wide`);
    console.log(`${problems.length ? 'FAIL' : 'ok  '} ${name} (${view}): ${await status.textContent()}`);
    if (pictures) await page.screenshot({path: join(pictures, `${name}-${view}.png`), fullPage: true});
  } catch (error) {
    problems.push(error.message);
    console.log(`FAIL ${name} (${view})`);
  }
  problems.forEach(problem => console.log(`     ${problem}`));
  failed ||= problems.length > 0;
  await page.close();
}

async function checkTyping() {
  const page = await browser.newPage();
  await page.goto(`http://127.0.0.1:${server.address().port}/`);
  const card = page.locator('.card input').first();
  await card.fill('star ship');
  await card.evaluate(input => input.setSelectionRange(4, 4));
  await page.keyboard.type('abc');
  await page.keyboard.press('Backspace');
  const found = await card.evaluate(input => `${input.value} ${input.selectionStart}`);
  const right = found === 'STARAB SHIP 6';
  console.log(`${right ? 'ok  ' : 'FAIL'} typing in the middle of a word: ${found}`);
  failed ||= !right;
  await page.close();
}

const names = (await readdir(samples)).filter(file => file.endsWith('.edn')).map(file => file.slice(0, -4));
const views = Object.entries({desktop: {width: 1280, height: 900}, phone: {width: 390, height: 844}});
const waiting = names.flatMap(name => views.map(view => [name, view]));
await Promise.all(Array.from({length: 3}, async () => {
  while (waiting.length) await check(...waiting.shift());
}));
await checkTyping();
await browser.close();
server.close();
process.exitCode = failed || names.length === 0 ? 1 : 0;
