// Run against a disposable register, never the developer's journal.
const assert = require('node:assert/strict');
const { execFileSync, spawn } = require('node:child_process');
const { once } = require('node:events');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { chromium } = require('playwright-core');

async function run() {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'mnemosyne-web-'));
  const app = path.resolve(__dirname, '../bin/mnemo');
  const db = path.join(dir, 'register.log');
  const env = { ...process.env, MNEMOSYNE_ROOT: dir, MNEMOSYNE_DB: db, MNEMOSYNE_PORT: '25223' };
  delete env.MNEMOSYNE_KEY_FILE;
  delete env.MNEMOSYNE_BACKUP_KEY_FILE;
  let server, browser;
  try {
    execFileSync(app, ['scan'], { env });
    const first = fs.readFileSync(db);
    server = spawn(app, ['web'], { env, stdio: ['ignore', 'pipe', 'inherit'] });
    const url = `http://127.0.0.1:${env.MNEMOSYNE_PORT}/`;
    await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error('Web startup timeout')), 60000);
      server.once('exit', () => { clearTimeout(timer); reject(Error('Web server exited')); });
      server.stdout.on('data', chunk => {
        if (chunk.toString().includes(url)) { clearTimeout(timer); resolve(); }
      });
    });
    browser = await chromium.launch({ executablePath: process.env.CHROMIUM || '/usr/bin/chromium' });
    const errors = [];
    async function open(width) {
      const page = await browser.newPage({ viewport: { width, height: 850 } });
      page.setDefaultTimeout(5000);
      page.on('pageerror', error => errors.push(error.message));
      page.on('console', msg => { if (msg.type() === 'error') errors.push(msg.text()); });
      const ready = page.waitForEvent('console', { predicate: m => m.text().includes('synchronized initial') });
      await page.goto(url);
      await ready;
      assert.equal(await page.evaluate(() => document.body.scrollWidth > innerWidth), false);
      return page;
    }
    const page = await open(1280), other = await open(390);
    const op = name => page.locator(`[data-param-op="${name}"]`).first().click();
    const snapshot = await page.locator('.stepper code').textContent();
    assert.ok(first.equals(fs.readFileSync(db)), 'opening the web register must not append');
    // A separate CLI process can write while the web views stay pinned.
    const marker = 'Notebook <em>literal</em> & annotation';
    execFileSync(app, ['capture', 'mnemosyne'], { env, input: marker });
    const last = fs.readFileSync(db);
    assert.ok(last.length > first.length);
    await op('refresh');
    await page.locator('.bookmark p').filter({ hasText: marker }).waitFor();
    assert.equal(await page.locator('.bookmark p em').count(), 0);
    assert.equal(await other.locator('.stepper code').textContent(), snapshot);
    assert.equal(await other.getByText(marker).count(), 0);
    await op('earlier');
    await page.getByText('Historical', { exact: true }).waitFor();
    assert.equal(await page.locator('.stepper code').textContent(), snapshot);
    assert.equal(await page.getByText(marker).count(), 0);
    await op('latest');
    await page.locator('.bookmark p').filter({ hasText: marker }).waitFor();
    await page.locator('nav [data-param-arg="journal"]').click();
    await page.getByRole('searchbox').fill('annotation');
    await page.locator('.pager small').filter({ hasText: '1–1 of 1' }).waitFor();
    await op('open');
    await page.locator('article pre').filter({ hasText: marker }).waitFor();
    await op('back');
    await page.getByRole('searchbox').waitFor();
    assert.equal(await page.getByRole('searchbox').inputValue(), 'annotation');
    assert.ok(last.equals(fs.readFileSync(db)), 'history and search must not append');
    assert.deepEqual(errors, []);
    console.log('PASS: independent snapshots, CLI writes, refresh, history, escaping and search');
  } finally {
    if (browser) await browser.close();
    if (server && server.exitCode === null && server.signalCode === null) {
      const stopped = once(server, 'exit');
      server.kill('SIGTERM');
      await stopped;
    }
    fs.rmSync(dir, { recursive: true, force: true });
  }
}

run().catch(error => { console.error(error); process.exitCode = 1; });
