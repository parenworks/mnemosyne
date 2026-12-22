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
    const fixture = path.join(dir, 'example');
    execFileSync('git', ['init', '-q', '-b', 'main', fixture]);
    execFileSync('git', ['-C', fixture, 'remote', 'add', 'origin', 'https://github.com/example/tools.git']);
    fs.copyFileSync(path.join(__dirname, 'fixture-gh.py'), path.join(dir, 'gh'));
    fs.chmodSync(path.join(dir, 'gh'), 0o700);
    env.PATH = dir + path.delimiter + env.PATH;
    execFileSync(app, ['scan'], { env });
    // Give the debounced journal search a non-matching row to filter out.
    execFileSync(app, ['capture', 'mnemosyne'], { env, input: 'Earlier test note' });
    execFileSync(app, ['sync', 'example'], { env });
    const first = fs.readFileSync(db);
    const scheduled = process.argv.includes('--scheduled');
    const edit = scheduled || process.argv.includes('--edit');
    const webEnv = { ...env, MNEMOSYNE_SCAN_SECONDS: '0', MNEMOSYNE_SYNC_SECONDS: scheduled ? '4' : '0',
      MNEMOSYNE_PROJECTS: 'example', FIXTURE_CLOSED: scheduled ? '1' : '' };
    server = spawn(app, edit ? ['web', '--edit'] : ['web'], { env: webEnv, stdio: ['ignore', 'pipe', 'inherit'] });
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
    const page = await open(1280);
    if (scheduled) {
      await page.locator('nav [data-param-arg="issues"]').click();
      await page.locator('.row .badge').filter({ hasText: 'Closed' }).waitFor({ timeout: 20000 });
      assert.deepEqual(errors, []);
      console.log('PASS: scheduled project sync published confirmed closure');
      return;
    }
    const other = await open(390), live = await open(1024);
    const op = name => page.locator(`[data-param-op="${name}"]`).first().click();
    const snapshot = await page.locator('.stepper code').textContent();
    await other.locator('[data-param-op="earlier"]').click();
    await other.getByText('Historical', { exact: true }).waitFor();
    const pinned = await other.locator('.stepper code').textContent();
    assert.ok(first.equals(fs.readFileSync(db)), 'opening the web register must not append');
    // A separate CLI process can write while the web views stay pinned.
    const marker = 'Notebook <em>literal</em> & annotation';
    execFileSync(app, ['capture', 'mnemosyne'], { env, input: marker });
    const last = fs.readFileSync(db);
    assert.ok(last.length > first.length);
    await live.locator('.bookmark .excerpt').filter({ hasText: marker }).waitFor();
    await page.locator('.bookmark .excerpt').filter({ hasText: marker }).waitFor();
    assert.equal(await page.locator('.bookmark .excerpt em').count(), 0);
    assert.equal(await other.locator('.stepper code').textContent(), pinned);
    assert.equal(await other.getByText(marker).count(), 0);
    await page.locator('.timeline').getByText(snapshot, { exact: true }).click();
    await page.getByText('Historical', { exact: true }).waitFor();
    assert.equal(await page.locator('.stepper code').textContent(), snapshot);
    assert.equal(await page.getByText(marker).count(), 0);
    await op('latest');
    await page.locator('.bookmark .excerpt').filter({ hasText: marker }).waitFor();
    await page.getByRole('button', { name: 'Read entry' }).click();
    await page.locator('article pre').filter({ hasText: marker }).waitFor();
    await page.locator('nav [data-param-arg="journal"]').click();
    await page.getByRole('searchbox').fill('annotation');
    await page.locator('.pager small').filter({ hasText: '1–1 of 1' }).waitFor();
    await op('open');
    await page.locator('article pre').filter({ hasText: marker }).waitFor();
    await op('back');
    await page.getByRole('searchbox').waitFor();
    assert.equal(await page.getByRole('searchbox').inputValue(), 'annotation');
    assert.ok(last.equals(fs.readFileSync(db)), 'history and search must not append');
    await page.locator('nav [data-param-arg="issues"]').click();
    await page.locator('.row').filter({ hasText: 'Handle resize' }).click();
    const status = text => page.locator('.detail .eyebrow').filter({ hasText: text }).waitFor();
    await status('Open');
    execFileSync(app, ['sync', 'example'], { env: { ...env, FIXTURE_CLOSED: '1' } });
    await status('Closed');
    assert.match(await page.locator('.detail .sync-note').innerText(), /Repo synced .* UTC/);
    assert.equal(await page.locator('.detail a').getAttribute('href'), 'https://github.com/example/tools/issues/1');
    await op('earlier');
    await status('Open');
    await op('later');
    await status('Closed');
    await op('compare');
    const delta = page.locator('.delta').filter({hasText:'example/tools#1 · Handle resize'});
    await delta.getByText('remote/state').waitFor();
    assert.equal(await delta.locator('del').filter({hasText:'Open'}).count(), 1);
    assert.equal(await delta.locator('ins').filter({hasText:'Closed'}).count(), 1);
    await page.getByLabel('From b').fill('0');
    await page.locator('form.range button').click();
    await page.getByText('Open b0',{exact:true}).waitFor();
    await op('back');
    await page.locator('.revisions button').last().click();
    await status('Open');
    await op('latest');
    await status('Closed');
    if (edit) {
      const posts = [];
      page.on('request', r => { if (r.method() === 'POST') posts.push(r.postDataJSON()); });
      const button = (p, name) => p.getByRole('button', {name, exact: true}).click();
      await button(page, 'example');
      await button(page, 'New note');
      await page.getByLabel('Title').fill('Review handoff');
      await page.getByLabel('Journal text').fill('First line\n<test>');
      await button(page, 'Save');
      await page.locator('article pre').filter({hasText: '<test>'}).waitFor();
      await live.locator('nav [data-param-arg=journal]').click();
      await live.locator('.row').filter({hasText:'Review handoff'}).click();
      await button(live, 'Edit');
      await live.getByLabel('Journal text').fill('unsaved version');
      await button(page, 'Edit');
      await page.getByLabel('Journal text').fill('winning version');
      await button(page, 'Save');
      await page.locator('article pre').filter({hasText:'winning version'}).waitFor();
      await button(live, 'Save');
      await live.getByText(/Changed elsewhere/).waitFor();
      assert.equal(await live.getByLabel('Journal text').inputValue(), 'unsaved version');
      await button(page, 'example');
      await button(page, 'New task');
      await page.getByLabel('Title').fill('Check release');
      await page.locator('select[name=priority]').selectOption('1');
      await page.locator('select[name=state]').selectOption('Waiting');
      await other.locator('[data-param-op=latest]').click();
      await other.locator('.bookmark .excerpt').filter({hasText:'winning version'}).waitFor();
      execFileSync(app, ['capture', 'mnemosyne'], {env, input:'While editing'});
      await other.locator('.bookmark .excerpt').filter({hasText:'While editing'}).waitFor();
      assert.equal(await page.locator('select[name=priority]').inputValue(), '1');
      assert.equal(await page.locator('select[name=state]').inputValue(), 'Waiting');
      await button(page, 'Save');
      await page.locator('article pre').filter({hasText:'P1 · Waiting'}).waitFor();
      await button(page, 'Edit');
      await page.locator('select[name=state]').selectOption('Done');
      await button(page, 'Save');
      await page.locator('article pre').filter({hasText:'P1 · Done'}).waitFor();
      await op('earlier');
      await page.locator('article pre').filter({hasText:'P1 · Waiting'}).waitFor();
      assert.equal(await page.locator('[data-param-op=edit]').count(), 0);
      assert(posts.some(r => r.op === 'save' && r.body === 'winning version'));
      assert(posts.every(r => r.op === 'save' || !('body' in r)), 'draft leaked into navigation');
      console.log('PASS: editing, concurrent drafts, stale rejection, historical task state');
    } else assert.equal(await page.locator('[data-param-op=sync]').count(), 0);
    assert.deepEqual(errors, []);
    console.log('PASS: independent snapshots, CLI writes, reload, history, escaping, search and issue closure');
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
