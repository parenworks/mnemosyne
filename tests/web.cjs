// Run against a disposable register, never the developer's journal.
const assert = require('node:assert/strict');
const { execFileSync, spawn } = require('node:child_process');
const { once } = require('node:events');
const fs = require('node:fs');
const http = require('node:http');
const https = require('node:https');
const os = require('node:os');
const path = require('node:path');
const { chromium } = require('playwright-core');

// The test proxy supplies a synthetic identity. No Tailscale connection,
// production credentials or publicly issued certificates are involved.
async function tailnetProxy(dir, env) {
  const host = env.MNEMOSYNE_TAILNET_HOST;
  const upstream = { hostname: '127.0.0.1', port: env.MNEMOSYNE_PORT };
  const trusted = { host, 'x-forwarded-proto': 'https', 'tailscale-user-login': env.MNEMOSYNE_TAILNET_LOGIN };
  const denied = (path, headers, method = 'GET') => new Promise((resolve, reject) => {
    const req = http.request({ ...upstream, path, method, headers, timeout: 3000 }, res => {
      res.resume();
      assert.equal(res.statusCode, 403, path);
      assert.equal(res.headers['set-cookie'], undefined);
      resolve();
    });
    req.on('timeout', () => req.destroy(Error('Access check timed out')));
    req.on('error', reject);
    req.end();
  });
  for (const path of ['/', '/sse', '/health', '/static/register.css', '/static/fluxion.js']) {
    await denied(path, {host, 'x-forwarded-proto': 'https'});
    await denied(path, {...trusted, 'tailscale-user-login': 'another@example.invalid'});
  }
  await denied('/', {...trusted, host: 'localhost:5224'});
  await denied('/', {...trusted, 'x-forwarded-proto': 'http'});
  await denied('/', {...trusted, 'tailscale-funnel-request': 'true'});
  await denied('/browse', trusted, 'POST');
  await denied('/browse', {...trusted, origin: 'https://other.example.invalid'}, 'POST');
  const key = path.join(dir, 'fixture.key'), cert = path.join(dir, 'fixture.crt');
  execFileSync('openssl', ['req', '-x509', '-newkey', 'ec', '-pkeyopt', 'ec_paramgen_curve:P-256',
    '-nodes', '-days', '1', '-subj', `/CN=${host}`, '-addext', `subjectAltName=DNS:${host}`,
    '-keyout', key, '-out', cert], {stdio: 'ignore'});
  const proxy = https.createServer({key: fs.readFileSync(key), cert: fs.readFileSync(cert)}, (req, res) => {
    const out = http.request({...upstream, path: req.url, method: req.method,
      headers: {...req.headers, ...trusted}}, response => {
      res.writeHead(response.statusCode, response.headers);
      response.pipe(res);
    });
    out.on('error', () => res.destroy());
    res.on('close', () => out.destroy());
    req.pipe(out);
  });
  proxy.listen(0, '127.0.0.1');
  await once(proxy, 'listening');
  return proxy;
}

async function run() {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'mnemosyne-web-'));
  const app = path.resolve(__dirname, '../bin/mnemo');
  const db = path.join(dir, 'register.log');
  const env = { ...process.env, MNEMOSYNE_ROOT: dir, MNEMOSYNE_DB: db, MNEMOSYNE_PORT: '25223' };
  delete env.MNEMOSYNE_KEY_FILE;
  delete env.MNEMOSYNE_BACKUP_KEY_FILE;
  let server, browser, proxy;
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
    const tailnet = process.argv.includes('--tailnet');
    assert(!(tailnet && scheduled));
    const webEnv = { ...env, MNEMOSYNE_SCAN_SECONDS: '0', MNEMOSYNE_SYNC_SECONDS: scheduled ? '4' : '0',
      MNEMOSYNE_PROJECTS: 'example', FIXTURE_CLOSED: scheduled ? '1' : '' };
    if (tailnet) {
      webEnv.MNEMOSYNE_TAILNET_HOST = 'register.fixture.ts.net';
      webEnv.MNEMOSYNE_TAILNET_LOGIN = 'owner@example.invalid';
    }
    const args = ['web'];
    if (tailnet) args.push('--tailnet');
    if (edit) args.push('--edit');
    server = spawn(app, args, { env: webEnv, stdio: ['ignore', 'pipe', 'inherit'] });
    let url = `http://127.0.0.1:${env.MNEMOSYNE_PORT}/`;
    await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(Error('Web startup timeout')), 60000);
      server.once('exit', () => { clearTimeout(timer); reject(Error('Web server exited')); });
      server.stdout.on('data', chunk => {
        if (chunk.toString().includes(url)) { clearTimeout(timer); resolve(); }
      });
    });
    const flags = [];
    if (tailnet) {
      proxy = await tailnetProxy(dir, webEnv);
      url = `https://${webEnv.MNEMOSYNE_TAILNET_HOST}/`;
      flags.push('--no-proxy-server', `--host-resolver-rules=MAP ${webEnv.MNEMOSYNE_TAILNET_HOST} 127.0.0.1:${proxy.address().port}`);
    }
    browser = await chromium.launch({ executablePath: process.env.CHROMIUM || '/usr/bin/chromium', args: flags });
    const errors = [];
    async function open(width) {
      const page = await browser.newPage({ viewport: { width, height: 850 }, ignoreHTTPSErrors: tailnet });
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
    if (tailnet) {
      assert.match(await page.locator('aside footer').innerText(), edit ? /Tailnet.*Editing/ : /Tailnet.*Read only/);
      const cookie = (await page.context().cookies()).find(c => c.name === '__Host-mnemosyne-sid');
      assert(cookie && cookie.secure && cookie.httpOnly && cookie.sameSite === 'Lax');
      assert.equal(await page.locator('[data-param-op="scan"]').count(), 0);
      assert.equal(await page.locator('[data-param-op="sync-all"]').count(), 0);
      console.log('PASS: identity, host, TLS, origin and private streaming routes; Secure session');
    }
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
    if (tailnet) assert.equal(await page.locator('[data-param-op=sync]').count(), 0);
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
    if (proxy) proxy.close();
    if (server && server.exitCode === null && server.signalCode === null) {
      const stopped = once(server, 'exit');
      server.kill('SIGTERM');
      await stopped;
    }
    fs.rmSync(dir, { recursive: true, force: true });
  }
}

run().catch(error => { console.error(error); process.exitCode = 1; });
