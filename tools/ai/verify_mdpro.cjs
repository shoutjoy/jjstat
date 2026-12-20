'use strict';
const fs = require('fs'), http = require('http'), assert = require('assert');
const exact = '한글 공백  보존\n\n| 항목 | 값 |\n| --- | ---: |\n| 평균 | 3.20 |\n\n```r\nx <- c(1, 2)\nprint(x)\n```\n\n수식 $a_b = 2$ · 끝  ';
const continuation = '\n\n추가 설명입니다.\n줄  사이  공백.\n';
const second = '두 번째 답변.\n';
const delay = ms => new Promise(resolve => setTimeout(resolve, ms));

if (process.argv[2] === '--mock') {
  const server = http.createServer((req, res) => {
    let body = ''; req.on('data', chunk => body += chunk);
    req.on('end', () => {
      let payload; try { payload = JSON.parse(body); } catch (_) { payload = {}; }
      const prompt = payload.messages?.at(-1)?.content || payload.contents?.at(-1)?.parts?.map(x => x.text || '').join('') || '';
      const text = prompt.includes('CONTINUE') ? continuation : prompt.includes('SECOND') ? second : prompt.includes('SLOW') ? exact.repeat(12) : exact;
      const ollama = req.url === '/api/chat', gemini = req.url.includes('GenerateContent');
      res.writeHead(200, { 'Content-Type': ollama ? 'application/x-ndjson' : 'text/event-stream', 'Cache-Control': 'no-store' });
      let offset = 0;
      const emit = value => res.write(ollama ? JSON.stringify(value) + '\n' : 'data: ' + JSON.stringify(value) + '\n\n');
      const timer = setInterval(() => {
        if (offset >= text.length) {
          if (ollama) emit({ done: true, done_reason: 'stop', message: { content: '' }, eval_count: 100 });
          else if (gemini) emit({ candidates: [{ content: { parts: [] }, finishReason: 'STOP' }], usageMetadata: { promptTokenCount: 20, candidatesTokenCount: 100, totalTokenCount: 120 } });
          else emit({ choices: [{ delta: {}, finish_reason: 'stop' }], usage: { prompt_tokens: 20, completion_tokens: 100, total_tokens: 120 } });
          clearInterval(timer); res.end(); return;
        }
        const chunk = text.slice(offset, offset + 3); offset += 3;
        if (ollama) emit({ done: false, message: { content: chunk } });
        else if (gemini) emit({ candidates: [{ content: { parts: [{ text: chunk }] } }] });
        else emit({ choices: [{ delta: { content: chunk }, finish_reason: null }] });
      }, prompt.includes('SLOW') ? 90 : 30);
      res.on('close', () => clearInterval(timer));
    });
  });
  server.listen(0, '127.0.0.1', () => console.log(server.address().port));
} else if (process.argv[2] === '--frontend-only') {
  frontendOnly().catch(error => { console.error(error); process.exitCode = 1; });
} else {
  run().catch(error => { console.error(error); process.exitCode = 1; });
}

function fixture(holdAck = false, parentOrigin = 'http://127.0.0.1:8765') {
  // Deliberately preserves the deployed bridge's insertion/spacing/caret behavior.
  return '<!doctype html><html><meta charset="utf-8"><body><textarea id="viewer-edit-ta"></textarea><script>(' + function(hold, parentOrigin) {
    const editor = document.getElementById('viewer-edit-ta');
    // The deployed app's async onload installs URL content only after storage
    // initialization. Transport listeners already exist when iframe load fires.
    editor.value = ''; window.bootReady = false; window.fixtureInstance = Date.now() + '-' + Math.random();
    window.received = []; window.holdAck = hold;
    setTimeout(() => {
      editor.value = new URLSearchParams(location.search).get('content') || '';
      window.bootReady = true;
    }, 350);
    addEventListener('message', event => {
      const u = new URL(event.origin), m = event.data;
      if (u.protocol !== 'http:' || !['127.0.0.1', 'localhost'].includes(u.hostname) || u.port !== new URL(parentOrigin).port ||
          !m || m.source !== 'ai-jena-mdpro-parent' || m.action !== 'insert' || !m.requestId) return;
      const payload = m.payload || {}, mode = payload.mode || 'cursor';
      let text = String(payload.markdown || payload.text || payload.plainText || '');
      let start = editor.selectionStart, end = editor.selectionEnd;
      if (mode === 'document-end') { start = end = editor.value.length; if (editor.value && !/\n\s*$/.test(editor.value)) text = '\n\n' + text; }
      else if (mode === 'line-below') { const next = editor.value.indexOf('\n', end); start = end = next < 0 ? editor.value.length : next; text = '\n' + text; }
      else if (mode !== 'replace') end = start;
      editor.value = editor.value.slice(0, start) + text + editor.value.slice(end);
      const cursor = start + text.length; editor.focus(); editor.setSelectionRange(cursor, cursor);
      window.received.push({ requestId: m.requestId, markdown: payload.markdown, mode, cursor, ready: window.bootReady });
      if (!window.holdAck || !payload.markdown) event.source.postMessage({ source: 'ai-jena-mdpro-frame', requestId: m.requestId, ok: true, result: { ok: true, cursor } }, event.origin);
    });
  }.toString() + ')(' + JSON.stringify(holdAck) + ',' + JSON.stringify(parentOrigin) + ')</script></body></html>';
}

async function run() {
  const cfg = JSON.parse(fs.readFileSync(process.argv[2], 'utf8'));
  const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright');
  const browser = await chromium.launch({ channel: 'msedge', headless: true });
  const results = []; const errors = [];
  const api = async (window, path, body) => {
    const response = await fetch(new URL(path, window.question_url), body === undefined ? {} : { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(body) });
    const result = await response.json(); if (!response.ok) throw Error(JSON.stringify(result)); return result;
  };
  const wait = async (fn, description, timeout = 15000) => {
    const until = Date.now() + timeout;
    while (Date.now() < until) { if (await fn()) return; await delay(35); }
    throw Error('Timed out: ' + description);
  };
  const makeContext = async (holdAck = false) => {
    const context = await browser.newContext({ viewport: { width: 1500, height: 1000 }, acceptDownloads: true });
    await context.route('https://mdproviewer.vercel.app/**', route => route.fulfill({ contentType: 'text/html; charset=utf-8', body: fixture(holdAck) }));
    return context;
  };
  try {
    for (const window of Object.values(cfg.windows)) {
      const context = await makeContext(); const page = await context.newPage();
      page.on('pageerror', error => errors.push(error.message));
      await page.goto(window.url); await page.waitForFunction(() => window.MDProMirror?.state.loaded);
      await page.waitForFunction(() => !document.getElementById('viewer').inert);
      assert.equal(await page.locator('body').evaluate(e => e.classList.contains('mdpro-collapsed')), true);
      assert.equal(await page.locator('#mdpro-toggle').getAttribute('aria-expanded'), 'false');
      assert.equal(await page.locator('#document-pane').isVisible(), false);
      const allowed = (await page.locator('#viewer').getAttribute('allow')).split(';').map(x => x.trim());
      for (const feature of ['local-network-access', 'local-network', 'loopback-network']) assert(allowed.includes(feature));
      await page.locator('#mdpro-toggle').click();
      assert.equal(await page.locator('#document-pane').isVisible(), true);
      const bootFrame = page.frames().find(f => f.url().startsWith('https://mdproviewer.vercel.app/'));
      assert(await bootFrame.evaluate(() => window.received.some(x => !x.ready && x.markdown === '')), 'empty probes acknowledge async bootstrap');
      assert.equal(await bootFrame.evaluate(() => window.received.filter(x => !x.ready && x.markdown).length), 0, 'no real text is sent before URL content initialization');
      assert.equal(await page.evaluate(() => window.MDProMirror.state.total), 0, 'empty probes do not count as answer characters');
      assert.equal(await page.evaluate(() => window.MDProMirror.state.archive), '# R AI · ' + window.provider.toUpperCase() + '\n', 'empty probes are absent from archive');
      const job = await api(window, 'api/ask', { question: 'EXACT', model: 'mock' });
      await page.waitForFunction(() => window.MDProMirror.state.total > 0);
      assert.equal((await api(window, 'api/state')).running, true, 'first mirrored chunk precedes completion');
      assert.equal(await page.locator('#viewer').evaluate(e => e.inert), true, 'active R generation locks the Viewer');
      await wait(async () => !(await api(window, 'api/state')).running, 'provider completion');
      await wait(async () => (await page.evaluate(() => window.MDProMirror.state.archive)).endsWith(exact), 'full mirrored response');
      const frame = page.frames().find(f => f.url().startsWith('https://mdproviewer.vercel.app/'));
      const archive = await page.evaluate(() => window.MDProMirror.state.archive);
      assert.equal(await frame.locator('#viewer-edit-ta').inputValue(), archive);
      await page.waitForFunction(() => !document.getElementById('viewer').inert);
      const instance = await frame.evaluate(() => window.fixtureInstance);
      await page.locator('#mdpro-toggle').click();
      assert.equal(await page.locator('#document-pane').isVisible(), false);
      await page.locator('#mdpro-toggle').click();
      assert.equal(await frame.evaluate(() => window.fixtureInstance), instance, 'folding retains the live iframe');
      assert.equal(await frame.locator('#viewer-edit-ta').inputValue(), archive, 'folding preserves document text');
      assert.equal((archive.match(/## [A-Z]+ · EXACT/g) || []).length, 1);
      const count = await frame.evaluate(() => window.received.length); await delay(600);
      assert.equal(await frame.evaluate(() => window.received.length), count, 'stable polling does not duplicate text');
      assert.equal((await api(window, 'api/state')).id, job.id);
      await page.screenshot({ path: cfg.output + '/' + window.provider + '-mock-mirror.png' });
      results.push(window.provider + ': live first chunk, exact Korean/table/code/TeX/space preservation, single header, no duplicate stable polling');

      if (window.provider === 'lemonade') {
        await api(window, 'api/continue', { question: 'CONTINUE', model: 'mock' });
        await wait(async () => { const s = await api(window, 'api/state'); return !s.running && s.question === 'CONTINUE'; }, 'continued completion');
        await wait(async () => (await page.evaluate(() => window.MDProMirror.state.archive)).endsWith(exact + continuation), 'continued mirror');
        const continued = await page.evaluate(() => window.MDProMirror.state.archive);
        assert.equal((continued.match(/## /g) || []).length, 1, 'continuation uses same question header');
        assert.equal(await frame.locator('#viewer-edit-ta').inputValue(), continued);
        await api(window, 'api/ask', { question: 'SECOND', model: 'mock' });
        await wait(async () => { const s = await api(window, 'api/state'); return !s.running && s.question === 'SECOND'; }, 'second answer');
        await wait(async () => (await page.evaluate(() => window.MDProMirror.state.archive)).endsWith(second), 'second answer mirror');
        assert.equal((await page.evaluate(() => window.MDProMirror.state.archive)).match(/## /g).length, 2);
        await api(window, 'api/ask', { question: 'SLOW', model: 'mock' });
        await wait(async () => { const s = await api(window, 'api/state'); return s.running && s.markdown.length > 9; }, 'partial response');
        await api(window, 'api/stop', {});
        await wait(async () => { const s = await api(window, 'api/state'); return !s.running && s.finish_reason === 'cancelled'; }, 'cancelled response');
        const stopped = await api(window, 'api/state');
        await wait(async () => (await page.evaluate(() => window.MDProMirror.state.archive)).endsWith(stopped.markdown), 'cancelled partial tail');
        assert(stopped.markdown.length > 0 && stopped.markdown.length < exact.length * 12);
        assert.equal(await frame.locator('#viewer-edit-ta').inputValue(), await page.evaluate(() => window.MDProMirror.state.archive));
        await page.waitForFunction(() => !document.getElementById('viewer').inert);
        await page.locator('#toggle').click();
        assert.equal(await page.locator('#viewer').evaluate(e => e.inert), false);
        assert.equal(await page.locator('#toggle').isDisabled(), true);
        results.push('continue appends only the tail, second question gets one header, cancellation preserves partial text, active lock/idle unlock/disconnect');
      }
      await context.close();
    }

    {
      const context = await makeContext();
      results.push(...await frontendCases(context, cfg.windows.lemonade.url));
      await context.close();
    }

    // Supply multiple already-finished requests before the first poll, including
    // a response without a final newline, to catch lost tails and spacing drift.
    {
      const context = await makeContext();
      const first = { id: 'backlog1', job_id: 'backlog1', question: 'FIRST', provider: 'lemonade', markdown: exact, running: false, sequence: 1 };
      const next = { id: 'backlog2', job_id: 'backlog2', question: 'SECOND', provider: 'lemonade', markdown: second, running: false, sequence: 2 };
      await context.route('**/api/state', route => route.fulfill({ json: { ...next, completed: [first, next] } }));
      const page = await context.newPage(); await page.goto(cfg.windows.lemonade.url);
      await page.waitForFunction(() => window.MDProMirror?.state.archive.endsWith('두 번째 답변.\n'));
      const frame = page.frames().find(f => f.url().startsWith('https://mdproviewer.vercel.app/'));
      const archive = await page.evaluate(() => window.MDProMirror.state.archive);
      assert(archive.includes(exact)); assert.equal((archive.match(/## /g) || []).length, 2);
      assert.equal(await frame.locator('#viewer-edit-ta').inputValue(), archive, 'backlog exact bytes match downloadable archive');
      assert.equal(await frame.evaluate(() => window.received.filter(x => !x.ready && x.markdown).length), 0, 'completed backlog waits for async URL import');
      const count = await frame.evaluate(() => window.received.length); await delay(700);
      assert.equal(await frame.evaluate(() => window.received.length), count);
      results.push('async URL import probes preserve deferred backlog body/archive, full tails/order/spacing without duplicate polling');
      await context.close();
    }

    // The wrong frame and wrong request ID cannot acknowledge an in-flight write.
    // A real 15-second missing acknowledgement must stop permanently without retry.
    {
      const context = await makeContext(true);
      const record = { id: 'noack', question: 'ACK', provider: 'lemonade', markdown: '수신 확인', running: false };
      await context.route('**/api/state', route => route.fulfill({ json: record }));
      const page = await context.newPage(); await page.goto(cfg.windows.lemonade.url);
      const frame = await waitFrame(page);
      // A folded iframe does not run animation frames; use timer polling.
      await frame.waitForFunction(() => window.received.some(x => x.markdown), null, { polling: 50, timeout: 10000 });
      const request = await frame.evaluate(() => window.received.find(x => x.markdown));
      await frame.evaluate(() => parent.postMessage({ source: 'ai-jena-mdpro-frame', requestId: 'wrong', ok: true, result: { cursor: 1 } }, 'http://127.0.0.1:8765'));
      await page.evaluate(() => { const sibling = document.createElement('iframe'); sibling.id = 'forged'; sibling.src = 'https://mdproviewer.vercel.app/forged'; document.body.appendChild(sibling); });
      const sibling = await waitFrame(page, '/forged');
      await sibling.evaluate(({ requestId, cursor }) => parent.postMessage({ source: 'ai-jena-mdpro-frame', requestId, ok: true, result: { cursor } }, 'http://127.0.0.1:8765'), request);
      await delay(400);
      assert.equal(await page.evaluate(() => window.MDProMirror.state.total), 0, 'forged ACK ignored');
      await page.waitForFunction(() => window.MDProMirror.state.failed, { timeout: 18000 });
      assert.equal(await frame.evaluate(() => window.received.filter(x => x.markdown).length), 1, 'unacknowledged body write never retried');
      assert.equal(await page.locator('#viewer').evaluate(e => e.inert), false);
      results.push('forged source/request ACK ignored; timeout fails once without retransmission and unlocks document');
      await context.close();
    }
    assert.deepEqual(errors, []);
    const result = { status: 'passed', kind: 'mocked AI providers and mocked deployed Viewer receiver with real R workers/HTTP relay/Edge', checks: results };
    fs.writeFileSync(cfg.output + '/result.json', JSON.stringify(result, null, 2));
    console.log('PASS: ' + results.join('\nPASS: '));
  } finally { await browser.close(); }
}

async function frontendCases(context, url) {
  const first = { id: 'edit-first', job_id: 'edit-first', question: 'FIRST', provider: 'lemonade', markdown: '원본 답변.', running: false, sequence: 1 };
  let snapshot = { ...first, completed: [first] };
  await context.route('**/api/state', route => route.fulfill({ json: snapshot }));
  const page = await context.newPage(); const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  assert.equal(await page.locator('body').evaluate(e => e.classList.contains('mdpro-collapsed')), true, 'Viewer starts folded');
  assert.equal(await page.locator('#mdpro-toggle').getAttribute('aria-expanded'), 'false');
  assert.equal(await page.locator('#document-pane').isVisible(), false);
  const allow = (await page.locator('#viewer').getAttribute('allow')).split(';').map(x => x.trim());
  for (const feature of ['local-network-access', 'local-network', 'loopback-network']) assert(allow.includes(feature));
  await page.waitForFunction(() => window.MDProMirror?.state.archive.endsWith('원본 답변.') && !document.getElementById('viewer').inert);
  await page.locator('#mdpro-toggle').click();
  assert.equal(await page.locator('#mdpro-toggle').getAttribute('aria-expanded'), 'true');
  const frame = page.frames().find(f => f.url().startsWith('https://mdproviewer.vercel.app/'));
  const instance = await frame.evaluate(() => window.fixtureInstance);
  const editor = frame.locator('#viewer-edit-ta');
  const original = await editor.inputValue();
  const edited = original + '\n\n사용자 수정  유지\n';
  await editor.click(); await editor.fill(edited);
  await page.waitForFunction(() => document.activeElement === document.getElementById('viewer'));
  await delay(500); // Allow the parent's regular interaction detector to observe iframe focus.
  assert.equal(await page.locator('#viewer').evaluate(e => e.inert), false, 'idle Viewer permits editing');

  const next = { id: 'edit-second', job_id: 'edit-second', question: 'AFTER EDIT', provider: 'lemonade', markdown: '', running: true, sequence: 2 };
  snapshot = { ...next, completed: [first] };
  await page.waitForFunction(() => window.MDProMirror.state.active && document.getElementById('viewer').inert);
  const during = await editor.inputValue();
  assert(during.startsWith(edited), 'next R job preserves idle edits');
  assert.equal(await frame.evaluate(() => window.received.filter(x => x.markdown).at(-1).mode), 'document-end', 'next job resynchronizes at the edited document end');
  // Folding is purely visual: the same iframe keeps receiving live text.
  await page.locator('#mdpro-toggle').click();
  assert.equal(await page.locator('#document-pane').isVisible(), false);
  next.markdown = '다음 답변.'; next.running = false;
  snapshot = { ...next, completed: [first, next] };
  await page.waitForFunction(() => window.MDProMirror.state.archive.endsWith('다음 답변.') && !document.getElementById('viewer').inert);
  await page.locator('#mdpro-toggle').click();
  assert.equal(await frame.evaluate(() => window.fixtureInstance), instance, 'folding must not reload the iframe');
  const afterNext = await editor.inputValue();
  assert(afterNext.startsWith(edited)); assert(afterNext.endsWith('다음 답변.'));

  const editedAgain = afterNext + '\n\nViewer에서 다시 수정\n';
  await editor.click(); await editor.fill(editedAgain); await delay(500);
  const continued = { id: 'edit-continued', job_id: 'edit-continued', continued_from: next.id, question: 'CONTINUE AFTER EDIT', provider: 'lemonade', markdown: next.markdown + continuation, running: false, sequence: 3 };
  snapshot = { ...continued, completed: [first, next, continued] };
  await page.waitForFunction(() => window.MDProMirror.state.archive.includes('CONTINUE AFTER EDIT') && window.MDProMirror.state.archive.endsWith('줄  사이  공백.\n') && !document.getElementById('viewer').inert);
  const final = await editor.inputValue();
  assert(final.startsWith(editedAgain), 'continuation after editing preserves the entire edited document');
  assert(final.endsWith(next.markdown + continuation), 'continuation after editing records the full continued answer in its new section');
  assert.equal((final.match(/## LEMONADE · /g) || []).length, 3, 'continuation after interaction gets a distinct question section');
  assert.equal(await frame.evaluate(() => window.received.filter(x => x.markdown).at(-1).mode), 'document-end');
  assert.equal(await page.evaluate(() => window.MDProMirror.state.failed), false);
  assert.deepEqual(errors, []);
  await page.close();
  return ['default folded Viewer, MDPro toggle without reload/text loss, hidden live updates, idle edits preserved by next-job resync, edited continuation becomes a separate full-answer section'];
}

async function frontendOnly() {
  const path = require('path');
  const assets = path.resolve(__dirname, '../../inst/assets/ui');
  const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright');
  let origin;
  const server = http.createServer((req, res) => {
    if (req.url.endsWith('/config.js')) { res.setHeader('Content-Type', 'text/javascript'); res.end('window.MDPRO_CONFIG=' + JSON.stringify({ provider: 'lemonade', question_url: origin + '/question.html' })); return; }
    if (req.url === '/question.html') { res.setHeader('Content-Type', 'text/html'); res.end('<!doctype html><title>Question fixture</title>'); return; }
    const file = req.url.endsWith('/index.html') ? 'mdpro.html' : req.url.endsWith('/mdpro.js') ? 'mdpro.js' : req.url.endsWith('/mdpro.css') ? 'mdpro.css' : '';
    if (!file) { res.writeHead(404); res.end(); return; }
    res.setHeader('Content-Type', file.endsWith('.js') ? 'text/javascript' : file.endsWith('.css') ? 'text/css' : 'text/html');
    res.end(fs.readFileSync(path.join(assets, file)));
  });
  await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
  origin = 'http://127.0.0.1:' + server.address().port;
  const browser = await chromium.launch({ channel: 'msedge', headless: true });
  try {
    const context = await browser.newContext({ viewport: { width: 1500, height: 1000 } });
    await context.route('https://mdproviewer.vercel.app/**', route => route.fulfill({ contentType: 'text/html; charset=utf-8', body: fixture(false, origin) }));
    const results = await frontendCases(context, origin + '/fixture/index.html');
    const output = path.resolve(__dirname, '../../verification/mdpro/frontend-only-result.json');
    fs.mkdirSync(path.dirname(output), { recursive: true });
    fs.writeFileSync(output, JSON.stringify({ status: 'passed', kind: 'isolated frontend/mock Viewer on random loopback port; no R, live AI or port 8765 services touched', checks: results }, null, 2));
    console.log('PASS: ' + results.join('\nPASS: '));
    await context.close();
  } finally { await browser.close(); await new Promise(resolve => server.close(resolve)); }
}

async function waitFrame(page, suffix = '/') {
  const until = Date.now() + 10000;
  while (Date.now() < until) {
    const frame = page.frames().find(f => f.url().startsWith('https://mdproviewer.vercel.app/') && (suffix === '/' || new URL(f.url()).pathname === suffix));
    if (frame && await frame.locator('#viewer-edit-ta').count()) return frame;
    await delay(30);
  }
  throw Error('Viewer fixture frame not ready');
}
