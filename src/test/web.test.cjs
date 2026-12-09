const { test } = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');

const source = fs.readFileSync(path.join(__dirname, '../main/resources/web/app.js'), 'utf8');
const settle = () => new Promise((resolve) => setImmediate(resolve));

class Element {
  constructor(id = '') {
    this.id = id;
    this.dataset = {};
    this.attributes = {};
    this.listeners = {};
    this.childrenBySelector = new Map();
    this.value = '';
    this.type = 'password';
    this.innerHTML = '';
    this.textContent = '';
    this.hidden = false;
    this.isConnected = true;
    this.classes = new Set();
    this.classList = {
      add: (name) => this.classes.add(name),
      remove: (name) => this.classes.delete(name),
      contains: (name) => this.classes.has(name),
      toggle: (name, value) => value ? this.classes.add(name) : this.classes.delete(name)
    };
  }
  setAttribute(name, value) { this.attributes[name] = value; }
  hasAttribute(name) { return Object.hasOwn(this.attributes, name); }
  addEventListener(name, handler) { this.listeners[name] = handler; }
  matches(selector) { return selector === '.skip-link' && this.id === 'skip-link'; }
  closest(selector) { return selector === 'form' ? this.form : this; }
  focus() { this.focused = true; }
  scrollIntoView() { this.scrolled = true; }
  setCustomValidity(value) { this.validation = value; }
  reportValidity() { return true; }
  querySelector(selector) {
    if (!this.childrenBySelector.has(selector)) this.childrenBySelector.set(selector, new Element());
    return this.childrenBySelector.get(selector);
  }
  querySelectorAll() { return this.rows || []; }
  showModal() { this.open = true; }
  close() { this.open = false; this.listeners.close?.(); }
}

async function workspace(overrides = {}) {
  const nodes = new Map();
  const get = (id) => {
    if (!nodes.has(id)) nodes.set(id, new Element(id));
    return nodes.get(id);
  };
  const user = { id: 'M001', name: 'First Manager', role: 'Manager', teamId: 'T01', team: 'Example Club' };
  const state = {
    user, csrfToken: 'initial-test-token', seasonName: '2026-27',
    stats: { teams: 1, fixtures: 0, played: 0, goals: 0 },
    teams: [], fixtures: [], table: [], scorers: [], squad: [], players: [], form: '',
    ...overrides
  };
  const server = { state, failSave: false, failRead: false, calls: [] };
  const events = {};
  const location = { hash: '#overview' };
  const document = {
    body: new Element('body'),
    getElementById: get,
    querySelector: (selector) => get(selector === '.skip-link' ? 'skip-link' : 'page-heading'),
    querySelectorAll: () => [get('refresh-button'), get('logout-button')],
    addEventListener: (name, handler) => { events[name] = handler; }
  };
  const window = {
    location, setTimeout, clearTimeout,
    matchMedia: () => ({ matches: false, addEventListener() {} }),
    addEventListener: (name, handler) => { events[name] = handler; },
    scrollTo: (...args) => { window.lastScroll = args; }
  };
  const history = {
    pushState: (_, __, hash) => { location.hash = hash; },
    replaceState: (_, __, hash) => { location.hash = hash; }
  };
  const fetch = async (url, options) => {
    server.calls.push({ url, options });
    if ((['/api/players', '/api/results', '/api/season'].includes(url) && server.failSave) || (url === '/api/state' && server.failRead)) throw new TypeError('offline');
    const body = url === '/api/session'
      ? { user: server.state.user, csrfToken: server.state.csrfToken, attemptsRemaining: 3, locked: false }
      : url === '/api/state' ? server.state : { message: 'Saved.' };
    return { ok: true, json: async () => JSON.parse(JSON.stringify(body)) };
  };
  vm.runInNewContext(source, { document, window, history, fetch, AbortController, Intl, Date, console });
  await settle();
  const click = (control) => {
    const event = { target: control, prevented: false, preventDefault() { this.prevented = true; } };
    events.click(event);
    return event;
  };
  const navigate = (view) => {
    const link = new Element();
    link.dataset.view = view;
    link.setAttribute('data-view', '');
    click(link);
  };
  return { get, server, events, location, window, click, navigate };
}

async function uncertainRegistration(app) {
  app.navigate('register');
  app.get('player-name').value = 'Draft Player';
  app.get('player-dateOfBirth').value = '2000-01-02';
  app.get('player-position').value = 'Forward';
  app.get('player-shirtNumber').value = '99';
  const form = app.get('register-form');
  app.server.failSave = true;
  app.events.submit({ target: form, preventDefault() {} });
  await settle();
  assert.equal(form.dataset.uncertain, 'true');
  const check = new Element();
  check.form = form;
  check.dataset.checkSave = 'squad';
  check.setAttribute('data-check-save', '');
  return { form, check };
}

test('skip link preserves the route and in-progress player entries', async () => {
  const app = await workspace();
  app.navigate('register');
  app.get('player-name').value = 'Retained Player';
  const before = app.get('view-content').innerHTML;
  const event = app.click(app.get('skip-link'));
  assert.equal(event.prevented, true);
  assert.equal(app.location.hash, '#register');
  assert.equal(app.get('view-content').innerHTML, before);
  assert.equal(app.get('player-name').value, 'Retained Player');
  assert.equal(app.get('main-content').focused, true);
});

test('route navigation resets the page scroll position', async () => {
  const app = await workspace();
  app.navigate('fixtures');
  assert.deepEqual(app.window.lastScroll, [0, 0]);
});

test('refresh updates account identity and the next mutation token together', async () => {
  const app = await workspace();
  app.server.state.user = { ...app.server.state.user, id: 'M002', name: 'Second Manager', teamId: 'T02' };
  app.server.state.csrfToken = 'rotated-test-token';
  const refresh = new Element();
  refresh.dataset.action = 'refresh';
  app.click(refresh);
  await settle();
  assert.equal(app.get('account-name').textContent, 'Second Manager');
  await uncertainRegistration(app);
  const save = app.server.calls.findLast((call) => call.url === '/api/players');
  assert.equal(save.options.headers['X-CSRF-Token'], 'rotated-test-token');
  assert.equal(JSON.parse(save.options.body).teamId, 'T02');
});

test('checking an unsaved registration preserves and re-enables the original draft', async () => {
  const app = await workspace();
  const { form, check } = await uncertainRegistration(app);
  const before = app.get('view-content').innerHTML;
  app.click(check);
  await settle();
  assert.equal(app.location.hash, '#register');
  assert.equal(app.get('view-content').innerHTML, before);
  assert.equal(app.get('player-name').value, 'Draft Player');
  assert.equal(form.dataset.uncertain, 'false');
  assert.equal(form.querySelector('fieldset').disabled, false);
  assert.match(form.querySelector('.form-error').innerHTML, /entries are preserved/);
});

test('checking a completed registration shows saved records without resubmitting', async () => {
  const app = await workspace();
  const { check } = await uncertainRegistration(app);
  app.server.state.squad = [{ id: 'P0001', ...JSON.parse(app.server.calls.findLast((call) => call.url === '/api/players').options.body), goals: 0 }];
  app.click(check);
  await settle();
  assert.equal(app.location.hash, '#squad');
  assert.equal(app.server.calls.filter((call) => call.url === '/api/players').length, 1);
});

test('a failed saved-data check keeps the draft locked and available for another check', async () => {
  const app = await workspace();
  const { form, check } = await uncertainRegistration(app);
  app.server.failRead = true;
  app.click(check);
  await settle();
  assert.equal(form.dataset.uncertain, 'true');
  assert.equal(form.querySelector('fieldset').disabled, true);
  assert.equal(app.get('player-name').value, 'Draft Player');
  assert.match(form.querySelector('.form-error').querySelector('p').textContent, /still preserved/);
});

test('an account change while checking never resubmits another user’s draft', async () => {
  const app = await workspace();
  const { check } = await uncertainRegistration(app);
  app.server.state.user = { ...app.server.state.user, id: 'A001', name: 'Administrator', role: 'Admin', teamId: null };
  app.server.state.csrfToken = 'admin-test-token';
  app.click(check);
  await settle();
  assert.equal(app.location.hash, '#overview');
  assert.equal(app.get('account-name').textContent, 'Administrator');
  assert.equal(app.server.calls.filter((call) => call.url === '/api/players').length, 1);
});

for (const saved of [false, true]) {
  test(`checking a ${saved ? 'saved' : 'not-yet-saved'} result preserves events or opens the recorded fixture list`, async () => {
    const referee = { id: 'R001', name: 'Test Referee', role: 'Referee' };
    const fixture = { id: 'F001', round: 1, homeTeamId: 'T01', awayTeamId: 'T02', homeTeam: 'Home Club', awayTeam: 'Away Club', refereeId: 'R001', recordable: true, status: 'Scheduled', kickOff: '2026-10-31T15:00', events: [] };
    const app = await workspace({ user: referee, fixtures: [fixture] });
    const record = new Element();
    record.dataset.record = fixture.id;
    record.setAttribute('data-record', '');
    app.click(record);
    const form = app.get('result-form');
    form.dataset.fixture = fixture.id;
    app.get('result-homeGoals').value = '1';
    app.get('result-awayGoals').value = '0';
    const row = new Element();
    row.querySelector('[name="eventMinute"]').value = '42';
    row.querySelector('[name="eventPlayer"]').value = 'P0001';
    row.querySelector('[name="eventType"]').value = 'Goal';
    form.rows = [row];
    app.server.failSave = true;
    app.events.submit({ target: form, preventDefault() {} });
    await settle();
    assert.equal(form.dataset.uncertain, 'true');
    if (saved) app.server.state.fixtures[0].status = 'Played';
    const check = new Element();
    check.form = form;
    check.dataset.checkSave = 'referee';
    check.setAttribute('data-check-save', '');
    app.click(check);
    await settle();
    if (saved) {
      assert.equal(app.location.hash, '#referee');
      assert.equal(app.get('match-dialog').open, false);
    } else {
      assert.equal(app.get('match-dialog').open, true);
      assert.equal(app.get('result-homeGoals').value, '1');
      assert.equal(row.querySelector('[name="eventMinute"]').value, '42');
      assert.equal(form.querySelector('fieldset').disabled, false);
    }
    assert.equal(app.server.calls.filter((call) => call.url === '/api/results').length, 1);
  });
}

test('password visibility updates the accessible name and pressed state', async () => {
  const app = await workspace();
  const button = app.get('password-toggle');
  button.listeners.click();
  assert.equal(app.get('login-password').type, 'text');
  assert.equal(button.attributes['aria-label'], 'Hide password');
  assert.equal(button.attributes['aria-pressed'], 'true');
  button.listeners.click();
  assert.equal(app.get('login-password').type, 'password');
  assert.equal(button.attributes['aria-label'], 'Show password');
});
