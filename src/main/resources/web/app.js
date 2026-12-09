(() => {
  'use strict';

  const $ = (id) => document.getElementById(id);
  const escapeHTML = (value) => String(value ?? '').replace(/[&<>"']/g, (character) => ({
    '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'
  }[character]));
  const e = escapeHTML;
  const model = {
    session: null,
    data: null,
    view: 'overview',
    loading: false,
    busy: false,
    loginBusy: false,
    loadError: null,
    notice: null,
    filters: { round: 'all', team: 'all', status: 'all' },
    refereeFilter: 'all',
    recordFixtureId: null,
    eventCounter: 0,
    dialogTrigger: null
  };
  const mobileQuery = window.matchMedia('(max-width: 760px)');
  const viewDefinitions = [
    { id: 'overview', label: 'Overview', icon: 'overview' },
    { id: 'table', label: 'League table', icon: 'table' },
    { id: 'fixtures', label: 'Fixtures & results', icon: 'calendar' },
    { id: 'scorers', label: 'Top scorers', icon: 'ball' },
    { id: 'squad', label: 'My squad', icon: 'users', role: 'Manager' },
    { id: 'register', label: 'Register player', icon: 'addUser', role: 'Manager' },
    { id: 'referee', label: 'Referee workspace', icon: 'whistle', role: 'Referee' },
    { id: 'season', label: 'Season management', icon: 'settings', role: 'Admin' }
  ];
  const iconPaths = {
    overview: '<rect x="3" y="3" width="7" height="7" rx="1.5"/><rect x="14" y="3" width="7" height="7" rx="1.5"/><rect x="3" y="14" width="7" height="7" rx="1.5"/><rect x="14" y="14" width="7" height="7" rx="1.5"/>',
    table: '<rect x="3" y="4" width="18" height="16" rx="2"/><path d="M3 9h18M3 14h18M9 4v16"/>',
    calendar: '<rect x="3" y="5" width="18" height="16" rx="2"/><path d="M7 3v4M17 3v4M3 11h18M7 15h3M14 15h3"/>',
    ball: '<circle cx="12" cy="12" r="9"/><path d="m12 7 5 4-2 5H9l-2-5 5-4ZM12 7V3M7 11l-4-1M9 16l-3 3M15 16l3 3M17 11l4-1"/>',
    users: '<circle cx="9" cy="8" r="3"/><path d="M3 21v-3a6 6 0 0 1 12 0v3M16 5a3 3 0 0 1 0 6M17 14a5 5 0 0 1 4 5v2"/>',
    addUser: '<circle cx="9" cy="8" r="3"/><path d="M3 21v-3a6 6 0 0 1 12 0v3M19 8v6M16 11h6"/>',
    whistle: '<path d="M4 12a6 6 0 1 0 8 6l8-7V6h-8v4H8a6 6 0 0 0-4 2Z"/><circle cx="8" cy="16" r="2"/><path d="M16 6v4M3 5l2 2M9 2v3"/>',
    settings: '<path d="M4 6h16M4 12h16M4 18h16"/><rect x="7" y="4" width="3" height="4" rx="1" fill="currentColor"/><rect x="15" y="10" width="3" height="4" rx="1" fill="currentColor"/><rect x="8" y="16" width="3" height="4" rx="1" fill="currentColor"/>',
    check: '<path d="m5 12 4 4L19 6"/>',
    plus: '<path d="M12 5v14M5 12h14"/>',
    arrow: '<path d="M4 12h16m-6-6 6 6-6 6"/>',
    file: '<path d="M13 3H5v18h14V9l-6-6Zm0 0v6h6M8 13h8M8 17h6"/>',
    flag: '<path d="M5 22V3m0 1c5-4 9 4 14 0v10c-5 4-9-4-14 0"/>',
    alert: '<path d="m12 3 10 18H2L12 3Zm0 6v5m0 3v1"/>',
    clock: '<circle cx="12" cy="12" r="9"/><path d="M12 7v5l4 2"/>'
  };
  const icon = (name) => `<svg class="icon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">${iconPaths[name] || iconPaths.ball}</svg>`;
  const brandMark = '<svg class="brand-mark" viewBox="0 0 48 56" fill="none" aria-hidden="true"><path d="M4 4h40v29c0 10-20 19-20 19S4 43 4 33V4Z" stroke="currentColor" stroke-width="2"/><path d="M13 16h14c10 0 10 12 0 12H13V16Zm0 12 19 13M13 38V16" stroke="currentColor" stroke-width="3"/><path d="M9 45c8-8 20 0 30-8" stroke="currentColor" stroke-width="2"/></svg>';

  class ApiError extends Error {
    constructor(message, status = 0, data = {}) {
      super(message);
      this.status = status;
      this.data = data;
    }
  }

  async function request(path, body) {
    const controller = new AbortController();
    const timeout = window.setTimeout(() => controller.abort(), 20000);
    const headers = { Accept: 'application/json' };
    if (body !== undefined) {
      headers['Content-Type'] = 'application/json';
      headers['X-CSRF-Token'] = model.session?.csrfToken || '';
    }
    try {
      const response = await fetch(path, {
        method: body === undefined ? 'GET' : 'POST',
        headers,
        credentials: 'same-origin',
        cache: 'no-store',
        body: body === undefined ? undefined : JSON.stringify(body),
        signal: controller.signal
      });
      let data;
      try {
        data = await response.json();
      } catch (_) {
        throw new ApiError('The server returned an unreadable response. Please reconnect and try again.');
      }
      if (!response.ok) {
        throw new ApiError(data.error || 'The request could not be completed.', response.status, data);
      }
      return data;
    } catch (error) {
      if (error instanceof ApiError) throw error;
      throw new ApiError(error.name === 'AbortError'
        ? 'The connection timed out. Check that the league server is running.'
        : 'Unable to reach the league server. Check your connection and try again.');
    } finally {
      window.clearTimeout(timeout);
    }
  }

  function applySession(session) {
    model.session = session;
  }

  function announce(message) {
    $('announcer').textContent = message;
  }

  function setNotice(message, kind = 'success') {
    model.notice = message ? { message, kind } : null;
    const element = $('global-notice');
    element.hidden = !message;
    if (!message) return;
    element.className = `notice${kind === 'error' ? ' notice-error' : kind === 'warning' ? ' notice-warning' : ''}`;
    element.setAttribute('role', kind === 'error' ? 'alert' : 'status');
    element.innerHTML = `<div class="notice-row"><div>${e(message)}</div><button class="icon-button" type="button" data-action="dismiss-notice" aria-label="Dismiss notification">×</button></div>`;
  }

  function loginMessage(message, kind = 'error', retry = false) {
    const element = $('login-message');
    element.hidden = !message;
    element.className = `notice${kind === 'error' ? ' notice-error' : ''}`;
    element.innerHTML = message ? `<p>${e(message)}</p>${retry ? '<button class="button button-small" type="button" data-action="reconnect">Reconnect to league</button>' : ''}` : '';
  }

  function updateLoginState() {
    const locked = !!model.session?.locked;
    $('login-fields').disabled = locked || model.loginBusy || !model.session;
    $('login-form').setAttribute('aria-busy', String(model.loginBusy));
    $('login-submit').innerHTML = model.loginBusy ? 'Signing in…' : locked ? 'Session locked' : 'Sign in <span aria-hidden="true">→</span>';
    const remaining = model.session?.attemptsRemaining;
    $('login-attempts').textContent = locked
      ? 'No attempts remaining. This session is locked. Contact your league administrator for help.'
      : Number.isInteger(remaining) && remaining < 3
        ? `${remaining} sign-in ${remaining === 1 ? 'attempt' : 'attempts'} remaining before this session is locked.`
        : 'Three unsuccessful sign-in attempts will lock this session.';
  }

  function setPasswordVisible(visible) {
    $('login-password').type = visible ? 'text' : 'password';
    $('password-toggle').setAttribute('aria-pressed', String(visible));
    $('password-toggle').setAttribute('aria-label', visible ? 'Hide password' : 'Show password');
  }

  function showLogin(message = '', kind = 'error') {
    closeDialog();
    setMenu(false);
    model.data = null;
    $('boot-screen').hidden = true;
    $('app-shell').hidden = true;
    $('login-screen').hidden = false;
    $('login-password').value = '';
    setPasswordVisible(false);
    document.querySelector('.skip-link').href = '#login-main';
    $('login-main').tabIndex = -1;
    document.title = 'Sign in | Riverside';
    loginMessage(message || (model.session?.locked ? 'This session is locked after three unsuccessful sign-in attempts.' : ''), kind);
    updateLoginState();
  }

  function allowedViews() {
    return viewDefinitions.filter((view) => !view.role || view.role === model.session?.user?.role);
  }

  function normalizedView(view) {
    return allowedViews().some((entry) => entry.id === view) ? view : 'overview';
  }

  function renderNavigation() {
    const visible = allowedViews();
    const navLink = (view) => `<a class="nav-item" href="#${view.id}" data-view="${view.id}"${view.id === model.view ? ' aria-current="page"' : ''}>${icon(view.icon)}<span>${view.label}</span></a>`;
    const roleLabel = { Admin: 'LEAGUE ADMINISTRATION', Manager: 'CLUB MANAGEMENT', Referee: 'MATCH OFFICIAL' }[model.session.user.role] || 'YOUR WORKSPACE';
    $('main-navigation').innerHTML = `<div class="nav-section"><p class="nav-section-label">THE LEAGUE</p>${visible.filter((view) => !view.role).map(navLink).join('')}</div><div class="nav-section"><p class="nav-section-label">${roleLabel}</p>${visible.filter((view) => view.role).map(navLink).join('')}</div>`;
  }

  function updateAccount() {
    const user = model.session.user;
    $('account-name').textContent = user.name;
    $('account-role').textContent = user.role === 'Admin' ? 'League administrator' : user.role;
    $('account-avatar').textContent = user.name.trim().split(/\s+/).map((part) => part[0]).slice(0, 2).join('').toUpperCase();
  }

  function applyLeagueState(data) {
    model.data = data;
    applySession({ user: data.user, csrfToken: data.csrfToken, attemptsRemaining: 3, locked: false });
    updateAccount();
  }

  function showApp() {
    $('boot-screen').hidden = true;
    $('login-screen').hidden = true;
    $('app-shell').hidden = false;
    document.querySelector('.skip-link').href = '#main-content';
    updateAccount();
    model.view = normalizedView(window.location.hash.slice(1) || model.view);
    renderNavigation();
    updateSidebarAccess();
  }

  async function bootstrap() {
    $('boot-screen').hidden = false;
    $('login-screen').hidden = true;
    $('app-shell').hidden = true;
    $('boot-screen').innerHTML = '<span class="loader" aria-hidden="true"></span><p>Connecting to Riverside…</p>';
    try {
      applySession(await request('/api/session'));
      if (model.session.user) {
        showApp();
        await refreshState();
      } else {
        showLogin();
      }
    } catch (error) {
      $('boot-screen').innerHTML = `<div class="empty-state"><span class="empty-icon">${icon('alert')}</span><h2>Unable to connect</h2><p>${e(error.message)}</p><button class="button button-primary" type="button" data-action="reconnect">Try again</button></div>`;
    }
  }

  async function recoverSession() {
    model.busy = false;
    model.loading = false;
    let message = 'Your session has ended. Sign in to continue.';
    try {
      applySession(await request('/api/session'));
    } catch (_) {
      model.session = null;
      message = 'Your session could not be checked. Reconnect to the league server to continue.';
    }
    showLogin(message);
    if (!model.session) loginMessage(message, 'error', true);
  }

  async function signIn(event) {
    event.preventDefault();
    if (model.loginBusy || model.session?.locked || !model.session) return;
    const userId = $('login-userId').value.trim();
    const password = $('login-password').value;
    $('login-userId').setCustomValidity(userId ? '' : 'Enter your user ID.');
    if (!$('login-form').reportValidity()) return;
    model.loginBusy = true;
    $('login-password').value = '';
    setPasswordVisible(false);
    loginMessage('');
    updateLoginState();
    try {
      applySession(await request('/api/login', { userId, password }));
      model.view = 'overview';
      model.filters = { round: 'all', team: 'all', status: 'all' };
      model.refereeFilter = 'all';
      setNotice('');
      showApp();
      await refreshState();
      focusPageHeading();
    } catch (error) {
      if (error.data.csrfToken) applySession(error.data);
      else if (error.data.locked !== undefined) {
        model.session = { ...model.session, locked: error.data.locked, attemptsRemaining: error.data.attemptsRemaining };
      }
      loginMessage(error.message, 'error', error.status === 0 || error.status === 403);
      announce(error.message);
    } finally {
      model.loginBusy = false;
      updateLoginState();
      if (!$('login-screen').hidden && !model.session?.locked) $('login-password').focus();
    }
  }

  async function signOut() {
    if (model.busy || model.loading) return;
    setBusy(true);
    $('logout-button').textContent = 'Signing out…';
    try {
      applySession(await request('/api/logout', {}));
      model.view = 'overview';
      history.replaceState(null, '', '#overview');
      setNotice('');
      showLogin('You have signed out of Riverside.', 'success');
      $('login-userId').value = '';
    } catch (error) {
      if (error.status === 401) await recoverSession();
      else setNotice(`${error.message} Sign-out was not confirmed. Please try again.`, 'error');
    } finally {
      setBusy(false);
      $('logout-button').innerHTML = 'Sign out <span aria-hidden="true">↗</span>';
    }
  }

  async function refreshState() {
    if (model.loading) return;
    model.loading = true;
    model.loadError = null;
    $('refresh-button').disabled = true;
    $('logout-button').disabled = true;
    $('view-content').setAttribute('aria-busy', 'true');
    $('view-content').innerHTML = loadingView();
    try {
      applyLeagueState(await request('/api/state'));
      model.view = normalizedView(model.view);
      $('sidebar-season').textContent = `${model.data.seasonName} season`;
      $('topbar-season').textContent = `Season ${model.data.seasonName}`;
      $('workspace-footer-note').textContent = `Updated ${new Intl.DateTimeFormat('en-GB', { hour: '2-digit', minute: '2-digit' }).format(new Date())}`;
      reconcileFilters();
      model.loading = false;
      renderNavigation();
      renderView();
      announce('League data loaded.');
    } catch (error) {
      model.data = null;
      if (error.status === 401) {
        await recoverSession();
      } else {
        model.loadError = error.message;
        renderLoadError();
        announce('League data could not be loaded.');
      }
    } finally {
      model.loading = false;
      $('refresh-button').disabled = model.busy;
      $('logout-button').disabled = model.busy;
      $('view-content').setAttribute('aria-busy', 'false');
    }
  }

  function reconcileFilters() {
    if (!model.data.fixtures.some((fixture) => String(fixture.round) === model.filters.round)) model.filters.round = 'all';
    if (!model.data.teams.some((team) => team.id === model.filters.team)) model.filters.team = 'all';
  }

  function loadingView() {
    return '<div class="loading-state" role="status"><span class="loader" aria-hidden="true"></span><span>Loading league data…</span></div>';
  }

  function renderLoadError() {
    $('view-content').innerHTML = `<div class="panel">${emptyState('League data is unavailable', model.loadError || 'Please try loading the league again.', '<button class="button button-primary" type="button" data-action="refresh">Try again</button>', 'alert')}</div>`;
  }

  function navigate(view, pushHistory = true) {
    if (model.busy) return;
    view = normalizedView(view);
    model.view = view;
    if (pushHistory && window.location.hash !== `#${view}`) history.pushState(null, '', `#${view}`);
    setMenu(false);
    renderNavigation();
    renderView();
    window.scrollTo(0, 0);
    focusPageHeading();
  }

  function focusPageHeading() {
    const heading = document.querySelector('#view-content h1');
    if (heading) {
      heading.tabIndex = -1;
      heading.focus({ preventScroll: true });
    } else if (!$('app-shell').hidden) {
      $('main-content').focus({ preventScroll: true });
    }
  }

  function renderView() {
    const definition = viewDefinitions.find((view) => view.id === model.view);
    $('current-view-label').textContent = definition.label;
    document.title = `${definition.label} | Riverside`;
    if (model.loading) {
      $('view-content').innerHTML = loadingView();
      return;
    }
    if (!model.data) {
      renderLoadError();
      return;
    }
    const renderers = { overview: overviewView, table: leagueTableView, fixtures: fixturesView, scorers: scorersView, squad: squadView, register: registerView, referee: refereeView, season: seasonView };
    $('view-content').innerHTML = renderers[model.view]();
    if (model.view === 'fixtures') renderFixtureList();
    if (model.view === 'referee') renderRefereeList();
  }

  function pageHeading(title, description, action = '') {
    return `<div class="page-heading"><div><span class="eyebrow">RIVERSIDE · ${e(model.data.seasonName)} SEASON</span><h1>${e(title)}</h1><p>${e(description)}</p></div>${action}</div>`;
  }

  function viewLink(view, label, primary = false, iconName = 'arrow') {
    return `<a class="${primary ? 'button button-primary' : 'text-button'}" href="#${e(view)}" data-view="${e(view)}">${primary && iconName === 'plus' ? icon('plus') : ''}${e(label)}${iconName === 'arrow' ? '<span aria-hidden="true">→</span>' : ''}</a>`;
  }

  function emptyState(title, description, action = '', iconName = 'calendar') {
    return `<div class="empty-state"><span class="empty-icon">${icon(iconName)}</span><h3>${e(title)}</h3><p>${e(description)}</p>${action}</div>`;
  }

  function panelHeader(title, description = '', action = '') {
    return `<div class="panel-header"><div><h2>${e(title)}</h2>${description ? `<p>${e(description)}</p>` : ''}</div>${action}</div>`;
  }

  function statCard(label, value, note, iconName) {
    return `<div class="stat-card"><div class="stat-label"><span>${e(label)}</span>${icon(iconName)}</div><strong class="stat-value">${e(value)}</strong>${note ? `<span class="stat-note">${e(note)}</span>` : ''}</div>`;
  }

  function dateValue(value) {
    const date = new Date(value.length === 10 ? `${value}T12:00:00` : value);
    return Number.isNaN(date.getTime()) ? null : date;
  }

  function dateText(value, long = false) {
    const date = dateValue(value);
    return date ? new Intl.DateTimeFormat('en-GB', long
      ? { weekday: 'long', day: 'numeric', month: 'long', year: 'numeric' }
      : { weekday: 'short', day: 'numeric', month: 'short' }).format(date) : value;
  }

  function birthText(value) {
    const date = dateValue(value);
    return date ? new Intl.DateTimeFormat('en-GB', { day: 'numeric', month: 'short', year: 'numeric' }).format(date) : value;
  }

  function timeText(value) {
    const date = dateValue(value);
    return date ? new Intl.DateTimeFormat('en-GB', { hour: '2-digit', minute: '2-digit', hour12: false }).format(date) : '—';
  }

  function localToday() {
    const now = new Date();
    return `${now.getFullYear()}-${String(now.getMonth() + 1).padStart(2, '0')}-${String(now.getDate()).padStart(2, '0')}`;
  }

  function orderedFixtures(fixtures, descending = false) {
    return [...fixtures].sort((left, right) => (descending ? -1 : 1) * left.kickOff.localeCompare(right.kickOff));
  }

  function formBadges(form) {
    if (!form) return '<span class="form-none" aria-label="No matches played">—</span>';
    const outcomes = { W: ['win', 'Win'], D: ['draw', 'Draw'], L: ['loss', 'Loss'] };
    const letters = [...form].filter((letter) => outcomes[letter]);
    return `<span class="form-badges" aria-label="Recent form: ${e(letters.map((letter) => outcomes[letter][1]).join(', '))}">${letters.map((letter) => `<span class="form-badge form-${outcomes[letter][0]}" title="${outcomes[letter][1]}" aria-hidden="true">${letter}</span>`).join('')}</span>`;
  }

  function formLegend() {
    return '<div class="legend" aria-label="Form legend"><span><span class="form-badge form-win">W</span>Win</span><span><span class="form-badge form-draw">D</span>Draw</span><span><span class="form-badge form-loss">L</span>Loss</span></div>';
  }

  function standingsTable(rows, compact = false) {
    if (!rows.length) return emptyState('No standings yet', 'League standings will appear when teams are available.', '', 'table');
    const numericHeading = (short, full) => `<th scope="col" class="numeric"><abbr title="${full}">${short}</abbr></th>`;
    return `<div class="table-scroll" tabindex="0" role="region" aria-label="${compact ? 'Leading teams' : 'League standings'}; scroll horizontally for all columns"><table class="data-table ${compact ? 'table-compact' : 'table-full'}"><caption class="sr-only">${e(model.data.seasonName)} league standings</caption><thead><tr><th scope="col">#</th><th scope="col">Club</th>${numericHeading('P', 'Played')}${compact ? '' : numericHeading('W', 'Won') + numericHeading('D', 'Drawn') + numericHeading('L', 'Lost') + numericHeading('GF', 'Goals for') + numericHeading('GA', 'Goals against')}${numericHeading('GD', 'Goal difference')}${numericHeading('Pts', 'Points')}<th scope="col">Form</th></tr></thead><tbody>${rows.map((row) => {
      const mine = row.teamId === model.session.user.teamId;
      return `<tr${mine ? ' class="my-team"' : ''}><td class="rank${row.position === 1 ? ' rank-leading' : ''}">${e(row.position)}</td><td class="team-cell"><span class="club-identity">${clubBadge(row.teamId, row.team)}<span class="club-text">${e(row.team)}${mine ? '<span class="you-label">YOU</span>' : ''}</span></span></td><td class="numeric">${e(row.played)}</td>${compact ? '' : `<td class="numeric">${e(row.won)}</td><td class="numeric">${e(row.drawn)}</td><td class="numeric">${e(row.lost)}</td><td class="numeric">${e(row.goalsFor)}</td><td class="numeric">${e(row.goalsAgainst)}</td>`}<td class="numeric">${e(row.goalDifference)}</td><td class="numeric points">${e(row.points)}</td><td>${formBadges(row.form)}</td></tr>`;
    }).join('')}</tbody></table></div>`;
  }

  function clubBadge(teamId, name) {
    const initials = String(name).trim().split(/\s+/).slice(0, 2).map((word) => word[0]).join('').toUpperCase();
    const color = [...String(teamId)].reduce((total, character) => total + character.charCodeAt(0), 0) % 6;
    return `<span class="club-badge club-color-${color}" aria-hidden="true">${e(initials)}</span>`;
  }

  function matchSpotlight(fixture) {
    if (!fixture) return '';
    return `<button class="match-spotlight" type="button" data-match="${e(fixture.id)}" aria-label="Latest result: ${e(fixture.homeTeam)} ${e(fixture.homeGoals)} to ${e(fixture.awayGoals)} ${e(fixture.awayTeam)}. View match details"><span class="spotlight-meta"><strong>LATEST RESULT</strong><span>Round ${e(fixture.round)} · ${e(dateText(fixture.kickOff))}</span></span><span class="spotlight-match"><span class="spotlight-club">${clubBadge(fixture.homeTeamId, fixture.homeTeam)}<span>${e(fixture.homeTeam)}</span></span><span class="spotlight-score"><strong>${e(fixture.homeGoals)} <span>–</span> ${e(fixture.awayGoals)}</strong><small>FULL TIME</small></span><span class="spotlight-club">${clubBadge(fixture.awayTeamId, fixture.awayTeam)}<span>${e(fixture.awayTeam)}</span></span></span><span class="spotlight-link">View match details ${icon('arrow')}</span></button>`;
  }

  function compactMatch(fixture) {
    const played = fixture.status === 'Played';
    return `<button class="compact-match" type="button" data-match="${e(fixture.id)}" aria-label="Match details: ${e(fixture.homeTeam)} versus ${e(fixture.awayTeam)}, ${e(dateText(fixture.kickOff))}"><span class="compact-match-meta"><span>Round ${e(fixture.round)} · ${e(dateText(fixture.kickOff))}</span><span class="${played ? 'badge badge-played' : ''}">${played ? 'Full time' : e(timeText(fixture.kickOff))}</span></span><span class="compact-team-row"><span class="club-identity">${clubBadge(fixture.homeTeamId, fixture.homeTeam)}<span class="club-text">${e(fixture.homeTeam)}</span></span><strong>${played ? e(fixture.homeGoals) : '<span class="fixture-dash">—</span>'}</strong></span><span class="compact-team-row"><span class="club-identity">${clubBadge(fixture.awayTeamId, fixture.awayTeam)}<span class="club-text">${e(fixture.awayTeam)}</span></span><strong>${played ? e(fixture.awayGoals) : '<span class="fixture-dash">—</span>'}</strong></span></button>`;
  }

  function fixturePanel(title, fixtures, description, emptyDescription) {
    return `<section class="panel">${panelHeader(title, description, viewLink('fixtures', 'View all'))}${fixtures.length ? fixtures.map(compactMatch).join('') : emptyState('Nothing here yet', emptyDescription)}</section>`;
  }

  function scorerTable(rows, compact = false) {
    if (!rows.length) return emptyState('No scorers yet', 'Players will appear here when goal events are recorded.', '', 'ball');
    return `<div class="table-scroll" tabindex="0" role="region" aria-label="Top scorers table"><table class="data-table${compact ? '' : ' scorers-table'}"><caption class="sr-only">Leading goal scorers</caption><thead><tr><th scope="col">#</th><th scope="col">Player</th>${compact ? '' : '<th scope="col">Club</th>'}<th scope="col" class="numeric">Goals</th></tr></thead><tbody>${rows.map((player, index) => `<tr><td class="rank${index === 0 ? ' rank-leading' : ''}">${index + 1}</td><td><span class="scorer-name">${e(player.name)}</span>${compact ? `<br><span class="position-label">${e(player.team)}</span>` : ''}</td>${compact ? '' : `<td>${e(player.team)}</td>`}<td class="numeric scorer-goals">${e(player.goals)}</td></tr>`).join('')}</tbody></table></div>`;
  }

  function overviewView() {
    const { user, stats, fixtures, table, scorers, seasonName } = model.data;
    const roleAction = user.role === 'Manager' ? viewLink('squad', 'Manage my squad', true)
      : user.role === 'Referee' ? viewLink('referee', 'Referee workspace', true)
        : viewLink('season', 'Manage season', true);
    const scheduled = orderedFixtures(fixtures.filter((fixture) => fixture.status === 'Scheduled')).slice(0, 3);
    const results = orderedFixtures(fixtures.filter((fixture) => fixture.status === 'Played'), true).slice(0, 3);
    let roleStrip = '';
    if (user.role === 'Manager') {
      roleStrip = `<div class="role-strip"><div><strong>${e(user.team || 'Your club')}</strong><p>Your club at a glance. Recent form, straight from the league.</p></div>${formBadges(model.data.form)}</div>`;
    } else if (user.role === 'Referee') {
      const ready = fixtures.filter(canRecord).length;
      roleStrip = `<div class="role-strip"><div><strong>${ready} assigned ${ready === 1 ? 'match is' : 'matches are'} ready to record</strong><p>Enter the final score and goal events in your referee workspace.</p></div>${viewLink('referee', 'View assignments')}</div>`;
    }
    return `${pageHeading('League overview', `Welcome back, ${user.name}. Here is your league at a glance.`, roleAction)}
      <div class="overview-hero"><section class="league-banner" aria-label="Current league season"><div class="league-banner-title">${brandMark}<div><h2>A local game.<br>A league of our own.</h2><p>${e(stats.teams)} clubs. One community. All season long.</p></div></div><div class="season-progress"><div class="season-progress-label"><strong>${e(seasonName)} SEASON</strong><span>${e(stats.played)} / ${e(stats.fixtures)} played</span></div><progress value="${e(stats.played)}" max="${e(stats.fixtures || 1)}" aria-label="Season matches completed">${e(stats.played)} of ${e(stats.fixtures)}</progress></div></section>${matchSpotlight(results[0])}</div>
      <div class="stats-grid">${statCard('Teams', stats.teams, 'Across the league', 'users')}${statCard('Fixtures', stats.fixtures, 'This season', 'calendar')}${statCard('Matches played', stats.played, 'Results recorded', 'check')}${statCard('Goals scored', stats.goals, 'Every goal counts', 'ball')}</div>
      ${roleStrip}<div class="dashboard-grid"><div class="stack"><section class="panel">${panelHeader('League standings', 'Leading five clubs', viewLink('table', 'Full table'))}${standingsTable(table.slice(0, 5), true)}<div class="panel-footer">${formLegend()}<span>Official league standings</span></div></section><section class="panel">${panelHeader('In the goals', 'Leading scorers this season', viewLink('scorers', 'All scorers'))}${scorerTable(scorers.slice(0, 3), true)}</section></div><div class="stack">${fixturePanel('Next scheduled', scheduled, 'Coming up on the fixture list', 'No scheduled fixtures are available.')}${fixturePanel('Latest results', results, 'The most recently played fixtures', 'Results will appear after a referee records a match.')}</div></div>`;
  }

  function leagueTableView() {
    return `${pageHeading('League table', 'Every club. Every point. The complete season standings.')}
      <section class="panel">${panelHeader('Season standings', `${model.data.stats.teams} clubs · ${model.data.stats.played} matches played`, `<span class="badge badge-played">${e(model.data.seasonName)}</span>`)}${standingsTable(model.data.table)}<div class="panel-footer">${formLegend()}<span>Form shows the latest recorded matches.</span></div></section><p class="table-caption">P played · W won · D drawn · L lost · GF goals for · GA goals against · GD goal difference · Pts points. Standings and form are supplied by the league.</p>`;
  }

  function option(value, label, selected) {
    return `<option value="${e(value)}"${String(value) === String(selected) ? ' selected' : ''}>${e(label)}</option>`;
  }

  function fixturesView() {
    const rounds = [...new Set(model.data.fixtures.map((fixture) => fixture.round))].sort((left, right) => left - right);
    return `${pageHeading('Fixtures & results', 'Follow the schedule and explore the story behind every score.')}
      <div class="filters" aria-label="Fixture filters"><div class="field"><label for="filter-round">Round</label><select id="filter-round">${option('all', 'All rounds', model.filters.round)}${rounds.map((round) => option(round, `Round ${round}`, model.filters.round)).join('')}</select></div><div class="field"><label for="filter-team">Team</label><select id="filter-team">${option('all', 'All teams', model.filters.team)}${model.data.teams.map((team) => option(team.id, team.name, model.filters.team)).join('')}</select></div><div class="field"><label for="filter-status">Match status</label><select id="filter-status">${option('all', 'All matches', model.filters.status)}${option('Scheduled', 'Scheduled', model.filters.status)}${option('Played', 'Played', model.filters.status)}</select></div><span id="fixture-count" class="filters-count" role="status"></span></div><div id="fixture-list"></div>`;
  }

  function fixtureRow(fixture, referee = false) {
    const played = fixture.status === 'Played';
    const ready = canRecord(fixture);
    return `<div class="fixture-row${referee ? ' referee-row' : ''}"><button class="fixture-open" type="button" data-match="${e(fixture.id)}" aria-label="Match details: ${e(fixture.homeTeam)} versus ${e(fixture.awayTeam)}, ${e(dateText(fixture.kickOff))}, ${played ? `score ${e(fixture.homeGoals)} to ${e(fixture.awayGoals)}` : e(timeText(fixture.kickOff))}"><span class="fixture-meta"><strong>${e(dateText(fixture.kickOff))}</strong><span>${played ? 'Full time' : `${e(timeText(fixture.kickOff))} kick-off`}</span></span><span class="fixture-match"><span class="fixture-team fixture-home">${e(fixture.homeTeam)}</span><span class="fixture-score${played ? '' : ' scheduled'}">${played ? `${e(fixture.homeGoals)} <span aria-hidden="true">–</span> ${e(fixture.awayGoals)}` : 'vs'}</span><span class="fixture-team">${e(fixture.awayTeam)}</span></span>${referee ? '' : `<span class="fixture-status"><span class="badge${played ? ' badge-played' : ''}">${e(fixture.status)}</span></span><span class="fixture-chevron" aria-hidden="true">›</span>`}</button>${referee ? `<div class="referee-actions">${ready ? `<button class="button button-primary button-small" type="button" data-record="${e(fixture.id)}">Record result</button>` : `<span class="referee-note">${played ? 'Result saved' : 'Available after kick-off'}</span>`}</div>` : ''}</div>`;
  }

  function groupedFixtures(fixtures, referee = false) {
    const groups = new Map();
    [...fixtures].sort((a, b) => a.round - b.round || a.kickOff.localeCompare(b.kickOff)).forEach((fixture) => {
      if (!groups.has(fixture.round)) groups.set(fixture.round, []);
      groups.get(fixture.round).push(fixture);
    });
    return [...groups.entries()].map(([round, matches]) => `<section class="panel fixture-group"><div class="panel-header"><h2 class="round-heading">Round ${e(round)} <span>${matches.length} ${matches.length === 1 ? 'match' : 'matches'}</span></h2></div>${matches.map((fixture) => fixtureRow(fixture, referee)).join('')}</section>`).join('');
  }

  function renderFixtureList() {
    const { round, team, status } = model.filters;
    const matches = model.data.fixtures.filter((fixture) => (round === 'all' || String(fixture.round) === round)
      && (team === 'all' || fixture.homeTeamId === team || fixture.awayTeamId === team)
      && (status === 'all' || fixture.status === status));
    $('fixture-count').textContent = `${matches.length} ${matches.length === 1 ? 'match' : 'matches'}`;
    $('fixture-list').innerHTML = matches.length ? groupedFixtures(matches)
      : `<div class="panel">${emptyState('No matching fixtures', 'Try another round, team or match status.', '<button class="button button-small" type="button" data-action="clear-filters">Clear filters</button>')}</div>`;
  }

  function scorersView() {
    const leader = model.data.scorers[0];
    return `${pageHeading('Top scorers', 'The players making their mark on the scoresheet.')}${leader ? `<div class="scorer-leader"><div><span class="eyebrow">LEADING THE SCORING CHART</span><h2>${e(leader.name)}</h2><p>${e(leader.team)}</p></div><div class="scorer-leader-total"><strong>${e(leader.goals)}</strong><span>${leader.goals === 1 ? 'goal' : 'goals'} this season</span></div></div>` : ''}<section class="panel">${panelHeader('Scoring chart', 'Goals and penalty goals · own goals excluded')}${scorerTable(model.data.scorers)}<div class="panel-footer"><span>Based on recorded match events.</span><span>${model.data.scorers.length} ${model.data.scorers.length === 1 ? 'scorer' : 'scorers'}</span></div></section>`;
  }

  function squadView() {
    const { user, teams, squad, table, fixtures, form } = model.data;
    const team = teams.find((entry) => entry.id === user.teamId);
    const standing = table.find((entry) => entry.teamId === user.teamId);
    const next = orderedFixtures(fixtures.filter((fixture) => fixture.status === 'Scheduled' && (fixture.homeTeamId === user.teamId || fixture.awayTeamId === user.teamId)))[0];
    return `${pageHeading('My squad', 'Your players, your club, your season.', viewLink('register', 'Register player', true, 'plus'))}<section class="panel club-summary"><div><span class="eyebrow">YOUR CLUB</span><h2>${e(user.team || 'No club assigned')}</h2><p>${team ? `${e(team.homeGround)} · Founded ${e(team.foundedYear)}` : 'Contact the league administrator to assign your club.'}</p></div><div class="club-summary-meta"><div class="club-stat"><span>Registered players</span><strong>${squad.length}</strong></div><div class="club-stat"><span>League position</span><strong>${standing ? e(standing.position) : '—'}</strong></div><div class="club-stat"><span>Recent form</span>${formBadges(form)}</div></div></section><div class="squad-layout"><section class="panel">${panelHeader('First-team squad', `${squad.length} registered ${squad.length === 1 ? 'player' : 'players'}`)}${squad.length ? `<div class="table-scroll" tabindex="0" role="region" aria-label="Squad table"><table class="data-table squad-table"><caption class="sr-only">${e(user.team)} squad</caption><thead><tr><th scope="col">No.</th><th scope="col">Player</th><th scope="col">Position</th><th scope="col">Date of birth</th><th scope="col" class="numeric">Goals</th></tr></thead><tbody>${squad.map((player) => `<tr><td><span class="shirt-number">${e(player.shirtNumber)}</span></td><td class="scorer-name">${e(player.name)}</td><td>${e(player.position)}</td><td class="muted tabular">${e(birthText(player.dateOfBirth))}</td><td class="numeric points">${e(player.goals)}</td></tr>`).join('')}</tbody></table></div>` : emptyState('Build your squad', 'Register your first player to get your club ready for matchday.', viewLink('register', 'Register player', true, 'plus'), 'users')}</section><div class="stack"><section class="panel">${panelHeader('Next scheduled fixture')}${next ? compactMatch(next) : emptyState('No scheduled match', 'Your next scheduled fixture will appear here.')}<div class="panel-footer">${viewLink('fixtures', 'All fixtures')}</div></section><section class="panel help-panel"><h2>Keep your club match-ready</h2><p>Register players with their correct name, date of birth and shirt number. Goal totals and recent form update when referees record results.</p>${viewLink('table', 'See your league position')}</section></div></div>`;
  }

  function registerView() {
    const { user } = model.data;
    if (!user.teamId) return `${pageHeading('Register player', 'Add a player to your club.')}<div class="panel">${emptyState('No club assigned', 'Ask the league administrator to assign a club to your manager account.', '', 'users')}</div>`;
    return `${pageHeading('Register player', 'Add a new player to your club’s registered squad.', viewLink('squad', 'Back to my squad'))}<div class="form-layout"><section class="panel form-panel">${panelHeader('Player details', 'All fields are required.')}<div class="panel-body"><form id="register-form"><div class="notice notice-error form-error" role="alert" tabindex="-1" hidden></div><fieldset><div class="field team-readonly"><label for="player-team">Club</label><input id="player-team" value="${e(user.team)}" readonly><span class="field-help">Players are registered to your assigned club.</span></div><div class="field"><label for="player-name">Full name</label><input id="player-name" name="name" autocomplete="off" maxlength="1024" required placeholder="Player’s full name"></div><div class="form-grid"><div class="field"><label for="player-dateOfBirth">Date of birth</label><input id="player-dateOfBirth" name="dateOfBirth" type="date" max="${localToday()}" required></div><div class="field"><label for="player-position">Position</label><select id="player-position" name="position" required><option value="">Select a position</option>${['Goalkeeper', 'Defender', 'Midfielder', 'Forward'].map((position) => option(position, position, '')).join('')}</select></div></div><div class="field"><label for="player-shirtNumber">Shirt number</label><input id="player-shirtNumber" name="shirtNumber" type="number" min="1" max="99" step="1" required placeholder="1–99" aria-describedby="shirt-help"><span id="shirt-help" class="field-help">Choose a number from 1 to 99 that is not already used in your squad.</span></div><div class="form-actions"><a class="button" href="#squad" data-view="squad">Cancel</a><button class="button button-primary" type="submit">${icon('addUser')}Register player</button></div></fieldset></form></div></section><aside class="panel help-panel"><h2>Before you register</h2><ul><li>Check the player’s details before saving.</li><li>Each player needs a unique shirt number within your club.</li><li>The league validates the registration. Any issue will appear here without losing your entries.</li></ul></aside></div>`;
  }

  function canRecord(fixture) {
    return model.session?.user?.role === 'Referee' && fixture.recordable === true && fixture.refereeId === model.session.user.id;
  }

  function assignedFixtures() {
    return model.data.fixtures.filter((fixture) => fixture.refereeId === model.session.user.id);
  }

  function refereeView() {
    const assigned = assignedFixtures();
    return `${pageHeading('Referee workspace', 'Your appointments. Accurate results. A complete match record.')}<div class="referee-stats">${statCard('Assigned matches', assigned.length, 'Your season appointments', 'whistle')}${statCard('Ready to record', assigned.filter(canRecord).length, 'Kick-off has passed', 'clock')}${statCard('Results recorded', assigned.filter((fixture) => fixture.status === 'Played').length, 'Completed match records', 'check')}</div><div class="role-strip"><div><strong>Record the full story of the match</strong><p>Results are available only for your assigned, unplayed fixtures after kick-off. Add every goal event before saving.</p></div></div><div class="filters"><div class="field"><label for="referee-filter">Show assignments</label><select id="referee-filter">${option('all', 'All assigned matches', model.refereeFilter)}${option('ready', 'Ready to record', model.refereeFilter)}${option('Scheduled', 'Scheduled', model.refereeFilter)}${option('Played', 'Played', model.refereeFilter)}</select></div><span id="referee-count" class="filters-count" role="status"></span></div><div id="referee-list"></div>`;
  }

  function renderRefereeList() {
    const matches = assignedFixtures().filter((fixture) => model.refereeFilter === 'all' || (model.refereeFilter === 'ready' ? canRecord(fixture) : fixture.status === model.refereeFilter));
    $('referee-count').textContent = `${matches.length} ${matches.length === 1 ? 'assignment' : 'assignments'}`;
    $('referee-list').innerHTML = matches.length ? groupedFixtures(matches, true)
      : `<div class="panel">${emptyState('No matches in this view', model.refereeFilter === 'ready' ? 'Your assigned matches become available to record after kick-off. Refresh the data to check for updates.' : 'Assigned fixtures matching this selection will appear here.', '<button class="button button-small" type="button" data-action="refresh">Refresh assignments</button>', 'whistle')}</div>`;
  }

  function seasonView() {
    return `${pageHeading('Season management', 'Close the current chapter and prepare the next season.')}<div class="form-layout"><div><section class="panel season-overview" aria-label="Current season summary"><div><span>Current season</span><strong>${e(model.data.seasonName)}</strong></div><div><span>Recorded results</span><strong>${e(model.data.stats.played)} <span>of ${e(model.data.stats.fixtures)} fixtures</span></strong></div></section><section class="panel form-panel">${panelHeader('Start a new season', 'Administrator action · archives the current season')}<div class="panel-body"><div class="notice notice-warning"><strong>This changes the active league season.</strong><p>The three current season CSV files will be archived. Current fixtures, results and goal events will be replaced with a new schedule of 90 fixtures. Clubs and registered players are retained.</p></div><form id="season-form"><div class="notice notice-error form-error" role="alert" tabindex="-1" hidden></div><fieldset><div class="field"><label for="season-name">Current season to archive</label><input id="season-name" name="seasonName" value="${e(model.data.seasonName)}" readonly aria-describedby="season-name-help"><span id="season-name-help" class="field-help">The archive uses the current season’s YYYY-YY name, not the new season’s name.</span></div><div class="field"><label for="season-firstSaturday">First Saturday of the new season</label><input id="season-firstSaturday" name="firstSaturday" type="date" required aria-describedby="saturday-help"><span id="saturday-help" class="field-help">Choose a Saturday. The league validates the start date before creating the schedule.</span></div><label class="confirmation" for="season-confirm"><input id="season-confirm" name="confirm" type="checkbox" required><span><strong>I confirm the season rollover.</strong>Archive ${e(model.data.seasonName)} and replace the active fixtures, results and events with 90 new fixtures.</span></label><div class="form-actions"><button id="season-submit" class="button button-primary" type="submit" disabled>${icon('calendar')}Archive & start season</button></div></fieldset></form></div></section></div><aside class="panel help-panel"><h2>A clear record of the season</h2><p>The league archives these three files before the new schedule is saved:</p><ul class="archive-list"><li>${icon('file')}<code>fixtures.csv</code></li><li>${icon('file')}<code>results.csv</code></li><li>${icon('file')}<code>events.csv</code></li></ul><p class="record-caption">An existing archive is not overwritten. The archive location appears in the confirmation after a successful rollover.</p><p>No change is made until you confirm and submit.</p></aside></div>`;
  }

  function fixtureById(id) {
    return model.data?.fixtures.find((fixture) => fixture.id === id);
  }

  function eventLabel(type) {
    return { Goal: 'Goal', PenaltyGoal: 'Penalty goal', OwnGoal: 'Own goal' }[type] || type;
  }

  function openDialog(content) {
    const dialog = $('match-dialog');
    if (!dialog.open) model.dialogTrigger = document.activeElement;
    $('dialog-content').innerHTML = content;
    document.body.classList.add('modal-open');
    if (!dialog.open) dialog.showModal();
    const initialFocus = dialog.querySelector('[autofocus]') || dialog.querySelector('button');
    if (initialFocus) initialFocus.focus({ preventScroll: true });
  }

  function closeDialog() {
    if ($('match-dialog').open) $('match-dialog').close();
    document.body.classList.remove('modal-open');
    model.recordFixtureId = null;
  }

  function openMatch(id) {
    if (model.busy) return;
    const fixture = fixtureById(id);
    if (!fixture) return;
    const played = fixture.status === 'Played';
    const ground = model.data.teams.find((team) => team.id === fixture.homeTeamId)?.homeGround;
    openDialog(`<div class="dialog-header"><div><span class="eyebrow">ROUND ${e(fixture.round)} · ${e(model.data.seasonName)}</span><h2 id="dialog-title">Match details</h2></div><button class="icon-button" type="button" data-action="close-dialog" aria-label="Close match details" autofocus>×</button></div><div class="dialog-body"><div class="match-scoreboard"><div>${clubBadge(fixture.homeTeamId, fixture.homeTeam)}<h3>${e(fixture.homeTeam)}</h3><span class="home-away">Home</span></div><div><div class="match-scoreline${played ? '' : ' time'}">${played ? `${e(fixture.homeGoals)} – ${e(fixture.awayGoals)}` : e(timeText(fixture.kickOff))}</div><span class="badge${played ? ' badge-played' : ''}">${played ? 'Full time' : e(fixture.status)}</span></div><div>${clubBadge(fixture.awayTeamId, fixture.awayTeam)}<h3>${e(fixture.awayTeam)}</h3><span class="home-away">Away</span></div></div><dl class="match-facts"><div><dt>Date</dt><dd>${e(dateText(fixture.kickOff, true))}</dd></div><div><dt>Kick-off</dt><dd>${e(timeText(fixture.kickOff))}</dd></div><div><dt>Referee</dt><dd>${e(fixture.referee)}</dd></div><div><dt>Ground</dt><dd>${e(ground || 'Not specified')}</dd></div></dl><h3 class="events-heading">Goal events</h3>${fixture.events.length ? `<ol class="event-list">${fixture.events.map((event) => `<li class="event-item"><span class="event-minute">${e(event.minute)}′</span>${icon('ball')}<div class="event-player"><strong>${e(event.player)}</strong><span>${e(event.team)}</span></div><span class="event-type">${e(eventLabel(event.eventType))}</span></li>`).join('')}</ol>` : `<div class="events-empty">${played ? 'No goal events recorded for this match.' : 'Goal events will appear when the result is recorded.'}</div>`}</div><div class="dialog-footer"><button class="button" type="button" data-action="close-dialog">Close</button>${canRecord(fixture) ? `<button class="button button-primary" type="button" data-record="${e(fixture.id)}">Record result ${icon('arrow')}</button>` : ''}</div>`);
  }

  function openRecord(id) {
    if (model.busy) return;
    const fixture = fixtureById(id);
    if (!fixture || !canRecord(fixture)) {
      setNotice('This match is not available for you to record. Refresh the league data to check its status.', 'error');
      return;
    }
    model.recordFixtureId = id;
    model.eventCounter = 0;
    openDialog(`<div class="dialog-header"><div><span class="eyebrow">ROUND ${e(fixture.round)} · ${e(dateText(fixture.kickOff))} · ${e(timeText(fixture.kickOff))}</span><h2 id="dialog-title">Record match result</h2></div><button class="icon-button" type="button" data-action="close-dialog" data-lock aria-label="Close result form">×</button></div><form id="result-form" data-fixture="${e(fixture.id)}"><div class="notice notice-error form-error record-error" role="alert" tabindex="-1" hidden></div><fieldset><div class="dialog-body"><div class="score-inputs"><div class="field"><label for="result-homeGoals">${e(fixture.homeTeam)}<span class="sr-only"> home goals</span></label><input id="result-homeGoals" name="homeGoals" type="number" min="0" step="1" value="0" required autofocus></div><span class="score-input-separator" aria-hidden="true">–</span><div class="field"><label for="result-awayGoals">${e(fixture.awayTeam)}<span class="sr-only"> away goals</span></label><input id="result-awayGoals" name="awayGoals" type="number" min="0" step="1" value="0" required></div></div><div class="event-editor-heading"><h3>Goal events</h3><button class="button button-small" type="button" data-action="add-event">${icon('plus')}Add goal event</button></div><p class="event-editor-help">Add one event for every goal, using a minute from 1 to 90. Only players from these two teams are available. An own goal counts for the opposing team. For 0–0, leave the event list empty.</p><div id="event-rows"></div><div id="events-empty" class="events-empty">No goal events added.</div><p class="record-caption">Check the final score and every goal event. The league validates them together before saving the result.</p></div><div class="dialog-footer"><button class="button" type="button" data-action="close-dialog" data-lock>Cancel</button><button id="result-submit" class="button button-primary" type="submit">${icon('check')}Save result</button></div></fieldset></form>`);
  }

  function addEvent() {
    const fixture = fixtureById(model.recordFixtureId);
    if (!fixture || !canRecord(fixture) || model.busy) return;
    const index = ++model.eventCounter;
    const options = [fixture.homeTeamId, fixture.awayTeamId].map((teamId) => {
      const teamName = teamId === fixture.homeTeamId ? fixture.homeTeam : fixture.awayTeam;
      const players = model.data.players.filter((player) => player.teamId === teamId);
      return `<optgroup label="${e(teamName)}">${players.map((player) => option(player.id, `${player.shirtNumber} · ${player.name}`, '')).join('')}</optgroup>`;
    }).join('');
    const row = document.createElement('div');
    row.className = 'event-editor-row';
    row.dataset.event = String(index);
    row.innerHTML = `<div class="field"><label for="event-minute-${index}">Minute</label><input id="event-minute-${index}" name="eventMinute" type="number" min="1" max="90" step="1" placeholder="1–90" required aria-label="Goal event ${index} minute"></div><div class="field event-player-field"><label for="event-player-${index}">Player</label><select id="event-player-${index}" name="eventPlayer" required aria-label="Goal event ${index} player"><option value="">Select a player</option>${options}</select></div><div class="field event-type-field"><label for="event-type-${index}">Event type</label><select id="event-type-${index}" name="eventType" aria-label="Goal event ${index} type">${['Goal', 'PenaltyGoal', 'OwnGoal'].map((type) => option(type, eventLabel(type), 'Goal')).join('')}</select></div><button class="icon-button" type="button" data-remove-event="${index}" aria-label="Remove goal event ${index}">×</button>`;
    $('event-rows').append(row);
    $('events-empty').hidden = true;
    $(`event-minute-${index}`).focus();
    announce(`Goal event ${index} added.`);
  }

  function removeEvent(button) {
    if (model.busy) return;
    const row = button.closest('.event-editor-row');
    row.remove();
    $('events-empty').hidden = $('event-rows').children.length > 0;
    document.querySelector('[data-action="add-event"]').focus();
    announce('Goal event removed.');
  }

  function setBusy(busy, form = null) {
    model.busy = busy;
    document.querySelectorAll('[data-lock]').forEach((element) => { element.disabled = busy; });
    $('refresh-button').disabled = busy || model.loading;
    if (form) {
      form.setAttribute('aria-busy', String(busy));
      const fieldset = form.querySelector('fieldset');
      if (fieldset) fieldset.disabled = busy || form.dataset.uncertain === 'true';
      const submit = form.querySelector('[type="submit"]');
      if (submit) {
        if (busy) {
          submit.dataset.originalLabel = submit.textContent;
          submit.textContent = 'Saving…';
        } else if (submit.dataset.originalLabel) {
          submit.textContent = submit.dataset.originalLabel;
        }
      }
    }
    if (!busy && $('season-submit')) $('season-submit').disabled = !$('season-confirm').checked;
  }

  async function writeData(form, endpoint, payload, successView) {
    if (model.busy || model.loading || form.dataset.uncertain === 'true') return;
    const errorBox = form.querySelector('.form-error');
    const actorId = model.session.user.id;
    errorBox.hidden = true;
    setBusy(true, form);
    try {
      const response = await request(endpoint, payload);
      closeDialog();
      model.view = successView;
      history.replaceState(null, '', `#${successView}`);
      const message = `${response.message}${response.archive ? ` Archive: ${response.archive}` : ''}`;
      setNotice(message);
      await refreshState();
      focusPageHeading();
    } catch (error) {
      if (error.status === 401) {
        await recoverSession();
      } else {
        errorBox.hidden = false;
        errorBox.innerHTML = `<p>${e(error.message)}</p>`;
        if (error.status === 0) {
          form.dataset.uncertain = 'true';
          form.pendingSubmission = { endpoint, payload, actorId };
          errorBox.innerHTML += `<p>The save may have reached the server. Check the latest league data before submitting again.</p><button class="button button-small" type="button" data-check-save="${e(successView)}">Check saved data</button>`;
        } else if (error.status === 403 && /session token/i.test(error.message)) {
          errorBox.innerHTML += '<button class="button button-small" type="button" data-action="reconnect">Reconnect session</button>';
        }
        errorBox.focus();
        announce(error.message);
      }
    } finally {
      setBusy(false, form);
    }
  }

  function submissionRecorded(endpoint, payload) {
    if (endpoint === '/api/players') return model.data.squad.some((player) =>
      ['teamId', 'name', 'dateOfBirth', 'position', 'shirtNumber'].every((key) => player[key] === payload[key]));
    if (endpoint === '/api/results') return fixtureById(payload.fixtureId)?.status === 'Played';
    return model.data.stats.played === 0 && model.data.fixtures.some((fixture) =>
      fixture.round === 1 && fixture.kickOff.startsWith(`${payload.firstSaturday}T15:00`));
  }

  async function checkSavedData(form, successView) {
    if (model.busy || !form.pendingSubmission) return;
    const { endpoint, payload, actorId } = form.pendingSubmission;
    const errorBox = form.querySelector('.form-error');
    let destination = null;
    let message = '';
    setBusy(true, form);
    try {
      applyLeagueState(await request('/api/state'));
      if (model.session.user.id !== actorId) {
        destination = 'overview';
        message = 'The signed-in account changed. No draft was resubmitted under the new account.';
      } else if (submissionRecorded(endpoint, payload)) {
        destination = successView;
        message = 'A matching registration, recorded fixture or season is present. Review the latest saved records below.';
      } else {
        delete form.pendingSubmission;
        form.dataset.uncertain = 'false';
        errorBox.innerHTML = '<p>No corresponding saved change is visible yet. Your entries are preserved. Review them before retrying; the league will validate the submission again.</p>';
        errorBox.focus();
      }
    } catch (error) {
      if (error.status === 401) await recoverSession();
      else errorBox.querySelector('p').textContent = `${error.message} Your entries are still preserved; try checking again.`;
    } finally {
      setBusy(false, form);
    }
    if (destination) {
      closeDialog();
      navigate(destination);
      setNotice(message, 'warning');
    }
  }

  function registerPlayer(form) {
    if (model.session.user.role !== 'Manager' || !model.session.user.teamId) return;
    const name = $('player-name').value.trim();
    $('player-name').setCustomValidity(name ? '' : 'Enter the player’s full name.');
    if (!form.reportValidity()) return;
    void writeData(form, '/api/players', {
      teamId: model.session.user.teamId,
      name,
      dateOfBirth: $('player-dateOfBirth').value,
      position: $('player-position').value,
      shirtNumber: Number($('player-shirtNumber').value)
    }, 'squad');
  }

  function recordResult(form) {
    const fixture = fixtureById(form.dataset.fixture);
    if (!fixture || !canRecord(fixture)) return;
    if (!form.reportValidity()) return;
    const events = [...form.querySelectorAll('.event-editor-row')].map((row) => ({
      minute: Number(row.querySelector('[name="eventMinute"]').value),
      playerId: row.querySelector('[name="eventPlayer"]').value,
      eventType: row.querySelector('[name="eventType"]').value
    }));
    void writeData(form, '/api/results', {
      fixtureId: fixture.id,
      homeGoals: Number($('result-homeGoals').value),
      awayGoals: Number($('result-awayGoals').value),
      events
    }, 'referee');
  }

  function startSeason(form) {
    if (model.session.user.role !== 'Admin') return;
    const firstSaturday = $('season-firstSaturday').value;
    const date = dateValue(firstSaturday);
    $('season-firstSaturday').setCustomValidity(date && date.getDay() !== 6 ? 'Choose a Saturday for the first matchday.' : '');
    if (!form.reportValidity() || !$('season-confirm').checked) return;
    void writeData(form, '/api/season', {
      firstSaturday,
      seasonName: model.data.seasonName,
      confirm: true
    }, 'season');
  }

  function updateSidebarAccess() {
    const open = $('sidebar').classList.contains('is-open');
    $('sidebar').inert = mobileQuery.matches && !open;
    if (!mobileQuery.matches) {
      $('menu-backdrop').hidden = true;
      $('sidebar').classList.remove('is-open');
      $('menu-toggle').setAttribute('aria-expanded', 'false');
      document.body.classList.remove('menu-open');
    }
  }

  function setMenu(open) {
    const isOpen = open && mobileQuery.matches;
    $('sidebar').classList.toggle('is-open', isOpen);
    $('menu-backdrop').hidden = !isOpen;
    $('menu-toggle').setAttribute('aria-expanded', String(isOpen));
    document.body.classList.toggle('menu-open', isOpen);
    updateSidebarAccess();
    if (isOpen) $('menu-close').focus();
  }

  document.addEventListener('click', (event) => {
    const control = event.target.closest('button, a');
    if (!control) return;
    if (control.matches('.skip-link')) {
      event.preventDefault();
      const main = $($('app-shell').hidden ? 'login-main' : 'main-content');
      main.focus();
      main.scrollIntoView({ block: 'start' });
      return;
    }
    if (control.hasAttribute('data-view')) {
      event.preventDefault();
      if (!model.busy && model.session?.user) navigate(control.dataset.view);
      return;
    }
    if (control.hasAttribute('data-match')) return openMatch(control.dataset.match);
    if (control.hasAttribute('data-record')) return openRecord(control.dataset.record);
    if (control.hasAttribute('data-remove-event')) return removeEvent(control);
    if (control.hasAttribute('data-check-save')) {
      void checkSavedData(control.closest('form'), control.dataset.checkSave);
      return;
    }
    switch (control.dataset.action) {
      case 'logout': void signOut(); break;
      case 'refresh': if (!model.busy) void refreshState(); break;
      case 'reconnect':
        if (!model.busy && !model.loginBusy) {
          closeDialog();
          void bootstrap();
        }
        break;
      case 'dismiss-notice': setNotice(''); break;
      case 'close-dialog': if (!model.busy) closeDialog(); break;
      case 'add-event': addEvent(); break;
      case 'clear-filters':
        model.filters = { round: 'all', team: 'all', status: 'all' };
        renderView();
        $('filter-round').focus();
        break;
      default: break;
    }
  });

  document.addEventListener('submit', (event) => {
    if (event.target.id === 'login-form') {
      void signIn(event);
      return;
    }
    const handlers = { 'register-form': registerPlayer, 'result-form': recordResult, 'season-form': startSeason };
    if (handlers[event.target.id]) {
      event.preventDefault();
      if (!model.busy) handlers[event.target.id](event.target);
    }
  });

  document.addEventListener('change', (event) => {
    const target = event.target;
    const filters = { 'filter-round': 'round', 'filter-team': 'team', 'filter-status': 'status' };
    if (filters[target.id]) {
      model.filters[filters[target.id]] = target.value;
      renderFixtureList();
    } else if (target.id === 'referee-filter') {
      model.refereeFilter = target.value;
      renderRefereeList();
    } else if (target.id === 'season-confirm') {
      $('season-submit').disabled = !target.checked || model.busy;
    }
  });

  document.addEventListener('input', (event) => {
    if (event.target.matches('input, select')) event.target.setCustomValidity('');
  });
  document.addEventListener('invalid', (event) => {
    const field = event.target;
    if (!field.matches('input, select') || field.validity.customError) return;
    let message = 'Please check this value.';
    if (field.validity.valueMissing) {
      message = field.type === 'checkbox' ? 'Confirm the season rollover before continuing.'
        : field.tagName === 'SELECT' ? 'Select an option to continue.' : 'Complete this field to continue.';
    } else if (field.validity.badInput || field.validity.stepMismatch) {
      message = field.type === 'number' ? 'Enter a whole number.' : 'Enter a valid date.';
    } else if (field.validity.rangeUnderflow) {
      message = `Enter a value of at least ${field.min}.`;
    } else if (field.validity.rangeOverflow) {
      message = field.type === 'date' ? `Choose a date on or before ${field.max}.` : `Enter a value no greater than ${field.max}.`;
    }
    field.setCustomValidity(message);
  }, true);

  $('match-dialog').addEventListener('cancel', (event) => {
    if (model.busy) event.preventDefault();
  });
  $('match-dialog').addEventListener('close', () => {
    document.body.classList.remove('modal-open');
    model.recordFixtureId = null;
    if (model.dialogTrigger?.isConnected) model.dialogTrigger.focus({ preventScroll: true });
    model.dialogTrigger = null;
  });
  $('password-toggle').addEventListener('click', () => setPasswordVisible($('login-password').type === 'password'));
  $('menu-toggle').addEventListener('click', () => setMenu(!$('sidebar').classList.contains('is-open')));
  $('menu-close').addEventListener('click', () => { setMenu(false); $('menu-toggle').focus(); });
  $('menu-backdrop').addEventListener('click', () => { setMenu(false); $('menu-toggle').focus(); });
  mobileQuery.addEventListener('change', updateSidebarAccess);
  document.addEventListener('keydown', (event) => {
    if (!mobileQuery.matches || !$('sidebar').classList.contains('is-open')) return;
    if (event.key === 'Escape') {
      setMenu(false);
      $('menu-toggle').focus();
    } else if (event.key === 'Tab') {
      const focusable = [...$('sidebar').querySelectorAll('a, button:not(:disabled)')];
      const first = focusable[0];
      const last = focusable[focusable.length - 1];
      if (event.shiftKey && document.activeElement === first) {
        event.preventDefault();
        last.focus();
      } else if (!event.shiftKey && document.activeElement === last) {
        event.preventDefault();
        first.focus();
      }
    }
  });
  const onLocationChange = () => {
    const next = normalizedView(window.location.hash.slice(1));
    if (model.session?.user && next !== model.view && !model.busy) navigate(next, false);
  };
  window.addEventListener('popstate', onLocationChange);
  window.addEventListener('hashchange', onLocationChange);
  updateSidebarAccess();
  void bootstrap();
})();
