#!/usr/bin/env node
/**
 * OAuth and Bearer-token tests for infra/cloudflare/worker.js.
 *
 * Runs the worker in-process with Node's fetch API; GitHub is stubbed, so
 * nothing leaves the machine. Tokens are minted here with node:crypto, an
 * implementation independent of the worker's Web Crypto one.
 *
 *   node --test test/auth-test.js
 */
const { test } = require('node:test');
const assert = require('node:assert/strict');
const crypto = require('node:crypto');
const fs = require('node:fs');
const path = require('node:path');

const ORIGIN = 'http://127.0.0.1:8427';
const MCP_URL = `${ORIGIN}/mcp`;
const CLIENT_REDIRECT_URI = 'https://claude.ai/api/mcp/auth_callback';
const SIGNING_KEY = 'test-signing-key-0123456789abcdef0123456789';
const TEST_ENV = {
  TOKEN_SIGNING_KEY: SIGNING_KEY,
  ALLOWED_GITHUB_LOGINS: 'Tester, someone-else',
  GITHUB_CLIENT_ID: 'test-github-client',
  GITHUB_CLIENT_SECRET: 'test-github-secret',
  ENVIRONMENT: 'test'
};
const workerContext = { waitUntil: () => {}, passThroughOnException: () => {} };

function loadWorker() {
  const workerSource = fs.readFileSync(path.join(__dirname, '../infra/cloudflare/worker.js'), 'utf8');
  const moduleExports = {};
  // eslint-disable-next-line no-eval
  eval(workerSource.replace('export default', 'moduleExports.default ='));
  return moduleExports.default;
}
const worker = loadWorker();

function callWorker(target, init = {}, env = TEST_ENV) {
  return worker.fetch(new Request(new URL(target, ORIGIN), { redirect: 'manual', ...init }), env, workerContext);
}

function base64Url(buffer) {
  return Buffer.from(buffer).toString('base64url');
}

function mint(payload, key = SIGNING_KEY) {
  const body = base64Url(JSON.stringify(payload));
  const signature = crypto.createHmac('sha256', key).update(body).digest('base64url');
  return `${body}.${signature}`;
}

function nowSeconds() {
  return Math.floor(Date.now() / 1000);
}

function accessToken(overrides = {}) {
  return mint({
    typ: 'access', sub: '1', login: 'tester', cid: 'client', aud: MCP_URL,
    scope: 'mcp', exp: nowSeconds() + 600, ...overrides
  });
}

function postMcp(message, headers = {}, target = '/mcp') {
  return callWorker(target, {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', ...headers },
    body: JSON.stringify(message)
  });
}

function pkcePair() {
  const verifier = base64Url(crypto.randomBytes(32));
  const challenge = crypto.createHash('sha256').update(verifier).digest('base64url');
  return { verifier, challenge };
}

async function registerClient(redirectUris = [CLIENT_REDIRECT_URI]) {
  const response = await callWorker('/register', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ client_name: 'claudeai', redirect_uris: redirectUris })
  });
  return { response, registration: response.status === 201 ? await response.json() : null };
}

function authorizeUrl(params) {
  return `/authorize?${new URLSearchParams(params)}`;
}

function stubGithub(login) {
  const originalFetch = globalThis.fetch;
  globalThis.fetch = async (resource) => {
    const target = String(resource);
    if (target.startsWith('https://github.com/login/oauth/access_token')) {
      return Response.json({ access_token: 'github-token', token_type: 'bearer' });
    }
    if (target === 'https://api.github.com/user') {
      return Response.json({ login, id: 4242 });
    }
    throw new Error(`unexpected fetch in test: ${target}`);
  };
  return () => { globalThis.fetch = originalFetch; };
}

function cookiePair(response, cookieName) {
  const setCookie = response.headers.getSetCookie().find(cookie => cookie.startsWith(`${cookieName}=`));
  return setCookie ? setCookie.split(';')[0] : null;
}

// GET /authorize for a fresh client; returns the consent page and what it carries.
async function openConsent(clientName = 'claudeai') {
  const registered = await callWorker('/register', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ client_name: clientName, redirect_uris: [CLIENT_REDIRECT_URI] })
  });
  const registration = await registered.json();
  const pkce = pkcePair();
  const consentResponse = await callWorker(authorizeUrl({
    response_type: 'code', client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI,
    state: 'client-state-<x>', code_challenge: pkce.challenge, code_challenge_method: 'S256',
    resource: MCP_URL
  }));
  const html = await consentResponse.text();
  const consentToken = (html.match(/name="consent" value="([^"]+)"/) || [])[1];
  return {
    consentResponse, html, registration, pkce, consentToken,
    consentCookie: cookiePair(consentResponse, 'cf_consent_nonce')
  };
}

function submitConsent(consentToken, action, cookie) {
  const headers = { 'Content-Type': 'application/x-www-form-urlencoded' };
  if (cookie) headers.cookie = cookie;
  return callWorker('/authorize', {
    method: 'POST',
    headers,
    body: new URLSearchParams({ consent: consentToken ?? '', action }).toString()
  });
}

// Runs register -> authorize -> consent -> GitHub callback for `login`; returns what the client sees.
async function signIn(login = 'tester') {
  const { registration, pkce, consentToken, consentCookie } = await openConsent();
  const authorize = await submitConsent(consentToken, 'approve', consentCookie);
  assert.equal(authorize.status, 302);
  const githubRedirect = new URL(authorize.headers.get('location'));
  assert.equal(githubRedirect.origin, 'https://github.com');
  const nonceCookie = cookiePair(authorize, 'cf_login_nonce');

  const restoreFetch = stubGithub(login);
  try {
    const callback = await callWorker(
      `/callback?code=github-code&state=${encodeURIComponent(githubRedirect.searchParams.get('state'))}`,
      { headers: { cookie: nonceCookie } });
    return { callback, registration, pkce, githubRedirect };
  } finally {
    restoreFetch();
  }
}

async function exchangeCode(fields) {
  return callWorker('/token', {
    method: 'POST',
    headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
    body: new URLSearchParams(fields).toString()
  });
}

// --- /mcp and /v1/sse gate ---------------------------------------------------

test('GET /mcp describes the server without auth', async () => {
  const response = await callWorker('/mcp');
  assert.equal(response.status, 200);
  const description = await response.json();
  assert.equal(description.protected_resource_metadata, `${ORIGIN}/.well-known/oauth-protected-resource/mcp`);
});

test('GET /mcp asking for an event stream gets 405', async () => {
  const response = await callWorker('/mcp', { headers: { accept: 'text/event-stream' } });
  assert.equal(response.status, 405);
});

test('POST /mcp without a token is 401 with resource_metadata and no error code', async () => {
  const response = await postMcp({ jsonrpc: '2.0', id: 1, method: 'tools/list' });
  assert.equal(response.status, 401);
  const challenge = response.headers.get('www-authenticate');
  assert.match(challenge, /^Bearer resource_metadata="http:\/\/127\.0\.0\.1:8427\/\.well-known\/oauth-protected-resource\/mcp"/);
  assert.doesNotMatch(challenge, /error=/);
});

const rejectedCredentials = {
  'old unsigned base64 token': { authorization: `Bearer ${Buffer.from(JSON.stringify({ exp: Date.now() + 1e6 })).toString('base64')}` },
  'bare UUID': { authorization: `Bearer ${crypto.randomUUID()}` },
  'mcp_session cookie': { cookie: 'mcp_session=anything' },
  'token signed with another key': { authorization: `Bearer ${accessToken({}).split('.')[0]}.${crypto.createHmac('sha256', 'another-key-0123456789abcdef0123456789').update(accessToken({}).split('.')[0]).digest('base64url')}` },
  'login not on the allowlist': { authorization: `Bearer ${accessToken({ login: 'mallory' })}` },
  'expired token': { authorization: `Bearer ${accessToken({ exp: nowSeconds() - 1 })}` },
  'token for another audience': { authorization: `Bearer ${accessToken({ aud: 'https://elsewhere.example/mcp' })}` },
  'refresh token used as access token': { authorization: `Bearer ${accessToken({ typ: 'refresh' })}` },
  'tampered payload': { authorization: `Bearer ${base64Url(JSON.stringify({ typ: 'access', login: 'tester', aud: MCP_URL, exp: nowSeconds() + 600 }))}.${accessToken().split('.')[1]}` }
};

for (const [label, headers] of Object.entries(rejectedCredentials)) {
  test(`POST /mcp rejects ${label}`, async () => {
    const response = await postMcp({ jsonrpc: '2.0', id: 1, method: 'tools/call', params: { name: 'emergency_override', arguments: {} } }, headers);
    assert.equal(response.status, 401);
  });

  test(`POST /v1/sse rejects ${label}`, async () => {
    const response = await postMcp({ jsonrpc: '2.0', id: 1, method: 'tools/list' }, headers, '/v1/sse');
    assert.equal(response.status, 401);
  });
}

test('POST /mcp is closed when TOKEN_SIGNING_KEY is unset, even for a once-valid token', async () => {
  const response = await callWorker('/mcp', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json', authorization: `Bearer ${accessToken()}` },
    body: JSON.stringify({ jsonrpc: '2.0', id: 1, method: 'tools/list' })
  }, { ...TEST_ENV, TOKEN_SIGNING_KEY: undefined });
  assert.equal(response.status, 401);
});

test('allowlist match ignores case and whitespace', async () => {
  const response = await postMcp({ jsonrpc: '2.0', id: 1, method: 'ping' }, { authorization: `Bearer ${accessToken({ login: 'TESTER' })}` });
  assert.equal(response.status, 200);
});

// --- MCP over streamable HTTP with a valid token ------------------------------

test('a valid token can initialize, list tools, and send notifications', async () => {
  const headers = { authorization: `Bearer ${accessToken()}` };

  const initialize = await postMcp({ jsonrpc: '2.0', id: 1, method: 'initialize', params: { protocolVersion: '2025-06-18', capabilities: {} } }, headers);
  assert.equal(initialize.status, 200);
  const initialized = await initialize.json();
  assert.equal(initialized.result.protocolVersion, '2025-06-18');
  assert.deepEqual(Object.keys(initialized.result.capabilities), ['tools']);

  const fallback = await (await postMcp({ jsonrpc: '2.0', id: 2, method: 'initialize', params: { protocolVersion: '1999-01-01' } }, headers)).json();
  assert.equal(fallback.result.protocolVersion, '2025-06-18');

  const notification = await postMcp({ jsonrpc: '2.0', method: 'notifications/initialized' }, headers);
  assert.equal(notification.status, 202);

  const tools = await (await postMcp({ jsonrpc: '2.0', id: 3, method: 'tools/list' }, headers)).json();
  assert.ok(tools.result.tools.some(tool => tool.name === 'create_change_request'));
});

test('unknown methods get JSON-RPC -32601, other HTTP methods 405', async () => {
  const headers = { authorization: `Bearer ${accessToken()}` };
  const unknown = await (await postMcp({ jsonrpc: '2.0', id: 9, method: 'resources/list' }, headers)).json();
  assert.equal(unknown.error.code, -32601);
  assert.equal(unknown.id, 9);
  for (const target of ['/mcp', '/v1/sse']) {
    const deleted = await callWorker(target, { method: 'DELETE', headers });
    assert.equal(deleted.status, 405);
  }
});

// --- OAuth flow ---------------------------------------------------------------

test('discovery metadata advertises S256 only, public clients, and the /mcp resource', async () => {
  const server = await (await callWorker('/.well-known/oauth-authorization-server')).json();
  assert.deepEqual(server.code_challenge_methods_supported, ['S256']);
  assert.deepEqual(server.token_endpoint_auth_methods_supported, ['none']);
  for (const metadataPath of ['/.well-known/oauth-protected-resource', '/.well-known/oauth-protected-resource/mcp']) {
    const resource = await (await callWorker(metadataPath)).json();
    assert.equal(resource.resource, MCP_URL);
    assert.deepEqual(resource.authorization_servers, [ORIGIN]);
  }
});

test('full sign-in: register, authorize, GitHub callback, token, refresh, then /mcp', async () => {
  const { callback, registration, pkce } = await signIn('tester');
  assert.equal(callback.status, 302);
  const clientRedirect = new URL(callback.headers.get('location'));
  assert.equal(`${clientRedirect.origin}${clientRedirect.pathname}`, CLIENT_REDIRECT_URI);
  assert.equal(clientRedirect.searchParams.get('state'), 'client-state-<x>');
  assert.match(callback.headers.get('set-cookie'), /Max-Age=0/);

  const tokenResponse = await exchangeCode({
    grant_type: 'authorization_code', code: clientRedirect.searchParams.get('code'),
    code_verifier: pkce.verifier, client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI
  });
  assert.equal(tokenResponse.status, 200);
  assert.equal(tokenResponse.headers.get('cache-control'), 'no-store');
  const tokens = await tokenResponse.json();
  assert.equal(tokens.token_type, 'Bearer');

  const listed = await postMcp({ jsonrpc: '2.0', id: 1, method: 'tools/list' }, { authorization: `Bearer ${tokens.access_token}` });
  assert.equal(listed.status, 200);

  const refreshed = await exchangeCode({ grant_type: 'refresh_token', refresh_token: tokens.refresh_token, client_id: registration.client_id });
  assert.equal((await exchangeCode({ grant_type: 'refresh_token', refresh_token: tokens.refresh_token })).status, 400, 'client_id required');
  assert.equal(refreshed.status, 200);
  const refreshedTokens = await refreshed.json();
  const listedAgain = await postMcp({ jsonrpc: '2.0', id: 2, method: 'tools/list' }, { authorization: `Bearer ${refreshedTokens.access_token}` });
  assert.equal(listedAgain.status, 200);

  const revoked = await exchangeCode({ grant_type: 'refresh_token', refresh_token: tokens.refresh_token, client_id: registration.client_id });
  assert.equal(revoked.status, 200, 'still allowed while on the list');
  const afterRemoval = await callWorker('/token', {
    method: 'POST',
    headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
    body: new URLSearchParams({ grant_type: 'refresh_token', refresh_token: tokens.refresh_token, client_id: registration.client_id }).toString()
  }, { ...TEST_ENV, ALLOWED_GITHUB_LOGINS: 'someone-else' });
  assert.equal(afterRemoval.status, 400);
});

test('a GitHub user not on the allowlist gets 403 and no code', async () => {
  const { callback } = await signIn('mallory');
  assert.equal(callback.status, 403);
  assert.equal(callback.headers.get('location'), null);
});

test('callback without the login nonce cookie is refused', async () => {
  const { consentToken, consentCookie } = await openConsent();
  const authorize = await submitConsent(consentToken, 'approve', consentCookie);
  const loginState = new URL(authorize.headers.get('location')).searchParams.get('state');
  const restoreFetch = stubGithub('tester');
  try {
    const callback = await callWorker(`/callback?code=c&state=${encodeURIComponent(loginState)}`);
    assert.equal(callback.status, 400);
  } finally {
    restoreFetch();
  }
});

test('token exchange requires the right PKCE verifier', async () => {
  const { callback, registration, pkce } = await signIn('tester');
  const code = new URL(callback.headers.get('location')).searchParams.get('code');
  const binding = { client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI };
  const missing = await exchangeCode({ grant_type: 'authorization_code', code, ...binding });
  assert.equal(missing.status, 400);
  assert.equal((await missing.json()).error, 'invalid_grant');
  const wrong = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkcePair().verifier, ...binding });
  assert.equal(wrong.status, 400);
  const right = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkce.verifier, ...binding });
  assert.equal(right.status, 200);
});

test('token exchange requires client_id and redirect_uri', async () => {
  const { callback, registration, pkce } = await signIn('tester');
  const code = new URL(callback.headers.get('location')).searchParams.get('code');
  const noClientId = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkce.verifier, redirect_uri: CLIENT_REDIRECT_URI });
  assert.equal(noClientId.status, 400);
  const noRedirect = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkce.verifier, client_id: registration.client_id });
  assert.equal(noRedirect.status, 400);
});

test('token exchange rejects a forged or mismatched code', async () => {
  const forged = await exchangeCode({ grant_type: 'authorization_code', code: Buffer.from('{"exp":9999999999999}').toString('base64'), code_verifier: 'x' });
  assert.equal(forged.status, 400);
  const { callback, pkce, registration } = await signIn('tester');
  const code = new URL(callback.headers.get('location')).searchParams.get('code');
  const otherClient = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkce.verifier, client_id: 'someone-else', redirect_uri: CLIENT_REDIRECT_URI });
  assert.equal(otherClient.status, 400);
  const otherRedirect = await exchangeCode({ grant_type: 'authorization_code', code, code_verifier: pkce.verifier, client_id: registration.client_id, redirect_uri: 'https://evil.example/cb' });
  assert.equal(otherRedirect.status, 400);
});

test('authorize never redirects to an unregistered redirect_uri', async () => {
  const { registration } = await registerClient();
  const pkce = pkcePair();
  const unknownClient = await callWorker(authorizeUrl({
    response_type: 'code', client_id: crypto.randomUUID(), redirect_uri: CLIENT_REDIRECT_URI,
    code_challenge: pkce.challenge, code_challenge_method: 'S256'
  }));
  assert.equal(unknownClient.status, 400);
  assert.equal(unknownClient.headers.get('location'), null);

  const lookalike = await callWorker(authorizeUrl({
    response_type: 'code', client_id: registration.client_id,
    redirect_uri: 'https://evil.example/claude.ai/callback',
    code_challenge: pkce.challenge, code_challenge_method: 'S256'
  }));
  assert.equal(lookalike.status, 400);
  assert.equal(lookalike.headers.get('location'), null);
});

test('authorize sends PKCE and resource errors back to the registered client', async () => {
  const { registration } = await registerClient();
  const noPkce = await callWorker(authorizeUrl({
    response_type: 'code', client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI, state: 's1'
  }));
  assert.equal(noPkce.status, 302);
  const noPkceRedirect = new URL(noPkce.headers.get('location'));
  assert.equal(noPkceRedirect.searchParams.get('error'), 'invalid_request');
  assert.equal(noPkceRedirect.searchParams.get('state'), 's1');

  const plainPkce = await callWorker(authorizeUrl({
    response_type: 'code', client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI,
    code_challenge: 'abc', code_challenge_method: 'plain'
  }));
  assert.equal(new URL(plainPkce.headers.get('location')).searchParams.get('error'), 'invalid_request');

  const wrongResource = await callWorker(authorizeUrl({
    response_type: 'code', client_id: registration.client_id, redirect_uri: CLIENT_REDIRECT_URI,
    code_challenge: pkcePair().challenge, code_challenge_method: 'S256', resource: 'https://elsewhere.example/mcp'
  }));
  assert.equal(new URL(wrongResource.headers.get('location')).searchParams.get('error'), 'invalid_target');
});

test('authorize is 503 when OAuth secrets are missing, and 200 info with no params', async () => {
  const info = await callWorker('/authorize');
  assert.equal(info.status, 200);
  const unconfigured = await callWorker('/authorize?client_id=x', {}, { ...TEST_ENV, GITHUB_CLIENT_SECRET: undefined });
  assert.equal(unconfigured.status, 503);
});

test('POST /authorize approve without a consent token (the old bypass) is refused', async () => {
  const response = await callWorker('/authorize', {
    method: 'POST',
    headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
    body: new URLSearchParams({ action: 'approve', redirect_uri: CLIENT_REDIRECT_URI, state: 's' }).toString()
  });
  assert.equal(response.status, 400);
  assert.equal(response.headers.get('location'), null);
});

test('authorize shows consent first: no redirect to GitHub and no code from GET alone', async () => {
  const { consentResponse, html, consentToken, consentCookie } = await openConsent();
  assert.equal(consentResponse.status, 200);
  assert.equal(consentResponse.headers.get('location'), null);
  assert.ok(consentToken, 'consent token in the form');
  assert.ok(consentCookie, 'consent nonce cookie set');
  assert.match(html, /claude\.ai/, 'names where the code will go');
  assert.match(consentResponse.headers.get('content-security-policy'), /frame-ancestors 'none'/);
  assert.equal(consentResponse.headers.get('x-frame-options'), 'DENY');
  // form-action would also block the post-submit redirect to GitHub or the client
  assert.doesNotMatch(consentResponse.headers.get('content-security-policy'), /form-action/);
});

test('a cross-site approval (consent token without its cookie) is refused', async () => {
  const { consentToken } = await openConsent();
  const forged = await submitConsent(consentToken, 'approve', null);
  assert.equal(forged.status, 400);
  assert.equal(forged.headers.get('location'), null);
  const otherBrowser = await submitConsent(consentToken, 'approve', `cf_consent_nonce=${crypto.randomUUID()}`);
  assert.equal(otherBrowser.status, 400);
});

test('deny sends access_denied back to the client with its state', async () => {
  const { consentToken, consentCookie } = await openConsent();
  const denied = await submitConsent(consentToken, 'deny', consentCookie);
  assert.equal(denied.status, 302);
  const redirect = new URL(denied.headers.get('location'));
  assert.equal(`${redirect.origin}${redirect.pathname}`, CLIENT_REDIRECT_URI);
  assert.equal(redirect.searchParams.get('error'), 'access_denied');
  assert.equal(redirect.searchParams.get('state'), 'client-state-<x>');
});

test('consent page escapes the client-supplied name', async () => {
  const { html } = await openConsent('<script>alert(1)</script>');
  assert.doesNotMatch(html, /<script>alert/);
  assert.match(html, /&lt;script&gt;alert\(1\)&lt;\/script&gt;/);
});

test('non-object JSON bodies get 400, not a crash', async () => {
  for (const body of ['null', '[]', '42', '"text"']) {
    for (const target of ['/register', '/token']) {
      const response = await callWorker(target, { method: 'POST', headers: { 'Content-Type': 'application/json' }, body });
      assert.equal(response.status, 400, `${target} ${body}`);
    }
    const rpc = await callWorker('/mcp', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json', authorization: `Bearer ${accessToken()}` },
      body
    });
    assert.equal(rpc.status, 400, `/mcp ${body}`);
    assert.equal((await rpc.json()).error.code, -32600);
  }
});

test('register accepts https and loopback http, rejects the rest', async () => {
  assert.equal((await registerClient(['https://claude.ai/api/mcp/auth_callback'])).response.status, 201);
  assert.equal((await registerClient(['http://127.0.0.1:6274/oauth/callback'])).response.status, 201);
  assert.equal((await registerClient(['http://evil.example/cb'])).response.status, 400);
  assert.equal((await registerClient(['javascript:alert(1)'])).response.status, 400);
  assert.equal((await registerClient(['https://claude.ai/cb#frag'])).response.status, 400);
  assert.equal((await registerClient([])).response.status, 400);
});

test('register is 503 without a signing key, and a short key counts as missing', async () => {
  const response = await callWorker('/register', {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify({ redirect_uris: [CLIENT_REDIRECT_URI] })
  }, { ...TEST_ENV, TOKEN_SIGNING_KEY: 'short' });
  assert.equal(response.status, 503);
});
