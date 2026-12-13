/**
 * ChangeFlow MCP Server - Complete OAuth + MCP in ONE FILE
 * No imports, no build system, everything inline
 */

// Inline HTML for landing page (as function to use SERVER_VERSION)
const getLandingHTML = (hostname) => {
  // Check if this is the root domain request
  const isRootDomain = hostname === 'www.changeflow.us' || hostname === 'changeflow.us';

  if (isRootDomain) {
    // Enhanced landing page for root domain
    return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<title>ChangeFlow - ITIL 4 Change Management MCP Server</title>
<link rel="icon" type="image/x-icon" href="/favicon.ico">
<meta name="description" content="ChangeFlow MCP Server for ITIL 4 Change Management integration with Claude.ai">
<meta property="og:title" content="ChangeFlow MCP Server">
<meta property="og:description" content="ITIL 4 Change Management tools for Claude.ai">
<meta property="og:url" content="https://changeflow.us">
<style>
body{font-family:system-ui,-apple-system,sans-serif;background:linear-gradient(135deg,#667eea 0%,#764ba2 100%);color:white;margin:0;padding:0;display:flex;align-items:center;justify-content:center;min-height:100vh}
.container{text-align:center;padding:2rem;background:rgba(255,255,255,0.1);border-radius:1rem;backdrop-filter:blur(10px);max-width:600px;margin:1rem}
h1{margin:0 0 1rem 0;font-size:2.5rem}
.logo{font-size:4rem;margin-bottom:1rem}
p{margin:1rem 0;font-size:1.1rem;line-height:1.6}
a{color:#60a5fa;text-decoration:none;font-weight:bold}
a:hover{text-decoration:underline}
.features{background:rgba(0,0,0,0.2);padding:1.5rem;border-radius:0.5rem;margin:2rem 0}
.features h2{margin-top:0;color:#93c5fd}
.features ul{text-align:left;margin:0 auto;max-width:400px;list-style:none;padding:0}
.features li{padding:0.5rem 0;position:relative;padding-left:1.5rem}
.features li:before{content:"✓";position:absolute;left:0;color:#34d399;font-weight:bold}
.cta{margin-top:2rem;padding:1rem;background:rgba(59,130,246,0.2);border-radius:0.5rem}
.version{font-size:0.9rem;opacity:0.8;margin-top:2rem}
.gh-link{position:fixed;top:1rem;right:1rem;opacity:0.7;transition:opacity 0.3s}
.gh-link:hover{opacity:1}
</style>
</head>
<body>
<a href="https://github.com/dsp-dr/guile-changeflow" class="gh-link">
<svg width="32" height="32" viewBox="0 0 24 24" fill="white"><path d="M12 0c-6.626 0-12 5.373-12 12 0 5.302 3.438 9.8 8.207 11.387.599.111.793-.261.793-.577v-2.234c-3.338.726-4.033-1.416-4.033-1.416-.546-1.387-1.333-1.756-1.333-1.756-1.089-.745.083-.729.083-.729 1.205.084 1.839 1.237 1.839 1.237 1.07 1.834 2.807 1.304 3.492.997.107-.775.418-1.305.762-1.604-2.665-.305-5.467-1.334-5.467-5.931 0-1.311.469-2.381 1.236-3.221-.124-.303-.535-1.524.117-3.176 0 0 1.008-.322 3.301 1.23.957-.266 1.983-.399 3.003-.404 1.02.005 2.047.138 3.006.404 2.291-1.552 3.297-1.23 3.297-1.23.653 1.653.242 2.874.118 3.176.77.84 1.235 1.911 1.235 3.221 0 4.609-2.807 5.624-5.479 5.921.43.372.823 1.102.823 2.222v3.293c0 .319.192.694.801.576 4.765-1.589 8.199-6.086 8.199-11.386 0-6.627-5.373-12-12-12z"/></svg>
</a>
<div class="container">
  <div class="logo">🔄</div>
  <h1>ChangeFlow</h1>
  <p><strong>ITIL 4 Change Management MCP Server</strong></p>
  <p>Enterprise-grade change management capabilities for Claude.ai through the Model Context Protocol.</p>

  <div class="features">
    <h2>Features</h2>
    <ul>
      <li>Create and manage change requests</li>
      <li>Risk assessment and analysis</li>
      <li>Freeze period management</li>
      <li>CAB approval workflows</li>
      <li>Emergency change handling</li>
      <li>Audit trail and compliance</li>
    </ul>
  </div>

  <div class="cta">
    <p><strong>Connect with Claude.ai:</strong></p>
    <p><code style="background:rgba(0,0,0,0.3);padding:0.25rem 0.5rem;border-radius:0.25rem;display:inline-block">https://mcp.changeflow.us/mcp</code></p>
    <p style="margin-top:1rem">
      <a href="https://mcp.changeflow.us" style="background:rgba(255,255,255,0.2);padding:0.75rem 1.5rem;border-radius:0.5rem;display:inline-block">Visit MCP Server →</a>
    </p>
  </div>

  <p class="version">Version ${SERVER_VERSION} • OAuth 2.1 + streamable HTTP</p>
</div>
</body>
</html>`;
  }

  // Default landing page for MCP subdomain
  return `<!DOCTYPE html>
<html>
<head>
<meta charset="UTF-8">
<title>ChangeFlow MCP</title>
<link rel="icon" type="image/x-icon" href="/favicon.ico">
<style>body{font-family:system-ui;background:#0f172a;color:#e2e8f0;margin:0;padding:2rem;text-align:center}h1{color:#3b82f6}a{color:#3b82f6;text-decoration:none;padding:1rem 2rem;background:#1e293b;display:inline-block;margin:1rem;border-radius:0.5rem}a:hover{background:#334155}.version{color:#64748b;font-size:0.9rem}.gh-link{position:absolute;top:1rem;right:1rem;color:#64748b;text-decoration:none}.gh-link:hover{color:#94a3b8}</style>
</head>
<body>
<a href="https://github.com/dsp-dr/guile-changeflow" class="gh-link">
<svg width="24" height="24" viewBox="0 0 24 24" fill="currentColor"><path d="M12 0c-6.626 0-12 5.373-12 12 0 5.302 3.438 9.8 8.207 11.387.599.111.793-.261.793-.577v-2.234c-3.338.726-4.033-1.416-4.033-1.416-.546-1.387-1.333-1.756-1.333-1.756-1.089-.745.083-.729.083-.729 1.205.084 1.839 1.237 1.839 1.237 1.07 1.834 2.807 1.304 3.492.997.107-.775.418-1.305.762-1.604-2.665-.305-5.467-1.334-5.467-5.931 0-1.311.469-2.381 1.236-3.221-.124-.303-.535-1.524.117-3.176 0 0 1.008-.322 3.301 1.23.957-.266 1.983-.399 3.003-.404 1.02.005 2.047.138 3.006.404 2.291-1.552 3.297-1.23 3.297-1.23.653 1.653.242 2.874.118 3.176.77.84 1.235 1.911 1.235 3.221 0 4.609-2.807 5.624-5.479 5.921.43.372.823 1.102.823 2.222v3.293c0 .319.192.694.801.576 4.765-1.589 8.199-6.086 8.199-11.386 0-6.627-5.373-12-12-12z"/></svg>
</a>
<h1>🔄 ChangeFlow MCP Server</h1>
<p>ITIL 4 Change Management for AI</p>
<p class="version"><span data-version="${SERVER_VERSION}" id="semver">${SERVER_VERSION}</span> - OAuth 2.1 + streamable HTTP</p>
<p>Add as a custom connector in Claude: <code>https://${hostname}/mcp</code></p>
</body>
</html>`;
};

// Server Configuration
const SERVER_VERSION = '1.7.0';

// Inline ITIL Service Class
class ITILService {
  constructor(kv) {
    this.kv = kv;
    this.FREEZE_PERIODS = [
      { name: 'Black Friday', start: '2025-11-25', end: '2025-12-02' },
      { name: 'Year End', start: '2025-12-20', end: '2026-01-05' },
      { name: 'Quarterly Close', pattern: 'lastWeekOfQuarter' }
    ];
  }

  async createChangeRequest(data) {
    const changeId = `CHG-${Date.now()}-${Math.random().toString(36).substr(2, 9)}`;
    const change = {
      id: changeId,
      title: data.title,
      description: data.description,
      environment: data.environment,
      changeType: data.changeType || 'normal',
      state: 'new',
      priority: data.priority || 3,
      createdAt: new Date().toISOString(),
      updatedAt: new Date().toISOString()
    };

    if (this.kv) {
      await this.kv.put(changeId, JSON.stringify(change));
    }
    return change;
  }

  async assessRisk(changeId) {
    const change = await this.getChange(changeId);
    if (!change) throw new Error('Change not found');

    const factors = {
      environment: { production: 3, staging: 2, development: 1 },
      changeType: { emergency: 4, normal: 2, standard: 1 }
    };

    let riskScore = 0;
    riskScore += factors.environment[change.environment] || 2;
    riskScore += factors.changeType[change.changeType] || 2;

    let riskLevel;
    if (riskScore <= 3) riskLevel = 'LOW';
    else if (riskScore <= 5) riskLevel = 'MEDIUM';
    else if (riskScore <= 7) riskLevel = 'HIGH';
    else riskLevel = 'CRITICAL';

    return { score: riskScore, level: riskLevel, assessedAt: new Date().toISOString() };
  }

  checkFreezePeriod(date) {
    const checkDate = new Date(date);
    for (const freeze of this.FREEZE_PERIODS) {
      if (freeze.pattern === 'lastWeekOfQuarter') {
        const month = checkDate.getMonth();
        const day = checkDate.getDate();
        if ([2, 5, 8, 11].includes(month)) {
          const lastDay = new Date(checkDate.getFullYear(), month + 1, 0).getDate();
          if (day > lastDay - 7) {
            return { inFreeze: true, period: freeze.name, reason: 'Quarterly close freeze period' };
          }
        }
      } else if (freeze.start && freeze.end) {
        const start = new Date(freeze.start);
        const end = new Date(freeze.end);
        if (checkDate >= start && checkDate <= end) {
          return { inFreeze: true, period: freeze.name, reason: `${freeze.name} freeze period` };
        }
      }
    }
    return { inFreeze: false };
  }

  async getChange(changeId) {
    if (!this.kv) return null;
    const data = await this.kv.get(changeId);
    return data ? JSON.parse(data) : null;
  }

  async getActiveChanges() {
    // Simplified version - in production would use proper indexing
    return [];
  }
}

// OAuth URLs
const GITHUB_OAUTH_URL = 'https://github.com/login/oauth/authorize';
const GITHUB_TOKEN_URL = 'https://github.com/login/oauth/access_token';

// ITIL Change Management - Risk factors
const RISK_FACTORS = {
  production: 40,
  security: 30,
  payment: 20,
  emergency: 25,
  systemImpact: 10,
  baseScore: 10
};

// In-memory storage (use KV in production)
const changeRequests = new Map();
const auditTrail = [];

// Freeze periods
const freezePeriods = [
  { start: '2025-12-20', end: '2026-01-05', name: 'Holiday Season Freeze', type: 'full' },
  { start: '2025-11-01', end: '2025-12-02', name: 'Pre-Cyber Monday Freeze', type: 'partial' },
  { start: '2025-11-24', end: '2025-12-02', name: 'Black Friday/Cyber Monday', type: 'full' },
  { start: '2025-11-25', end: '2025-11-30', name: 'Thanksgiving Weekend', type: 'full' },
  { start: '2025-07-03', end: '2025-07-06', name: 'Independence Day Weekend', type: 'full' }
];

// CAB approval states
const cabStates = new Map([
  ['LOW', 'AUTO_APPROVED'],
  ['MEDIUM', 'PENDING_REVIEW'],
  ['HIGH', 'REQUIRES_CAB'],
  ['CRITICAL', 'EMERGENCY_CAB']
]);

// ---------------------------------------------------------------------------
// OAuth 2.1 for MCP, stateless.
//
// Every client ID, login state, authorization code and token is a JSON payload
// signed with HMAC-SHA256 under env.TOKEN_SIGNING_KEY; nothing is stored.
// Rotating that key revokes everything. Removing a login from
// ALLOWED_GITHUB_LOGINS revokes that user on their next request.
//
// Known limit of statelessness: an authorization code can be redeemed more
// than once inside its 5-minute life. PKCE (required) means only the client
// holding the code_verifier can redeem it.
// ---------------------------------------------------------------------------
const ACCESS_TOKEN_TTL_SECONDS = 3600;
const REFRESH_TOKEN_TTL_SECONDS = 30 * 24 * 3600;
const AUTH_CODE_TTL_SECONDS = 300;
const LOGIN_STATE_TTL_SECONDS = 600;
const CLIENT_ID_TTL_SECONDS = 5 * 365 * 24 * 3600;
const MIN_SIGNING_KEY_LENGTH = 32;
const LOGIN_NONCE_COOKIE = 'cf_login_nonce';
const CONSENT_NONCE_COOKIE = 'cf_consent_nonce';
const GITHUB_USER_URL = 'https://api.github.com/user';
const SUPPORTED_PROTOCOL_VERSIONS = ['2025-06-18', '2025-03-26', '2024-11-05'];

const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();
const signingKeyCache = new Map();

function nowSeconds() {
  return Math.floor(Date.now() / 1000);
}

function base64UrlEncode(bytes) {
  let binary = '';
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
}

function base64UrlDecode(text) {
  const padded = text.replace(/-/g, '+').replace(/_/g, '/') + '==='.slice((text.length + 3) % 4);
  return Uint8Array.from(atob(padded), character => character.charCodeAt(0));
}

function getSigningKey(env) {
  const secret = env.TOKEN_SIGNING_KEY;
  if (!secret || secret.length < MIN_SIGNING_KEY_LENGTH) return null;
  if (!signingKeyCache.has(secret)) {
    signingKeyCache.set(secret, crypto.subtle.importKey(
      'raw', textEncoder.encode(secret), { name: 'HMAC', hash: 'SHA-256' }, false, ['sign', 'verify']));
  }
  return signingKeyCache.get(secret);
}

async function signPayload(env, payload) {
  const key = await getSigningKey(env);
  const body = base64UrlEncode(textEncoder.encode(JSON.stringify(payload)));
  const signature = new Uint8Array(await crypto.subtle.sign('HMAC', key, textEncoder.encode(body)));
  return `${body}.${base64UrlEncode(signature)}`;
}

// The payload when signature, type and expiry all check out; otherwise null.
async function verifySigned(env, signed, expectedType) {
  if (typeof signed !== 'string') return null;
  const parts = signed.split('.');
  if (parts.length !== 2) return null;
  const keyPromise = getSigningKey(env);
  if (!keyPromise) return null;
  try {
    const key = await keyPromise;
    const valid = await crypto.subtle.verify(
      'HMAC', key, base64UrlDecode(parts[1]), textEncoder.encode(parts[0]));
    if (!valid) return null;
    const payload = JSON.parse(textDecoder.decode(base64UrlDecode(parts[0])));
    if (payload.typ !== expectedType) return null;
    if (typeof payload.exp !== 'number' || payload.exp <= nowSeconds()) return null;
    return payload;
  } catch (error) {
    return null;
  }
}

async function sha256Base64Url(text) {
  const digest = await crypto.subtle.digest('SHA-256', textEncoder.encode(text));
  return base64UrlEncode(new Uint8Array(digest));
}

function allowedGithubLogins(env) {
  return (env.ALLOWED_GITHUB_LOGINS || '')
    .split(',')
    .map(login => login.trim().toLowerCase())
    .filter(Boolean);
}

function isAllowedLogin(env, login) {
  return typeof login === 'string' && allowedGithubLogins(env).includes(login.toLowerCase());
}

function oauthConfigured(env) {
  return Boolean(getSigningKey(env) && env.GITHUB_CLIENT_ID && env.GITHUB_CLIENT_SECRET);
}

function isPlainObject(value) {
  return value !== null && typeof value === 'object' && !Array.isArray(value);
}

function escapeHtml(text) {
  return String(text ?? '').replace(/[&<>"']/g, character => ({
    '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'
  })[character]);
}

function htmlPage(title, message, status = 200) {
  const body = `<!DOCTYPE html>
<html><head><meta charset="UTF-8"><title>${escapeHtml(title)}</title>
<style>body{font-family:system-ui;background:#0f172a;color:#e2e8f0;max-width:600px;margin:0 auto;padding:2rem}h1{color:#3b82f6;font-size:1.4rem}code{color:#10b981}</style>
</head><body><h1>${escapeHtml(title)}</h1><p>${message}</p></body></html>`;
  return new Response(body, {
    status,
    headers: { 'Content-Type': 'text/html; charset=UTF-8', 'Cache-Control': 'no-store' }
  });
}

function jsonResponse(payload, status, extraHeaders = {}) {
  return new Response(JSON.stringify(payload), {
    status,
    headers: { 'Content-Type': 'application/json', 'Cache-Control': 'no-store', ...extraHeaders }
  });
}

function oauthError(error, description, status = 400, extraHeaders = {}) {
  return jsonResponse({ error, error_description: description }, status, extraHeaders);
}

function mcpResourceUrl(url) {
  return `${url.origin}/mcp`;
}

function protectedResourceMetadataUrl(url) {
  return `${url.origin}/.well-known/oauth-protected-resource/mcp`;
}

// Registered redirect URIs: https anywhere, or http on loopback only; no fragments.
function isAcceptableRedirectUri(candidate) {
  try {
    const parsed = new URL(candidate);
    if (parsed.hash) return false;
    if (parsed.protocol === 'https:') return true;
    return parsed.protocol === 'http:' && ['localhost', '127.0.0.1', '[::1]'].includes(parsed.hostname);
  } catch (error) {
    return false;
  }
}

function readCookie(request, cookieName) {
  const cookieHeader = request.headers.get('cookie') || '';
  for (const cookie of cookieHeader.split(';')) {
    const [name, ...valueParts] = cookie.trim().split('=');
    if (name === cookieName) return valueParts.join('=');
  }
  return null;
}

function redirectWithParams(target, params, cookies = []) {
  const location = new URL(target);
  for (const [name, value] of Object.entries(params)) {
    if (value !== undefined && value !== null && value !== '') location.searchParams.set(name, value);
  }
  const headers = new Headers({ 'Location': location.toString(), 'Cache-Control': 'no-store' });
  for (const cookie of cookies) headers.append('Set-Cookie', cookie);
  return new Response(null, { status: 302, headers });
}

function nonceCookie(cookieName, cookiePath, value, maxAgeSeconds) {
  return `${cookieName}=${value}; Path=${cookiePath}; HttpOnly; Secure; SameSite=Lax; Max-Age=${maxAgeSeconds}`;
}

// The consent page names the client and where the code will go. A signed
// consent token plus a same-site cookie means only this page's own form,
// submitted by the user in this browser, can approve.
function consentPage(registeredClient, redirectUri, consentToken, consentNonce) {
  const destination = new URL(redirectUri);
  const clientLabel = registeredClient.name ? escapeHtml(registeredClient.name) : 'An unnamed client';
  const body = `<!DOCTYPE html>
<html><head><meta charset="UTF-8"><title>Authorize ChangeFlow MCP</title>
<style>body{font-family:system-ui;background:#0f172a;color:#e2e8f0;max-width:600px;margin:0 auto;padding:2rem}h1{color:#3b82f6;font-size:1.4rem}.box{background:#1e293b;padding:1.25rem;border-radius:0.5rem;margin:1rem 0}.host{color:#fbbf24;font-weight:bold;font-size:1.1rem}code{color:#94a3b8;word-break:break-all}button{padding:0.75rem 2rem;border:none;border-radius:0.5rem;font-size:1rem;cursor:pointer;margin-right:1rem}.approve{background:#3b82f6;color:white}.deny{background:#475569;color:#e2e8f0}</style>
</head><body>
<h1>Authorize access to ChangeFlow MCP</h1>
<div class="box">
<p><strong>${clientLabel}</strong> (name supplied by the client, not verified) wants to use ChangeFlow as you, including tools that create and override change requests.</p>
<p>If you approve and sign in with GitHub, access will be sent to:</p>
<p class="host">${escapeHtml(destination.host)}</p>
<p><code>${escapeHtml(redirectUri)}</code></p>
<p>Only approve if you started this from that app just now.</p>
</div>
<form method="POST" action="/authorize">
<input type="hidden" name="consent" value="${escapeHtml(consentToken)}">
<button type="submit" name="action" value="approve" class="approve">Approve</button>
<button type="submit" name="action" value="deny" class="deny">Deny</button>
</form>
</body></html>`;
  const headers = new Headers({
    'Content-Type': 'text/html; charset=UTF-8',
    'Cache-Control': 'no-store',
    // No form-action: browsers apply it to the redirect after submit, which
    // goes to GitHub (approve) or the client (deny), and would block both.
    'Content-Security-Policy': "frame-ancestors 'none'",
    'X-Frame-Options': 'DENY'
  });
  headers.append('Set-Cookie', nonceCookie(CONSENT_NONCE_COOKIE, '/authorize', consentNonce, LOGIN_STATE_TTL_SECONDS));
  return new Response(body, { status: 200, headers });
}

// { token } for a valid access token whose user is still allowed; otherwise a 401 Response.
async function authenticateRequest(request, env, url, corsHeaders) {
  const authorization = request.headers.get('authorization') || '';
  const bearerMatch = authorization.match(/^Bearer\s+(\S+)$/i);
  const challengeParts = [`Bearer resource_metadata="${protectedResourceMetadataUrl(url)}"`];
  let description = 'Authentication required';

  if (bearerMatch) {
    const token = await verifySigned(env, bearerMatch[1], 'access');
    if (token && token.aud === mcpResourceUrl(url) && isAllowedLogin(env, token.login)) {
      return { token };
    }
    description = 'The access token is invalid, expired or revoked';
    challengeParts.push('error="invalid_token"', `error_description="${description}"`);
  }

  return {
    response: oauthError('invalid_token', description, 401, {
      'WWW-Authenticate': challengeParts.join(', '),
      ...corsHeaders
    })
  };
}

async function issueTokens(env, url, subject) {
  const issuedAt = nowSeconds();
  const accessToken = await signPayload(env, {
    typ: 'access', sub: subject.sub, login: subject.login, cid: subject.cid,
    aud: mcpResourceUrl(url), scope: 'mcp', iat: issuedAt, exp: issuedAt + ACCESS_TOKEN_TTL_SECONDS
  });
  const refreshToken = await signPayload(env, {
    typ: 'refresh', sub: subject.sub, login: subject.login, cid: subject.cid,
    iat: issuedAt, exp: issuedAt + REFRESH_TOKEN_TTL_SECONDS
  });
  return jsonResponse({
    access_token: accessToken,
    token_type: 'Bearer',
    expires_in: ACCESS_TOKEN_TTL_SECONDS,
    refresh_token: refreshToken,
    scope: 'mcp'
  }, 200);
}

// Main request handler
export default {
  async fetch(request, env, ctx) {
    const url = new URL(request.url);
    const path = url.pathname;

    // Add CORS headers for all responses
    const corsHeaders = {
      'Access-Control-Allow-Origin': 'https://claude.ai',
      'Access-Control-Allow-Methods': 'GET, POST, OPTIONS',
      'Access-Control-Allow-Headers': 'Content-Type, Authorization, anthropic-version'
    };

    // Handle OPTIONS for CORS preflight
    if (request.method === 'OPTIONS') {
      return new Response(null, { status: 204, headers: corsHeaders });
    }

    // Route handling
    switch (path) {
      case '/':
        // Landing page - enhanced for root domain
        return new Response(getLandingHTML(url.hostname), {
          headers: { 'Content-Type': 'text/html; charset=UTF-8', ...corsHeaders }
        });

      case '/health':
        // Health check endpoint
        return new Response(JSON.stringify({
          status: 'healthy',
          service: 'Guile ChangeFlow MCP Server',
          version: SERVER_VERSION,
          timestamp: new Date().toISOString(),
          environment: env.ENVIRONMENT || 'production',
          capabilities: ['mcp', 'change_management', 'risk_assessment', 'oauth']
        }), {
          headers: { 'Content-Type': 'application/json', ...corsHeaders }
        });

      case '/version':
        // Version endpoint - returns clean semver for automation
        return new Response(JSON.stringify({
          version: SERVER_VERSION,
          semver: SERVER_VERSION,
          major: parseInt(SERVER_VERSION.split('.')[0]),
          minor: parseInt(SERVER_VERSION.split('.')[1]),
          patch: parseInt(SERVER_VERSION.split('.')[2])
        }), {
          headers: { 'Content-Type': 'application/json', ...corsHeaders }
        });

      case '/authorize': {
        // OAuth authorization endpoint: validate the client, ask the user to
        // consent (GET), then on approval (POST) sign in with GitHub.
        if (request.method === 'POST') {
          if (!oauthConfigured(env)) {
            return htmlPage('OAuth not configured', 'This server is missing its OAuth configuration.', 503);
          }
          let consentForm;
          try {
            consentForm = await request.formData();
          } catch (error) {
            return htmlPage('Invalid request', 'Start again from Claude.', 400);
          }
          const consent = await verifySigned(env, consentForm.get('consent'), 'consent');
          if (!consent || readCookie(request, CONSENT_NONCE_COOKIE) !== consent.nonce) {
            return htmlPage('Consent expired', 'This approval is invalid or has expired. Start again from Claude.', 400);
          }
          const clearConsentCookie = nonceCookie(CONSENT_NONCE_COOKIE, '/authorize', '', 0);
          if (consentForm.get('action') !== 'approve') {
            return redirectWithParams(consent.ruri, {
              error: 'access_denied', error_description: 'The user denied access', state: consent.state
            }, [clearConsentCookie]);
          }

          const loginNonce = crypto.randomUUID();
          const loginState = await signPayload(env, {
            typ: 'login', cid: consent.cid, ruri: consent.ruri, state: consent.state,
            cc: consent.cc, nonce: loginNonce, exp: nowSeconds() + LOGIN_STATE_TTL_SECONDS
          });
          return redirectWithParams(GITHUB_OAUTH_URL, {
            client_id: env.GITHUB_CLIENT_ID,
            redirect_uri: `${url.origin}/callback`,
            state: loginState,
            allow_signup: 'false'
          }, [clearConsentCookie, nonceCookie(LOGIN_NONCE_COOKIE, '/callback', loginNonce, LOGIN_STATE_TTL_SECONDS)]);
        }
        if (request.method !== 'GET') {
          return new Response('Method not allowed', { status: 405, headers: { 'Allow': 'GET, POST' } });
        }
        if ([...url.searchParams.keys()].length === 0) {
          return htmlPage('ChangeFlow OAuth',
            `This is the OAuth endpoint for the ChangeFlow MCP server. Add <code>${escapeHtml(mcpResourceUrl(url))}</code> as a custom connector in Claude; it starts sign-in from here.`);
        }
        if (!oauthConfigured(env)) {
          return htmlPage('OAuth not configured', 'This server is missing its OAuth configuration.', 503);
        }

        const clientIdParam = url.searchParams.get('client_id');
        const redirectUriParam = url.searchParams.get('redirect_uri');
        const registeredClient = await verifySigned(env, clientIdParam, 'client');
        if (!registeredClient) {
          return htmlPage('Unknown client', 'The client_id is not one this server registered.', 400);
        }
        // Until the redirect URI is known to be the client's own, errors never redirect.
        if (!redirectUriParam || !registeredClient.ruris.includes(redirectUriParam)) {
          return htmlPage('Invalid redirect URI', 'The redirect_uri does not match the registered client.', 400);
        }

        const clientState = url.searchParams.get('state');
        const rejectToClient = (error, description) => redirectWithParams(redirectUriParam, {
          error, error_description: description, state: clientState
        });
        if (url.searchParams.get('response_type') !== 'code') {
          return rejectToClient('unsupported_response_type', 'Only response_type=code is supported');
        }
        const codeChallenge = url.searchParams.get('code_challenge');
        if (!codeChallenge || url.searchParams.get('code_challenge_method') !== 'S256') {
          return rejectToClient('invalid_request', 'PKCE with code_challenge_method=S256 is required');
        }
        const requestedResource = url.searchParams.get('resource');
        const acceptedResources = [mcpResourceUrl(url), url.origin, `${url.origin}/`];
        if (requestedResource && !acceptedResources.includes(requestedResource)) {
          return rejectToClient('invalid_target', 'Unknown resource');
        }

        const consentNonce = crypto.randomUUID();
        const consentToken = await signPayload(env, {
          typ: 'consent', cid: clientIdParam, ruri: redirectUriParam, state: clientState,
          cc: codeChallenge, nonce: consentNonce, exp: nowSeconds() + LOGIN_STATE_TTL_SECONDS
        });
        return consentPage(registeredClient, redirectUriParam, consentToken, consentNonce);
      }

      case '/callback': {
        // GitHub sends the browser back here; check who signed in, then hand the client a code.
        if (!oauthConfigured(env)) {
          return htmlPage('OAuth not configured', 'This server is missing its OAuth configuration.', 503);
        }
        const loginState = await verifySigned(env, url.searchParams.get('state'), 'login');
        if (!loginState || readCookie(request, LOGIN_NONCE_COOKIE) !== loginState.nonce) {
          return htmlPage('Sign-in expired', 'This sign-in link is invalid or has expired. Start again from Claude.', 400);
        }
        const clearNonceCookie = [nonceCookie(LOGIN_NONCE_COOKIE, '/callback', '', 0)];

        const githubCode = url.searchParams.get('code');
        if (!githubCode) {
          return redirectWithParams(loginState.ruri, {
            error: 'access_denied', error_description: 'GitHub sign-in was cancelled', state: loginState.state
          }, clearNonceCookie);
        }

        let githubUser;
        try {
          const tokenResponse = await fetch(GITHUB_TOKEN_URL, {
            method: 'POST',
            headers: { 'Accept': 'application/json', 'Content-Type': 'application/json' },
            body: JSON.stringify({
              client_id: env.GITHUB_CLIENT_ID,
              client_secret: env.GITHUB_CLIENT_SECRET,
              code: githubCode,
              redirect_uri: `${url.origin}/callback`
            })
          });
          const githubToken = await tokenResponse.json();
          if (!githubToken.access_token) throw new Error('GitHub did not return an access token');

          const userResponse = await fetch(GITHUB_USER_URL, {
            headers: {
              'Authorization': `Bearer ${githubToken.access_token}`,
              'Accept': 'application/vnd.github+json',
              'User-Agent': 'guile-changeflow'
            }
          });
          if (!userResponse.ok) throw new Error(`GitHub user lookup failed: ${userResponse.status}`);
          githubUser = await userResponse.json();
        } catch (error) {
          return htmlPage('Sign-in failed', 'GitHub sign-in could not be completed. Start again from Claude.', 502);
        }

        if (!isAllowedLogin(env, githubUser.login)) {
          return htmlPage('Not allowed',
            `GitHub user <code>${escapeHtml(githubUser.login)}</code> is not allowed to use this server.`, 403);
        }

        const authorizationCode = await signPayload(env, {
          typ: 'code', cid: loginState.cid, ruri: loginState.ruri, cc: loginState.cc,
          sub: String(githubUser.id), login: githubUser.login, exp: nowSeconds() + AUTH_CODE_TTL_SECONDS
        });
        return redirectWithParams(loginState.ruri, {
          code: authorizationCode, state: loginState.state
        }, clearNonceCookie);
      }

      case '/mcp':
        // MCP streamable HTTP endpoint: JSON-RPC over POST, Bearer token required.
        if (request.method === 'GET') {
          // No server-initiated stream; streamable HTTP clients get 405 as the spec allows.
          if ((request.headers.get('accept') || '').includes('text/event-stream')) {
            return new Response('Method not allowed', { status: 405, headers: { 'Allow': 'POST', ...corsHeaders } });
          }
          // Plain GET: public server description, no tool data
          return new Response(JSON.stringify({
            mcp_version: '1.0.0',
            server_name: 'guile-changeflow',
            server_version: SERVER_VERSION,
            description: 'ITIL 4-compliant change management system with automatic risk assessment',
            transport: 'streamable-http',
            authentication: 'oauth2',
            protected_resource_metadata: protectedResourceMetadataUrl(url),
            capabilities: {
              tools: true,
              resources: false,
              prompts: false
            }
          }), {
            headers: { 'Content-Type': 'application/json', ...corsHeaders }
          });
        } else if (request.method === 'POST') {
          const authentication = await authenticateRequest(request, env, url, corsHeaders);
          if (authentication.response) return authentication.response;

          // Handle MCP protocol messages
          try {
            const body = await request.json();

            if (!isPlainObject(body)) {
              return new Response(JSON.stringify({
                jsonrpc: '2.0', id: null,
                error: { code: -32600, message: 'Request must be a single JSON-RPC object; batches are not supported' }
              }), { status: 400, headers: { 'Content-Type': 'application/json', ...corsHeaders } });
            }
            const method = body.method;

            // Notifications and responses carry no id and get no JSON-RPC reply
            if (body.id === undefined || body.id === null) {
              return new Response(null, { status: 202, headers: corsHeaders });
            }

            if (method === 'ping') {
              return new Response(JSON.stringify({ jsonrpc: '2.0', id: body.id, result: {} }), {
                headers: { 'Content-Type': 'application/json', ...corsHeaders }
              });
            }

            if (method === 'initialize') {
              // MCP initialize handshake: answer with the client's version if supported
              const requestedVersion = body.params?.protocolVersion;
              const negotiatedVersion = SUPPORTED_PROTOCOL_VERSIONS.includes(requestedVersion)
                ? requestedVersion
                : SUPPORTED_PROTOCOL_VERSIONS[0];
              return new Response(JSON.stringify({
                jsonrpc: '2.0',
                id: body.id,
                result: {
                  protocolVersion: negotiatedVersion,
                  capabilities: {
                    tools: {
                      listChanged: false
                    }
                  },
                  serverInfo: {
                    name: 'guile-changeflow',
                    version: SERVER_VERSION
                  }
                }
              }), {
                headers: { 'Content-Type': 'application/json', ...corsHeaders }
              });
            } else if (method === 'tools/list') {
              // Return available tools
              return new Response(JSON.stringify({
                jsonrpc: '2.0',
                id: body.id,
                result: {
                  tools: [
                    {
                      name: 'create_change_request',
                      description: 'Create a new ITIL change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          title: { type: 'string', description: 'Change title' },
                          description: { type: 'string', description: 'Detailed description' },
                          environment: { type: 'string', enum: ['development', 'staging', 'production'] },
                          changeType: { type: 'string', enum: ['standard', 'normal', 'emergency'] },
                          implementationDate: { type: 'string', format: 'date' }
                        },
                        required: ['title', 'description', 'environment']
                      }
                    },
                    {
                      name: 'assess_risk',
                      description: 'Assess risk for a change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'check_freeze_period',
                      description: 'Check if date falls within a freeze period',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          date: { type: 'string', format: 'date' }
                        },
                        required: ['date']
                      }
                    },
                    {
                      name: 'get_change_request',
                      description: 'Get details of a change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'list_change_requests',
                      description: 'List all change requests',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          status: { type: 'string', enum: ['pending', 'approved', 'rejected', 'completed'] }
                        }
                      }
                    },
                    {
                      name: 'get_approval_status',
                      description: 'Get CAB approval status',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'emergency_override',
                      description: 'Request emergency override for critical changes',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' },
                          justification: { type: 'string' }
                        },
                        required: ['changeId', 'justification']
                      }
                    },
                    {
                      name: 'audit_trail',
                      description: 'Get audit trail for a change',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        }
                      }
                    }
                  ]
                }
              }), {
                headers: { 'Content-Type': 'application/json', ...corsHeaders }
              });
            } else if (method === 'tools/call') {
              // Execute a tool
              const toolName = body.params?.name;
              const toolParams = body.params?.arguments || {};

              // Initialize ITIL service with KV storage
              const itilService = new ITILService(env.CHANGES_KV);
              let result;

              try {
                switch (toolName) {
                  case 'create_change_request':
                    const change = await itilService.createChangeRequest(toolParams);
                    result = {
                      content: [{
                        type: 'text',
                        text: `Change request created: ${change.id}\n\n${JSON.stringify(change, null, 2)}`
                      }]
                    };
                    break;

                  case 'assess_risk':
                    const riskAssessment = await itilService.assessRisk(toolParams.changeId);
                    result = {
                      content: [{
                        type: 'text',
                        text: `Risk Assessment:\n${JSON.stringify(riskAssessment, null, 2)}`
                      }]
                    };
                    break;

                  case 'check_freeze_period':
                    const freezeCheck = itilService.checkFreezePeriod(toolParams.date);
                    result = {
                      content: [{
                        type: 'text',
                        text: freezeCheck.inFreeze
                          ? `⚠️ Date is within ${freezeCheck.period} freeze period!\nReason: ${freezeCheck.reason}`
                          : `✅ Date is clear for changes.${freezeCheck.nextFreeze ? `\nNext freeze: ${freezeCheck.nextFreeze.name} in ${freezeCheck.nextFreeze.daysUntil} days` : ''}`
                      }]
                    };
                    break;

                  case 'get_change_request':
                    const changeDetails = await itilService.getChange(toolParams.changeId);
                    result = {
                      content: [{
                        type: 'text',
                        text: changeDetails
                          ? JSON.stringify(changeDetails, null, 2)
                          : 'Change request not found'
                      }]
                    };
                    break;

                  case 'list_change_requests':
                    const activeChanges = await itilService.getActiveChanges();
                    result = {
                      content: [{
                        type: 'text',
                        text: `Active Changes (${activeChanges.length}):\n${JSON.stringify(activeChanges, null, 2)}`
                      }]
                    };
                    break;

                  case 'get_approval_status':
                    const changeForApproval = await itilService.getChange(toolParams.changeId);
                    const approvalStatus = changeForApproval?.cabRequest || { status: 'not_requested' };
                    result = {
                      content: [{
                        type: 'text',
                        text: `CAB Approval Status:\n${JSON.stringify(approvalStatus, null, 2)}`
                      }]
                    };
                    break;

                  case 'emergency_override':
                    const emergencyChange = await itilService.getChange(toolParams.changeId);
                    if (emergencyChange) {
                      emergencyChange.changeType = 'emergency';
                      emergencyChange.emergencyJustification = toolParams.justification;
                      emergencyChange.auditLog.push({
                        timestamp: new Date().toISOString(),
                        user: 'mcp-client',
                        action: 'EMERGENCY_OVERRIDE',
                        details: toolParams.justification
                      });
                      if (env.CHANGES_KV) {
                        await env.CHANGES_KV.put(toolParams.changeId, JSON.stringify(emergencyChange));
                      }
                      result = {
                        content: [{
                          type: 'text',
                          text: `Emergency override applied. Change ${toolParams.changeId} marked as emergency.`
                        }]
                      };
                    } else {
                      result = {
                        content: [{
                          type: 'text',
                          text: 'Change request not found'
                        }]
                      };
                    }
                    break;

                  default:
                    result = { content: [{ type: 'text', text: `Tool ${toolName} not implemented yet` }] };
                }
              } catch (error) {
                result = {
                  content: [{
                    type: 'text',
                    text: `Error executing ${toolName}: ${error.message}`
                  }]
                };
              }

              return new Response(JSON.stringify({
                jsonrpc: '2.0',
                id: body.id,
                result
              }), {
                headers: { 'Content-Type': 'application/json', ...corsHeaders }
              });
            }

            // Anything else is not implemented
            return new Response(JSON.stringify({
              jsonrpc: '2.0',
              id: body.id,
              error: { code: -32601, message: `Method not found: ${method}` }
            }), {
              headers: { 'Content-Type': 'application/json', ...corsHeaders }
            });
          } catch (error) {
            return new Response(JSON.stringify({
              jsonrpc: '2.0',
              id: null,
              error: {
                code: -32603,
                message: 'Internal error',
                data: error.message
              }
            }), {
              status: 500,
              headers: { 'Content-Type': 'application/json', ...corsHeaders }
            });
          }
        }
        return new Response('Method not allowed', {
          status: 405, headers: { 'Allow': 'GET, POST', ...corsHeaders }
        });

      case '/v1/sse':
        // Legacy endpoint, kept gated so old URLs get 401 rather than 404. It
        // never spoke MCP over SSE correctly, and OAuth tokens are issued for
        // /mcp only: connectors saved with /v1/sse must be re-added as /mcp.
        const sseAuthentication = await authenticateRequest(request, env, url, corsHeaders);
        if (sseAuthentication.response) return sseAuthentication.response;

        // For authenticated GET requests, return SSE stream
        if (request.method === 'GET') {
          return new Response(`data: {"type":"ready","version":"${SERVER_VERSION}"}\n\n`, {
            headers: {
              'Content-Type': 'text/event-stream',
              'Cache-Control': 'no-cache',
              'Connection': 'keep-alive',
              ...corsHeaders
            }
          });
        }

        // For POST, handle MCP protocol over SSE
        if (request.method === 'POST') {
          try {
            const body = await request.json();
            const method = body.method;

            // Create SSE response
            const encoder = new TextEncoder();
            const stream = new ReadableStream({
              async start(controller) {
                // Send initial connection
                controller.enqueue(encoder.encode('data: {"type":"connected"}\n\n'));

                if (method === 'initialize') {
                  // MCP initialize handshake
                  const initResponse = {
                    jsonrpc: '2.0',
                    id: body.id,
                    result: {
                      protocolVersion: '2024-11-05',
                      capabilities: {
                        tools: {
                          listChanged: false
                        },
                        resources: {},
                        prompts: {},
                        logging: {}
                      },
                      serverInfo: {
                        name: 'guile-changeflow',
                        version: SERVER_VERSION
                      }
                    }
                  };
                  controller.enqueue(encoder.encode(`data: ${JSON.stringify(initResponse)}\n\n`));
                } else if (method === 'tools/list') {
                  const tools = [
                    {
                      name: 'create_change_request',
                      description: 'Create a new ITIL change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          title: { type: 'string', description: 'Change title' },
                          description: { type: 'string', description: 'Detailed description' },
                          environment: { type: 'string', enum: ['development', 'staging', 'production'] },
                          changeType: { type: 'string', enum: ['standard', 'normal', 'emergency'] },
                          implementationDate: { type: 'string', format: 'date' }
                        },
                        required: ['title', 'description', 'environment']
                      }
                    },
                    {
                      name: 'assess_risk',
                      description: 'Assess risk for a change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'check_freeze_period',
                      description: 'Check if date falls within a freeze period',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          date: { type: 'string', format: 'date' }
                        },
                        required: ['date']
                      }
                    },
                    {
                      name: 'get_change_request',
                      description: 'Get details of a change request',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'list_change_requests',
                      description: 'List all change requests',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          status: { type: 'string', enum: ['pending', 'approved', 'rejected', 'completed'] }
                        }
                      }
                    },
                    {
                      name: 'get_approval_status',
                      description: 'Get CAB approval status',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        },
                        required: ['changeId']
                      }
                    },
                    {
                      name: 'emergency_override',
                      description: 'Request emergency override for critical changes',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' },
                          justification: { type: 'string' }
                        },
                        required: ['changeId', 'justification']
                      }
                    },
                    {
                      name: 'audit_trail',
                      description: 'Get audit trail for a change',
                      inputSchema: {
                        type: 'object',
                        properties: {
                          changeId: { type: 'string' }
                        }
                      }
                    }
                  ];

                  const response = {
                    jsonrpc: '2.0',
                    id: body.id,
                    result: { tools }
                  };
                  controller.enqueue(encoder.encode(`data: ${JSON.stringify(response)}\n\n`));
                } else if (method === 'tools/call') {
                  // Execute tool
                  const toolName = body.params?.name;
                  const toolParams = body.params?.arguments || {};

                  // Initialize ITIL service with KV storage
                  const itilService = new ITILService(env.CHANGES_KV);
                  let result;

                  try {
                    switch (toolName) {
                      case 'create_change_request':
                        const change = await itilService.createChangeRequest(toolParams);
                        result = {
                          content: [{
                            type: 'text',
                            text: `Change request created: ${change.id}\n\n${JSON.stringify(change, null, 2)}`
                          }]
                        };
                        break;

                      case 'assess_risk':
                        const riskAssessment = await itilService.assessRisk(toolParams.changeId);
                        result = {
                          content: [{
                            type: 'text',
                            text: `Risk Assessment:\n${JSON.stringify(riskAssessment, null, 2)}`
                          }]
                        };
                        break;

                      case 'check_freeze_period':
                        const freezeCheck = itilService.checkFreezePeriod(toolParams.date);
                        result = {
                          content: [{
                            type: 'text',
                            text: freezeCheck.inFreeze
                              ? `⚠️ Date is within ${freezeCheck.period} freeze period!\nReason: ${freezeCheck.reason}`
                              : `✅ Date is clear for changes.${freezeCheck.nextFreeze ? `\nNext freeze: ${freezeCheck.nextFreeze.name} in ${freezeCheck.nextFreeze.daysUntil} days` : ''}`
                          }]
                        };
                        break;

                      case 'get_change_request':
                        const changeDetails = await itilService.getChange(toolParams.changeId);
                        result = {
                          content: [{
                            type: 'text',
                            text: changeDetails
                              ? JSON.stringify(changeDetails, null, 2)
                              : 'Change request not found'
                          }]
                        };
                        break;

                      case 'list_change_requests':
                        const activeChanges = await itilService.getActiveChanges();
                        result = {
                          content: [{
                            type: 'text',
                            text: `Active Changes (${activeChanges.length}):\n${JSON.stringify(activeChanges, null, 2)}`
                          }]
                        };
                        break;

                      case 'get_approval_status':
                        const changeForApproval = await itilService.getChange(toolParams.changeId);
                        const approvalStatus = changeForApproval?.cabRequest || { status: 'not_requested' };
                        result = {
                          content: [{
                            type: 'text',
                            text: `CAB Approval Status:\n${JSON.stringify(approvalStatus, null, 2)}`
                          }]
                        };
                        break;

                      case 'emergency_override':
                        const emergencyChange = await itilService.getChange(toolParams.changeId);
                        if (emergencyChange) {
                          emergencyChange.changeType = 'emergency';
                          emergencyChange.emergencyJustification = toolParams.justification;
                          emergencyChange.auditLog.push({
                            timestamp: new Date().toISOString(),
                            user: 'mcp-client',
                            action: 'EMERGENCY_OVERRIDE',
                            details: toolParams.justification
                          });
                          if (env.CHANGES_KV) {
                            await env.CHANGES_KV.put(toolParams.changeId, JSON.stringify(emergencyChange));
                          }
                          result = {
                            content: [{
                              type: 'text',
                              text: `Emergency override applied. Change ${toolParams.changeId} marked as emergency.`
                            }]
                          };
                        } else {
                          result = {
                            content: [{
                              type: 'text',
                              text: 'Change request not found'
                            }]
                          };
                        }
                        break;

                      default:
                        result = { content: [{ type: 'text', text: `Tool ${toolName} not implemented yet` }] };
                    }
                  } catch (error) {
                    result = {
                      content: [{
                        type: 'text',
                        text: `Error executing ${toolName}: ${error.message}`
                      }]
                    };
                  }

                  const response = {
                    jsonrpc: '2.0',
                    id: body.id,
                    result
                  };
                  controller.enqueue(encoder.encode(`data: ${JSON.stringify(response)}\n\n`));
                }

                // Send completion
                controller.enqueue(encoder.encode('data: {"type":"done"}\n\n'));
                controller.close();
              }
            });

            return new Response(stream, {
              headers: {
                'Content-Type': 'text/event-stream',
                'Cache-Control': 'no-cache',
                'Connection': 'keep-alive',
                ...corsHeaders
              }
            });
          } catch (error) {
            return new Response(`data: ${JSON.stringify({
              jsonrpc: '2.0',
              id: null,
              error: {
                code: -32603,
                message: 'Internal error',
                data: error.message
              }
            })}\n\n`, {
              status: 500,
              headers: {
                'Content-Type': 'text/event-stream',
                ...corsHeaders
              }
            });
          }
        }
        return new Response('Method not allowed', {
          status: 405, headers: { 'Allow': 'GET, POST', ...corsHeaders }
        });

      case '/.well-known/oauth-authorization-server':
        // RFC 8414 authorization server metadata
        return new Response(JSON.stringify({
          issuer: url.origin,
          authorization_endpoint: `${url.origin}/authorize`,
          token_endpoint: `${url.origin}/token`,
          registration_endpoint: `${url.origin}/register`,
          response_types_supported: ['code'],
          response_modes_supported: ['query'],
          grant_types_supported: ['authorization_code', 'refresh_token'],
          token_endpoint_auth_methods_supported: ['none'],
          code_challenge_methods_supported: ['S256'],
          scopes_supported: ['mcp'],
          service_documentation: 'https://github.com/dsp-dr/guile-changeflow'
        }), {
          headers: {
            'Content-Type': 'application/json',
            ...corsHeaders
          }
        });

      case '/.well-known/oauth-protected-resource':
      case '/.well-known/oauth-protected-resource/mcp':
        // RFC 9728 protected resource metadata for the MCP endpoint
        return new Response(JSON.stringify({
          resource: mcpResourceUrl(url),
          authorization_servers: [url.origin],
          bearer_methods_supported: ['header'],
          scopes_supported: ['mcp'],
          resource_name: 'Guile ChangeFlow',
          resource_documentation: 'https://github.com/dsp-dr/guile-changeflow'
        }), {
          headers: {
            'Content-Type': 'application/json',
            ...corsHeaders
          }
        });

      case '/oauth/authorize':
        // Alias for /authorize to match Cloudflare's pattern
        // Redirect to /authorize with same query params
        return new Response(null, {
          status: 302,
          headers: {
            'Location': '/authorize' + url.search,
            ...corsHeaders
          }
        });

      case '/register': {
        // RFC 7591 dynamic client registration. The client_id is the signed
        // registration itself, so nothing is stored. Public clients only.
        if (request.method !== 'POST') {
          return new Response('Method not allowed', { status: 405, headers: { 'Allow': 'POST' } });
        }
        if (!getSigningKey(env)) {
          return oauthError('temporarily_unavailable', 'OAuth is not configured', 503, corsHeaders);
        }

        let registration;
        try {
          registration = await request.json();
        } catch (error) {
          return oauthError('invalid_client_metadata', 'Body must be JSON', 400, corsHeaders);
        }
        if (!isPlainObject(registration)) {
          return oauthError('invalid_client_metadata', 'Body must be a JSON object', 400, corsHeaders);
        }
        const redirectUris = registration.redirect_uris;
        if (!Array.isArray(redirectUris) || redirectUris.length === 0 || redirectUris.length > 10 ||
            !redirectUris.every(isAcceptableRedirectUri)) {
          return oauthError('invalid_redirect_uri',
            'redirect_uris must list 1-10 https URIs (http only on loopback)', 400, corsHeaders);
        }

        const clientName = typeof registration.client_name === 'string'
          ? registration.client_name.slice(0, 100)
          : undefined;
        const issuedAt = nowSeconds();
        const registeredClientId = await signPayload(env, {
          typ: 'client', ruris: redirectUris, name: clientName,
          iat: issuedAt, exp: issuedAt + CLIENT_ID_TTL_SECONDS
        });

        return jsonResponse({
          client_id: registeredClientId,
          client_id_issued_at: issuedAt,
          client_name: clientName,
          redirect_uris: redirectUris,
          grant_types: ['authorization_code', 'refresh_token'],
          response_types: ['code'],
          token_endpoint_auth_method: 'none'
        }, 201, corsHeaders);
      }

      case '/token': {
        // OAuth token endpoint: authorization_code (PKCE S256 required) and refresh_token
        if (request.method !== 'POST') {
          return new Response('Method not allowed', { status: 405, headers: { 'Allow': 'POST' } });
        }
        if (!getSigningKey(env)) {
          return oauthError('temporarily_unavailable', 'OAuth is not configured', 503, corsHeaders);
        }

        let tokenRequest;
        try {
          const contentType = request.headers.get('content-type') || '';
          tokenRequest = contentType.includes('application/x-www-form-urlencoded')
            ? Object.fromEntries((await request.formData()).entries())
            : await request.json();
        } catch (error) {
          return oauthError('invalid_request', 'Invalid request format', 400, corsHeaders);
        }
        if (!isPlainObject(tokenRequest)) {
          return oauthError('invalid_request', 'Body must be a form or JSON object', 400, corsHeaders);
        }

        if (tokenRequest.grant_type === 'authorization_code') {
          const authorizationCode = await verifySigned(env, tokenRequest.code, 'code');
          if (!authorizationCode) {
            return oauthError('invalid_grant', 'Invalid or expired authorization code', 400, corsHeaders);
          }
          if (tokenRequest.client_id !== authorizationCode.cid) {
            return oauthError('invalid_grant', 'client_id is missing or the code was issued to another client', 400, corsHeaders);
          }
          if (tokenRequest.redirect_uri !== authorizationCode.ruri) {
            return oauthError('invalid_grant', 'redirect_uri is missing or does not match', 400, corsHeaders);
          }
          if (typeof tokenRequest.code_verifier !== 'string' ||
              await sha256Base64Url(tokenRequest.code_verifier) !== authorizationCode.cc) {
            return oauthError('invalid_grant', 'PKCE verification failed', 400, corsHeaders);
          }
          if (!isAllowedLogin(env, authorizationCode.login)) {
            return oauthError('invalid_grant', 'User is no longer allowed', 400, corsHeaders);
          }
          const tokenResponse = await issueTokens(env, url, authorizationCode);
          for (const [name, value] of Object.entries(corsHeaders)) tokenResponse.headers.set(name, value);
          return tokenResponse;
        }

        if (tokenRequest.grant_type === 'refresh_token') {
          const refreshToken = await verifySigned(env, tokenRequest.refresh_token, 'refresh');
          if (!refreshToken) {
            return oauthError('invalid_grant', 'Invalid or expired refresh token', 400, corsHeaders);
          }
          if (tokenRequest.client_id !== refreshToken.cid) {
            return oauthError('invalid_grant', 'client_id is missing or the refresh token was issued to another client', 400, corsHeaders);
          }
          if (!isAllowedLogin(env, refreshToken.login)) {
            return oauthError('invalid_grant', 'User is no longer allowed', 400, corsHeaders);
          }
          const tokenResponse = await issueTokens(env, url, refreshToken);
          for (const [name, value] of Object.entries(corsHeaders)) tokenResponse.headers.set(name, value);
          return tokenResponse;
        }

        return oauthError('unsupported_grant_type', 'Use authorization_code or refresh_token', 400, corsHeaders);
      }

      case '/favicon.ico':
        // Return inline favicon (ChangeFlow logo from generated image)
        // This is a tiny 16x16 16-color favicon (318 bytes) embedded as base64
        const favicon = 'AAABAAEAEBAQAAEABAAoAQAAFgAAACgAAAAQAAAAIAAAAAEABAAAAAAAgAAAAAAAAAAAAAAAEAAAABAAAACZMyIAqlUiALtmVQC7iGYA7u4iAN3MVQDMqiIA7t2qAO7MzAD//90A////AP/u7gD///8AzJmZAAAAAAAAAAAAqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqsi2qqqqqqqogIDqqqqqqqxrIF6qqqqqqO4tWeaqqqqq4i7VEqqqqqqqqqnmqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqoAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA';

        // Convert base64 to bytes
        const binaryString = atob(favicon);
        const bytes = new Uint8Array(binaryString.length);
        for (let i = 0; i < binaryString.length; i++) {
          bytes[i] = binaryString.charCodeAt(i);
        }

        return new Response(bytes, {
          headers: {
            'Content-Type': 'image/x-icon',
            'Cache-Control': 'public, max-age=86400',
            ...corsHeaders
          }
        });

      default:
        return new Response('Not Found', { status: 404 });
    }
  }
};

// Helper function to calculate risk
function calculateRisk(params) {
  let score = RISK_FACTORS.baseScore;

  if (params.environment === 'production') score += RISK_FACTORS.production;
  if (params.description?.includes('security')) score += RISK_FACTORS.security;
  if (params.description?.includes('payment')) score += RISK_FACTORS.payment;
  if (params.changeType === 'emergency') score += RISK_FACTORS.emergency;

  if (score <= 25) return 'LOW';
  if (score <= 50) return 'MEDIUM';
  if (score <= 75) return 'HIGH';
  return 'CRITICAL';
}