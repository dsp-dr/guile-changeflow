#!/usr/bin/env node

/**
 * Local MCP Server for Claude Code Integration
 * Runs the CloudFlare Worker MCP implementation locally for testing
 */

const http = require('http');
const fs = require('fs');
const path = require('path');
const { Readable } = require('stream');

// Configuration. Port: MCP_PORT, then argv[2], then 8427.
// Host defaults to loopback; set MCP_HOST to listen wider on purpose.
const PORT = Number(process.env.MCP_PORT || process.argv[2] || 8427);
const HOST = process.env.MCP_HOST || '127.0.0.1';
const BASE_URL = `http://${HOST.includes(':') ? `[${HOST}]` : HOST}:${PORT}`;
const WORKER_PATH = path.join(__dirname, '../infra/cloudflare/worker.js');

// The worker runs against Node's native fetch API (Request, Response,
// Headers), which matches the Workers runtime closely enough for routing,
// redirects, HTML and binary bodies, and streamed SSE responses.

// Worker bindings forwarded from the process environment (e.g. from .env).
// Only the names worker.js reads; nothing else leaks into the worker.
const WORKER_BINDING_NAMES = [
  'ENVIRONMENT', 'GITHUB_CLIENT_ID', 'GITHUB_CLIENT_SECRET', 'TOKEN_SIGNING_KEY', 'ALLOWED_GITHUB_LOGINS'
];
const workerEnv = Object.fromEntries(
  WORKER_BINDING_NAMES
    .filter(bindingName => process.env[bindingName])
    .map(bindingName => [bindingName, process.env[bindingName]])
);
// Local runs without a configured key get a throwaway one, so OAuth
// registration works; tokens it signs die with the process.
if (!workerEnv.TOKEN_SIGNING_KEY) {
  workerEnv.TOKEN_SIGNING_KEY = require('crypto').randomBytes(32).toString('hex');
  console.log('🔑 TOKEN_SIGNING_KEY not set: using an ephemeral key for this run');
}

const workerContext = {
  waitUntil: () => {},
  passThroughOnException: () => {}
};

class MCPLocalServer {
  constructor() {
    this.worker = null;
    this.server = null;
    this.stats = {
      requests: 0,
      errors: 0,
      startTime: Date.now()
    };
  }

  async loadWorker() {
    try {
      console.log('📦 Loading MCP worker...');
      const workerCode = fs.readFileSync(WORKER_PATH, 'utf8');
      const moduleExports = {};
      eval(workerCode.replace('export default', 'moduleExports.default ='));
      this.worker = moduleExports.default;
      console.log('✅ Worker loaded successfully');
    } catch (error) {
      console.error('❌ Failed to load worker:', error.message);
      throw error;
    }
  }

  async handleRequest(req, res) {
    this.stats.requests++;
    const startTime = Date.now();

    try {
      // Log request
      const timestamp = new Date().toISOString();
      console.log(`📨 ${timestamp} ${req.method} ${req.url}`);

      // Collect request body
      const bodyChunks = [];
      req.on('data', chunk => bodyChunks.push(chunk));

      req.on('end', async () => {
        try {
          // Build a real Request with an absolute URL, as the Workers runtime does
          const requestHeaders = new Headers();
          for (const [headerName, headerValue] of Object.entries(req.headers)) {
            if (Array.isArray(headerValue)) {
              headerValue.forEach(value => requestHeaders.append(headerName, value));
            } else if (headerValue !== undefined) {
              requestHeaders.set(headerName, headerValue);
            }
          }
          const hasBody = !['GET', 'HEAD'].includes(req.method) && bodyChunks.length > 0;
          const workerRequest = new Request(new URL(req.url, BASE_URL), {
            method: req.method,
            headers: requestHeaders,
            body: hasBody ? Buffer.concat(bodyChunks) : undefined,
            redirect: 'manual'
          });

          // Call worker; CORS and preflight are the worker's job, as in production
          const workerResponse = await this.worker.fetch(workerRequest, workerEnv, workerContext);

          res.statusCode = workerResponse.status;
          workerResponse.headers.forEach((headerValue, headerName) => {
            if (headerName !== 'set-cookie') res.setHeader(headerName, headerValue);
          });
          const setCookies = workerResponse.headers.getSetCookie();
          if (setCookies.length > 0) res.setHeader('set-cookie', setCookies);

          const duration = Date.now() - startTime;
          console.log(`✅ ${workerResponse.status} (${duration}ms)`);

          // Stream the body through, so SSE responses are not buffered
          if (workerResponse.body) {
            Readable.fromWeb(workerResponse.body).pipe(res);
          } else {
            res.end();
          }

        } catch (error) {
          this.stats.errors++;
          const duration = Date.now() - startTime;
          console.error(`❌ Request error (${duration}ms):`, error.message);

          res.statusCode = 500;
          res.setHeader('Content-Type', 'application/json');
          res.end(JSON.stringify({
            error: {
              message: error.message,
              code: -32603
            }
          }, null, 2));
        }
      });

    } catch (error) {
      this.stats.errors++;
      console.error('💥 Fatal request error:', error);
      res.statusCode = 500;
      res.end();
    }
  }

  async start() {
    await this.loadWorker();

    this.server = http.createServer((req, res) => this.handleRequest(req, res));

    return new Promise((resolve, reject) => {
      this.server.once('error', reject);
      this.server.listen(PORT, HOST, () => {
        console.log(`🚀 MCP Server running on ${BASE_URL}`);
        console.log(`📋 Ready for Claude Code integration`);
        console.log(`🔧 Test endpoints:`);
        console.log(`   Health: curl ${BASE_URL}/health`);
        console.log(`   Tools:  curl -X POST ${BASE_URL}/mcp -H 'Content-Type: application/json' -d '{"jsonrpc":"2.0","method":"tools/list","id":1}'`);
        console.log('');
        resolve();
      });
    });
  }

  stop() {
    if (this.server) {
      this.server.close();
      const uptime = Math.round((Date.now() - this.stats.startTime) / 1000);
      console.log(`🛑 Server stopped after ${uptime}s`);
      console.log(`📊 Stats: ${this.stats.requests} requests, ${this.stats.errors} errors`);
    }
  }

  printStatus() {
    const uptime = Math.round((Date.now() - this.stats.startTime) / 1000);
    const rps = this.stats.requests / Math.max(uptime, 1);
    console.log(`📊 Status: ${uptime}s uptime, ${this.stats.requests} requests (${rps.toFixed(2)}/s), ${this.stats.errors} errors`);
  }
}

// Handle graceful shutdown
const server = new MCPLocalServer();

process.on('SIGINT', () => {
  console.log('\n🛑 Received SIGINT, shutting down gracefully...');
  server.stop();
  process.exit(0);
});

process.on('SIGTERM', () => {
  console.log('\n🛑 Received SIGTERM, shutting down gracefully...');
  server.stop();
  process.exit(0);
});

// Status reporting
setInterval(() => {
  if (server.stats.requests > 0) {
    server.printStatus();
  }
}, 30000); // Every 30 seconds

// Start server
if (require.main === module) {
  server.start()
    .then(() => {
      console.log('✅ MCP Server ready for Claude Code');
      console.log('💡 Add this to your Claude Code MCP configuration:');
      console.log(`   {
     "name": "guile-changeflow",
     "command": "node",
     "args": ["${__filename}"],
     "env": {}
   }`);
    })
    .catch(error => {
      console.error('💥 Failed to start server:', error);
      process.exit(1);
    });
}

module.exports = MCPLocalServer;