# Guile ChangeFlow Project Management Makefile
# For managing documentation and coordination

# Find all org files (excluding .git and .tmp directories)
ORG_FILES := $(shell find . -name "*.org" -not -path "./.git/*" -not -path "./.tmp/*")

# Guile 3: Debian/FreeBSD ship guile3, Homebrew ships guile
GUILE ?= $(shell command -v guile3 2>/dev/null || command -v guile 2>/dev/null)

# Local MCP server; always bound to localhost
MCP_SERVER_PORT ?= 8427
MCP_SERVER_HOST ?= 127.0.0.1
MCP_LOCAL_URL := http://$(MCP_SERVER_HOST):$(MCP_SERVER_PORT)

.PHONY: help status agenda agents monitor issues setup clean lint lint-org lint-scheme lint-vale lint-docs-style lint-org-editorial lint-spelling lint-style \
        ci-status ci-check ci-logs ci-runs ci-branch-sync ci-fix \
        a1 a2 a3 a4 a5 test-integration quick-status reports \
        dev-setup test-mcp mcp-server mcp-stop mcp-status test-guile \
        check-env mcp-server-background test deploy \
        demo-data demo-quick demo-frontend demo-backend demo-infra

help:
	@echo "Guile ChangeFlow Project Management"
	@echo "===================================="
	@echo ""
	@echo "Documentation:"
	@echo "  status    - Generate project status reports"
	@echo "  agenda    - Open Emacs org-agenda"
	@echo "  lint      - Lint all files (org + scheme)"
	@echo "  lint-org  - Lint org documentation files"
	@echo "  lint-scheme - Lint Scheme source files (when they exist)"
	@echo "  lint-vale - Run Vale style checker on docs"
	@echo "  lint-spelling - Check spelling with aspell"
	@echo "  lint-style - Run both Vale and spelling checks"
	@echo ""
	@echo "Agent Management:"
	@echo "  agents    - List all agent worktrees"
	@echo "  monitor   - Monitor agent progress"
	@echo "  sessions  - Create tmux sessions for agents"
	@echo "  a1-a5     - Attach to specific agent session"
	@echo ""
	@echo "CI/CD:"
	@echo "  ci-status - Show recent CI workflow runs"
	@echo "  ci-check  - Check if CI is passing on main"
	@echo "  ci-logs   - View logs of latest CI run"
	@echo "  ci-runs   - List all recent workflow runs"
	@echo "  ci-branch-sync - Trigger branch sync check"
	@echo "  ci-fix    - Show common CI fixes"
	@echo "  clear-queue - Clear stuck GitHub Actions queue"
	@echo "  clear-deploy - Clear queue and trigger deployment"
	@echo ""
	@echo "GitHub:"
	@echo "  issues    - List GitHub issues"
	@echo "  issue     - Create new issue (TITLE=... BODY=...)"
	@echo ""
	@echo "Development:"
	@echo "  dev-setup - Setup local development environment"
	@echo "  mcp-server- Start local MCP server on 127.0.0.1:8427 (node shim)"
	@echo "  wrangler-dev- Run the Worker in workerd on 127.0.0.1:8427 (needs npm install)"
	@echo "  mcp-stop  - Stop local MCP server"
	@echo "  mcp-status- Check MCP server status"
	@echo "  test-mcp  - Test MCP server functionality"
	@echo "  test-guile- Test Guile module system"
	@echo ""
	@echo "Demo Data:"
	@echo "  demo-data - Generate all demo datasets (data/demo-change-requests.json)"
	@echo "  demo-quick- Run 5-PR quick demo with pre-generated data"
	@echo "  demo-frontend- Run frontend-focused demo (10 PRs)"
	@echo "  demo-backend- Run backend-focused demo (15 PRs)"
	@echo "  demo-infra- Run infrastructure-focused demo (8 PRs)"
	@echo ""
	@echo "Setup:"
	@echo "  setup     - Initial project setup"
	@echo "  clean     - Clean generated files"

# Documentation targets
status:
	@echo "Generating project status reports..."
	@emacs --batch -l project-status.el 2>/dev/null
	@echo "Generated: PROJECT-STATUS.org and AGENT-STATUS.org"

agenda:
	@emacs -l guile-changeflow.el -f org-agenda

# Linting - Main target
lint: lint-org lint-scheme

# Lint org documentation files
lint-org:
	@echo "=== Linting Org Files ==="
	@echo "Found $(words $(ORG_FILES)) org files to check"
	@for file in $(ORG_FILES); do \
		echo "Checking: $$file"; \
		emacs --batch -Q \
			--eval "(require 'org)" \
			--visit "$$file" \
			-f org-lint \
			2>&1 | grep -v "^Loading" | grep -v "^Checking" | grep -v "^Done" || true; \
	done
	@echo "=== Org Lint Complete ==="

# Lint Scheme source files (placeholder for when agents create them)
lint-scheme:
	@echo "=== Linting Scheme Files ==="
	@if [ -z "$$(find . -name '*.scm' -o -name '*.ss' -not -path './.git/*' -not -path './.tmp/*' 2>/dev/null)" ]; then \
		echo "No Scheme files found to lint (yet)"; \
		echo "Agents will create them soon!"; \
	else \
		echo "Found Scheme files:"; \
		find . -name "*.scm" -o -name "*.ss" -not -path "./.git/*" -not -path "./.tmp/*" | while read file; do \
			echo "  Checking: $$file"; \
			$(GUILE) -L . -c "(use-modules (ice-9 format)) (load \"$$file\")" 2>&1 | grep -E "ERROR|WARNING" || echo "    ✓ Valid"; \
		done; \
	fi
	@echo "=== Scheme Lint Complete ==="

# Vale style checking
lint-vale:
	@echo "=== Vale Style Check ==="
	@command -v vale > /dev/null 2>&1 || (echo "⚠️  Vale not installed. Install with: brew install vale" && exit 0)
	@if command -v vale > /dev/null 2>&1; then \
		echo "Checking style in org files..."; \
		echo "Checking README.org..."; \
		vale --config=.vale.ini --no-exit README.org 2>/dev/null || true; \
		echo "Checking key docs..."; \
		vale --config=.vale.ini --no-exit docs/REFERENCE-GUIDE.org docs/TERMINOLOGY.org 2>/dev/null || true; \
		echo "=== Vale Check Complete ==="; \
	fi

# Editorial style check (alias)
lint-docs-style: lint-vale

# Editorial checks with Vale
lint-org-editorial: lint-vale

# Spell checking with aspell
lint-spelling:
	@echo "=== Spell Check ==="
	@command -v aspell > /dev/null 2>&1 || (echo "⚠️  aspell not installed. Install with: brew install aspell" && exit 0)
	@if command -v aspell > /dev/null 2>&1; then \
		echo "Checking spelling in org files..."; \
		for file in $(ORG_FILES); do \
			echo "Checking: $$file"; \
			aspell --mode=org --lang=en --personal=/dev/null list < $$file | \
				sort | uniq | head -20 | \
				(grep . && echo "  ⚠️  Potential misspellings found" || echo "  ✓ No obvious misspellings"); \
		done; \
		echo "=== Spell Check Complete ==="; \
	fi

# Combined style and spelling check
lint-style: lint-vale lint-spelling

# Agent management
agents:
	@echo "=== Agent Worktrees ==="
	@git worktree list | grep -v main || echo "No agent worktrees active"

monitor:
	@./scripts/monitor-agents.sh

sessions:
	@echo "Creating tmux sessions for agents..."
	@tmux new-session -d -s gcf-a1 -c ../gcf-core-models 2>/dev/null || echo "gcf-a1 exists"
	@tmux new-session -d -s gcf-a2 -c ../gcf-mcp-server 2>/dev/null || echo "gcf-a2 exists"
	@tmux new-session -d -s gcf-a3 -c ../gcf-risk-engine 2>/dev/null || echo "gcf-a3 exists"
	@tmux new-session -d -s gcf-a4 -c ../gcf-web-interface 2>/dev/null || echo "gcf-a4 exists"
	@tmux new-session -d -s gcf-a5 -c ../gcf-integrations 2>/dev/null || echo "gcf-a5 exists"
	@echo "Sessions created. Use 'tmux ls' to list."

# GitHub integration
issues:
	@gh issue list

issue:
	@if [ -z "$(TITLE)" ]; then \
		echo "Usage: gmake issue TITLE=\"...\" BODY=\"...\""; \
	else \
		gh issue create --title "$(TITLE)" --body "$(BODY)"; \
	fi

# CI/CD Management
ci-status:
	@echo "=== CI Workflow Status ==="
	@gh run list --limit 10 --json status,name,conclusion,createdAt \
		| jq -r '.[] | "\(.createdAt | split("T")[0]) \(.status) \(.conclusion // "pending") \(.name)"' \
		| column -t

ci-check:
	@echo "=== Checking CI status on main branch ==="
	@gh run list --branch main --limit 5 --json conclusion,name \
		| jq -r 'map(select(.conclusion == "failure")) | if length > 0 then "❌ CI FAILING: " + (.[0].name) else "✅ CI PASSING" end'

ci-logs:
	@echo "=== Latest CI run logs ==="
	@gh run view --log $$(gh run list --limit 1 --json databaseId --jq '.[0].databaseId')

ci-runs:
	@echo "=== Recent CI runs (use 'gh run view <id>' for details) ==="
	@gh run list --limit 20

ci-branch-sync:
	@echo "=== Branch Sync Status ==="
	@echo "Triggering branch sync check..."
	@gh workflow run branch-sync-check.yml --ref main
	@echo "Check status with: gmake ci-status"

ci-fix:
	@echo "=== Checking for CI issues ==="
	@echo "1. Checking for failing workflows..."
	@gh run list --branch main --status failure --limit 5
	@echo ""
	@echo "2. Common fixes:"
	@echo "   - Missing optional tools: Update .github/workflows/ci.yml"
	@echo "   - Branch out of sync: gmake ci-branch-sync"
	@echo "   - Lint failures: gmake lint"

# Project setup
setup: setup-forge setup-hooks

setup-forge:
	@mkdir -p .forge 2>/dev/null || true
	@echo "/.forge/" >> .gitignore
	@echo "Forge directory created (git-ignored)"

setup-hooks:
	@cp tools/hooks/pre-commit .git/hooks/ 2>/dev/null || true
	@chmod +x .git/hooks/pre-commit 2>/dev/null || true
	@echo "Git hooks installed"

# Clean up
clean:
	@rm -f PROJECT-STATUS.org AGENT-STATUS.org agenda.txt todo-stats.txt
	@echo "Cleaned generated files"

# Development shortcuts
a1:
	@tmux attach -t gcf-a1

a2:
	@tmux attach -t gcf-a2

a3:
	@tmux attach -t gcf-a3

a4:
	@tmux attach -t gcf-a4

a5:
	@tmux attach -t gcf-a5

# Integration testing
test-integration:
	@echo "Running integration tests..."
	@cd experiments/000-core-tools && gmake test

# Quick status check
quick-status:
	@echo "=== Quick Status ==="
	@echo "Worktrees: $$(git worktree list | wc -l)"
	@echo "Branches: $$(git branch -a | grep feat/ | wc -l)"
	@echo "Sessions: $$(tmux ls 2>/dev/null | grep gcf- | wc -l || echo 0)"
	@echo "Commits: $$(git log --oneline | wc -l)"

# Generate all reports
reports: status
	@emacs --batch -l guile-changeflow.el \
		--eval "(guile-changeflow-export-todo-stats)" 2>/dev/null
	@echo "All reports generated"

# Development environment setup and MCP server management
dev-setup:
	@echo "=== Setting up development environment ==="
	@echo "1. Checking dependencies..."
	@[ -n "$(GUILE)" ] && echo "$(GUILE)" || echo "   Install Guile 3.0+: apt-get install guile-3.0 guile-3.0-dev (or brew install guile)"
	@command -v node || echo "   Install Node.js: https://nodejs.org/"
	@command -v jq || echo "   Install jq: apt-get install jq"
	@echo "2. Setting up directories..."
	@mkdir -p .claude logs
	@echo "3. Verifying project structure..."
	@[ -f scripts/mcp-local-server.js ] && echo "   ✅ MCP server script found" || echo "   ❌ MCP server script missing"
	@[ -f .claude/mcp_config.json ] && echo "   ✅ MCP config found" || echo "   ❌ MCP config missing"
	@echo "4. Testing environment (use 'direnv allow' for auto-setup)"

# MCP Server Management (using port 8427 - "8 24/7" watching everything!)
mcp-server:
	@echo "Starting local MCP server on $(MCP_LOCAL_URL)..."
	@mkdir -p logs
	@if curl -s $(MCP_LOCAL_URL)/health >/dev/null 2>&1; then \
		echo "⚠️  Port $(MCP_SERVER_PORT) already in use"; \
	else \
		MCP_PORT=$(MCP_SERVER_PORT) MCP_HOST=$(MCP_SERVER_HOST) nohup node scripts/mcp-local-server.js > logs/mcp-server.log 2>&1 & \
		echo "📡 MCP server starting (PID: $$!)"; \
		sleep 2; \
		curl -s $(MCP_LOCAL_URL)/health | jq . || echo "Server startup may need more time"; \
	fi

mcp-stop:
	@echo "Stopping MCP server..."
	@pkill -f "mcp-local-server.js" || echo "No MCP server process found"
	@echo "✅ MCP server stopped"

mcp-status:
	@echo "=== MCP Server Status ==="
	@if curl -s $(MCP_LOCAL_URL)/health >/dev/null 2>&1; then \
		echo "✅ MCP server running on $(MCP_LOCAL_URL)"; \
		curl -s $(MCP_LOCAL_URL)/health | jq -r '.status, .version'; \
	else \
		echo "❌ MCP server not responding on $(MCP_LOCAL_URL)"; \
	fi

# MCP Testing (needs `gmake mcp-server` first; fails on a broken endpoint)
test-mcp:
	@echo "=== Testing MCP Server at $(MCP_LOCAL_URL) ==="
	@echo "1. Health check..."
	@curl -sf $(MCP_LOCAL_URL)/health | jq -e '.status == "healthy"' >/dev/null \
		&& echo "✅ /health" || (echo "❌ /health failed (is gmake mcp-server running?)" && exit 1)
	@echo "2. Tools list..."
	@curl -sf -X POST $(MCP_LOCAL_URL)/mcp \
		-H "Content-Type: application/json" \
		-d '{"jsonrpc":"2.0","method":"tools/list","id":1}' \
		| jq -e '.result.tools | length > 0' >/dev/null \
		&& echo "✅ tools/list" || (echo "❌ tools/list failed" && exit 1)
	@echo "3. Endpoint status codes..."
	@MCP_LOCAL_URL=$(MCP_LOCAL_URL) sh scripts/check-local-endpoints.sh
	@echo "4. Running comprehensive test suite..."
	@node test/mcp-comprehensive-test.js

# Guile Testing
test-guile:
	@echo "=== Testing Guile Environment ==="
	@echo "1. Guile version..."
	@$(GUILE) --version | head -1
	@echo ""
	@echo "2. Module loading test..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (ice-9 format)) (display \"Guile modules: OK\\n\")" || \
		echo "❌ Guile module loading failed"
	@echo ""
	@echo "3. Running module test suite..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -s test/module-test-simple.scm || \
		echo "❌ Module test suite failed"

# Environment check target for .envrc
check-env:
	@echo "Checking environment..."
	@[ -n "$(GUILE)" ] && $(GUILE) -c '(exit (= 3 (string->number (major-version))))' && echo "✅ Guile 3 installed ($(GUILE))" || (echo "❌ Guile 3 missing (tried guile3, guile)" && exit 1)
	@$(GUILE) -c '(use-modules (sqlite3))' 2>/dev/null && echo "✅ guile-sqlite3 installed" || echo "⚠️  guile-sqlite3 missing: (models change-request) and (mcp server) will not load"
	@command -v node > /dev/null && echo "✅ Node.js installed" || (echo "❌ Node.js missing" && exit 1)
	@command -v npm > /dev/null && echo "✅ npm installed" || (echo "❌ npm missing" && exit 1)
	@[ -d src ] && echo "✅ src/ directory exists" || (echo "❌ src/ missing" && exit 1)
	@[ -d test ] && echo "✅ test/ directory exists" || (echo "❌ test/ missing" && exit 1)
	@[ -f scripts/mcp-local-server.js ] && echo "✅ MCP server script exists" || (echo "❌ MCP script missing" && exit 1)

# Background MCP server for .envrc
mcp-server-background:
	@mkdir -p logs
	@MCP_PORT=$(MCP_SERVER_PORT) MCP_HOST=$(MCP_SERVER_HOST) nohup node scripts/mcp-local-server.js > logs/mcp-server.log 2>&1 &
	@echo "MCP server started in background (PID: $$\!)"

# Main test target
test: test-guile test-mcp
	@echo "=== All tests completed ==="

# Build target - worker.js already in infra/cloudflare
build:
	@echo "✅ Build complete (single file already in place)"

# Deploy to Cloudflare (depends on worker.js being up to date)
deploy: build
	@echo "=== Deploying to Cloudflare Workers ==="
	@${MAKE} -C infra/cloudflare deploy
	@echo "✅ Deployment complete"

# Run the Worker in real workerd via wrangler, loopback only (needs npm install)
wrangler-dev:
	@$(MAKE) -C infra/cloudflare dev DEV_HOST=$(MCP_SERVER_HOST) DEV_PORT=$(MCP_SERVER_PORT)

deploy-staging: build
	@echo "=== Deploying to Cloudflare Workers (Staging) ==="
	@${MAKE} -C infra/cloudflare deploy-staging
	@echo "✅ Staging deployment complete"

deploy-production: build
	@echo "=== Deploying to Cloudflare Workers (Production) ==="
	@${MAKE} -C infra/cloudflare deploy-production
	@echo "✅ Production deployment complete"

# Clear GitHub Actions queue
clear-queue:
	@bash scripts/clear-gh-queue.sh

# Clear queue and deploy
clear-deploy:
	@bash scripts/clear-gh-queue.sh --deploy

# Production sanity check (old API endpoint)
check-prod-legacy:
	@echo "=== Production Sanity Check (Legacy API) ==="
	@curl -s https://api.changeflow.us/health | jq -r 'if .status == "healthy" then "✅ Production: HEALTHY" else "❌ Production: UNHEALTHY" end'
	@echo "Service: $$(curl -s https://api.changeflow.us/health | jq -r '.service')"
	@echo "Version: $$(curl -s https://api.changeflow.us/health | jq -r '.version')"
	@echo "Environment: $$(curl -s https://api.changeflow.us/health | jq -r '.environment')"

# Staging sanity check
check-staging:
	@echo "=== Staging Sanity Check ==="
	@curl -s https://guile-changeflow-staging.jasonwalsh.workers.dev/health | jq -r 'if .status == "healthy" then "✅ Staging: HEALTHY" else "❌ Staging: UNHEALTHY" end'
	@echo "Service: $$(curl -s https://guile-changeflow-staging.jasonwalsh.workers.dev/health | jq -r '.service')"
	@echo "Version: $$(curl -s https://guile-changeflow-staging.jasonwalsh.workers.dev/health | jq -r '.version')"

# Quick health check for both environments
check: check-staging check-prod-legacy check-prod
	@echo "=== All Environments Checked ==="

# OAuth Experiment Deployment
oauth-deploy:
	@echo "=== Deploying OAuth Experiment ==="
	@${MAKE} -C experiments/011-mcp-oauth-routes deploy
	@echo "✅ OAuth experiment deployed"

oauth-test:
	@echo "=== Testing OAuth Locally ==="
	@${MAKE} -C experiments/011-mcp-oauth-routes test

# Demo Data Generation
demo-data: data/demo-change-requests.json

data/demo-change-requests.json:
	@echo "🎯 Generating reproducible demo datasets..."
	@mkdir -p data
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (simulator data-export)) (generate-demo-dataset)"
	@echo "✅ Demo datasets created in data/ directory"

# Demo runners with pre-generated data
demo-quick: data/demo-quick.json
	@echo "🚀 Running 5-PR quick demo..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (simulator data-export) (simulator deployment-pipeline)) \
		          (run-demo-with-data \"data/demo-quick.json\" 5)"

demo-frontend: data/demo-frontend-only.json
	@echo "🎨 Running frontend-focused demo..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (simulator data-export) (simulator deployment-pipeline)) \
		          (run-demo-with-data \"data/demo-frontend-only.json\" 10)"

demo-backend: data/demo-backend-focus.json
	@echo "⚙️  Running backend-focused demo..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (simulator data-export) (simulator deployment-pipeline)) \
		          (run-demo-with-data \"data/demo-backend-focus.json\" 15)"

demo-infra: data/demo-infrastructure.json
	@echo "🏗️  Running infrastructure-focused demo..."
	@export GUILE_LOAD_PATH="$$PWD/src:$$GUILE_LOAD_PATH" && \
		$(GUILE) -c "(use-modules (simulator data-export) (simulator deployment-pipeline)) \
		          (run-demo-with-data \"data/demo-infrastructure.json\" 8)"

# Clean demo data
clean-demo:
	@echo "🧹 Cleaning demo data..."
	@rm -rf data/demo-*.json
	@echo "✅ Demo data cleaned"

# GitHub Actions Queue Management
kill-queue:
	@echo "🔄 Cancelling all queued GitHub Actions runs..."
	@gh run list --repo dsp-dr/guile-changeflow --status queued --json databaseId -q '.[].databaseId' | \
		xargs -I {} sh -c 'echo "Cancelling run {}..." && gh run cancel {} --repo dsp-dr/guile-changeflow'
	@echo "✅ Queue cleared"

deploy-manual:
	@echo "🚀 Triggering manual deployment..."
	@gh workflow run deploy-cloudflare.yml --repo dsp-dr/guile-changeflow --ref main
	@echo "✅ Deployment triggered - check status with: gmake deploy-status"

deploy-status:
	@echo "📊 Deployment Status:"
	@gh run list --repo dsp-dr/guile-changeflow --workflow deploy-cloudflare.yml --limit 3

# Emergency Controls (SPECULATIVE - NOT TESTED)
# ⚠️ WARNING: These commands will affect production!
emergency-shutdown:
	@echo "⚠️ EMERGENCY SHUTDOWN (SPECULATIVE COMMAND)"
	@echo "This would disable all Cloudflare Workers routes"
	@echo "Command (DO NOT RUN): wrangler dispatch-namespace disable"
	@echo "See issue #20 for implementation details"

emergency-maintenance:
	@echo "🔧 MAINTENANCE MODE (SPECULATIVE COMMAND)"
	@echo "This would deploy a maintenance worker"
	@echo "Command (DO NOT RUN): wrangler deploy infra/cloudflare/maintenance-worker.js"
	@echo "See issue #20 for implementation details"

emergency-restore:
	@echo "✅ RESTORE SERVICE (SPECULATIVE COMMAND)"
	@echo "This would restore normal operations"
	@echo "Command (DO NOT RUN): gmake deploy-production"
	@echo "See issue #20 for implementation details"

emergency-status:
	@echo "📊 CHECK EMERGENCY STATUS"
	@echo "Current production status:"
	@gmake check-prod

# Production endpoint checks
check-prod:
	@echo "🔍 Checking ChangeFlow MCP Production Endpoints"
	@echo "Landing Page:"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/: %{http_code}\n" https://mcp.changeflow.us/
	@echo "Health Check:"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/health: %{http_code}\n" https://mcp.changeflow.us/health
	@echo "MCP Legacy:"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/mcp: %{http_code}\n" https://mcp.changeflow.us/mcp
	@echo "MCP SSE (no auth):"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/v1/sse: %{http_code}\n" https://mcp.changeflow.us/v1/sse
	@echo "Favicon:"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/favicon.ico: %{http_code}\n" https://mcp.changeflow.us/favicon.ico
	@echo "OAuth:"
	@curl -s -o /dev/null -w "  https://mcp.changeflow.us/authorize: %{http_code}\n" https://mcp.changeflow.us/authorize

prod-status: check-prod
