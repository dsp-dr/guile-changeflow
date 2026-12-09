# Simple build target
.PHONY: build dev
build:
	@echo "✅ Worker built (single file - no build needed)"

# Run the Worker in local workerd (Miniflare), loopback only.
# wrangler is a devDependency; `npm install` at the repo root provides it.
DEV_PORT ?= 8427
DEV_HOST ?= 127.0.0.1
dev:
	npx --no-install wrangler dev --local --ip $(DEV_HOST) --port $(DEV_PORT)
