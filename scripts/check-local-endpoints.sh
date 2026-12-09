#!/bin/sh
# Usage: check PATH "STATUS [STATUS...]"
# Check the local MCP server answers each route with the status the
# post-commit hook expects from production. Exits 1 on any mismatch.
base_url="${MCP_LOCAL_URL:-http://127.0.0.1:8427}"
failures=0

check() {
    route_path="$1"
    wanted_status="$2"
    actual_status=$(curl -s -o /dev/null -w '%{http_code}' "$base_url$route_path")
    case " $wanted_status " in
        *" $actual_status "*) status_ok=1 ;;
        *) status_ok=0 ;;
    esac
    if [ "$status_ok" = 1 ]; then
        echo "   ✅ $route_path $actual_status"
    else
        echo "   ❌ $route_path $actual_status (want $wanted_status)"
        failures=1
    fi
}

check / 200
check /health 200
check /mcp 200
check /v1/sse 401
# /authorize needs GITHUB_CLIENT_ID (from .env) in the server's environment
if [ -n "$GITHUB_CLIENT_ID" ]; then
    check /authorize "200 302"
else
    echo "   ⏭️  /authorize skipped (GITHUB_CLIENT_ID unset; worker returns 500 by design)"
fi
check /oauth/authorize 302
check /.well-known/oauth-authorization-server 200
check /favicon.ico 200

exit "$failures"
