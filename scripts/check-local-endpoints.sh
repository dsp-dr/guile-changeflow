#!/bin/sh
# Usage: check PATH "STATUS [STATUS...]"
# Check the local MCP server answers each route with the status the
# post-commit hook expects from production. Exits 1 on any mismatch.
# CHECK_BASE_URL points it elsewhere, e.g. production (gmake check-prod).
base_url="${CHECK_BASE_URL:-${MCP_LOCAL_URL:-http://127.0.0.1:8427}}"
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

check_post_unauthenticated() {
    route_path="$1"
    wanted_status="$2"
    actual_status=$(curl -s -o /dev/null -w '%{http_code}' -X POST \
        -H 'Content-Type: application/json' \
        -d '{"jsonrpc":"2.0","id":1,"method":"tools/list"}' "$base_url$route_path")
    if [ "$actual_status" = "$wanted_status" ]; then
        echo "   ✅ POST $route_path without token $actual_status"
    else
        echo "   ❌ POST $route_path without token $actual_status (want $wanted_status)"
        failures=1
    fi
}

check / 200
check /health 200
check /mcp 200
check_post_unauthenticated /mcp 401

# Registration needs TOKEN_SIGNING_KEY; without it claude.ai cannot connect,
# though every GET above still looks healthy. Stateless: nothing is stored.
register_status=$(curl -s -o /dev/null -w '%{http_code}' -X POST \
    -H 'Content-Type: application/json' \
    -d '{"client_name":"endpoint-check","redirect_uris":["https://claude.ai/api/mcp/auth_callback"]}' \
    "$base_url/register")
if [ "$register_status" = 201 ]; then
    echo "   ✅ POST /register $register_status"
else
    echo "   ❌ POST /register $register_status (want 201; is TOKEN_SIGNING_KEY set?)"
    failures=1
fi
check /v1/sse 401
check /authorize "200 302"
check /oauth/authorize 302
check /.well-known/oauth-authorization-server 200
check /favicon.ico 200

exit "$failures"
