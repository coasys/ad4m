#!/bin/bash

# Script to run multi-user test with proper setup
echo "🚀 Multi-User Test with Setup"
echo "============================="

# Function to kill any AD4M processes belonging to THIS test run (by port, not by name).
# Do NOT use pkill/killall by name — that would kill executors from other concurrent CI jobs
# running on the same machine. Each test suite uses a unique port range.
# Only a listener: `lsof -ti:<port>` also matches a client whose local port is that number.
cleanup_processes() {
    echo "🧹 Killing any existing AD4M processes on our ports..."
    # publishTestLangs.ts now uses random ports (getFreePorts) and cleans
    # up its own executor in a finally block — no fixed setup ports to kill.
    # multi-user-simple.test.ts: 15900-15902
    local port pid comm
    for port in 15900 15901 15902; do
        # lsof exits 1 when nothing listens; that must not fail the job.
        while IFS= read -r pid; do
            [ -n "$pid" ] || continue
            comm=$(ps -o comm= -p "$pid" 2>/dev/null | tr -d '[:space:]' || true)
            if kill -9 "$pid" 2>/dev/null; then
                echo "cleanup: port ${port} -> kill pid ${pid} (${comm})"
            fi
        done < <(lsof -ti "tcp:${port}" -sTCP:LISTEN 2>/dev/null || true)
    done
    sleep 1
}

# Function to clean up test directories
cleanup_directories() {
    echo "🧹 Cleaning up test directories..."
    rm -rf tst-tmp 2>/dev/null || true
    rm -rf .ad4m 2>/dev/null || true
}

# Trap to ensure cleanup on script exit
trap 'cleanup_processes; cleanup_directories' EXIT

# Step 1: Initial cleanup
cleanup_processes
cleanup_directories

echo "🧹 Cleaning testing data..."
node scripts/cleanTestingData.js

# Step 2: Prepare test environment
echo "🔧 Preparing test environment..."
echo "  - Building test languages..."
./scripts/build-test-language.sh

echo "  - Preparing test directory..."
./scripts/prepareTestDirectory.sh

echo "  - Getting builtin test languages..."
deno run --allow-all scripts/get-builtin-test-langs.js

echo "  - Injecting language language..."
pnpm run inject-language-language

echo "  - Publishing test languages..."
pnpm run publish-test-languages

echo "  - Injecting publishing agent..."
pnpm run inject-publishing-agent

echo "✅ Test environment prepared"

# Step 3: Ensure executor is killed before running test
echo "🧪 Preparing to run multi-user test..."
cleanup_processes
sleep 3

# Step 4: Run the multi-user test
echo "🧪 Running multi-user test..."
pnpm run test-multi-user-simple
TEST_EXIT_CODE=$?

if [ $TEST_EXIT_CODE -ne 0 ]; then
    echo "❌ Multi-user test failed with exit code $TEST_EXIT_CODE"
else
    echo "✅ Multi-user test with setup complete!"
fi

exit $TEST_EXIT_CODE

