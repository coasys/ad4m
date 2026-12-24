#!/usr/bin/env bash
# Every self-hosted job in the nightly-llm-e2e workflow uses one serial group.
# CircleCI still accepts the config when one job names a different group, so this
# test reads the workflow text. The build job runs it. No network.
# Run: bash scripts/ci-nightly-serial-group.test.sh
set -uo pipefail

CONFIG="$(cd "$(dirname "$0")/.." && pwd)/.circleci/config.yml"
# The exact value in .circleci/config.yml. CircleCI fills pipeline.project.slug.
GROUP='<< pipeline.project.slug >>/nightly-box'
FAILED=0
fail() { echo "  FAIL: $*"; FAILED=1; }

checked=0
while IFS=$'\t' read -r job group; do
    [ -n "$job" ] || continue
    rc="$(awk -v job="$job" '
        /^jobs:/ { in_jobs = 1; next }
        in_jobs && /^[^ ]/ { exit }
        in_jobs && $0 == "  " job ":" { in_job = 1; next }
        in_job && /^  [^ ]/ { exit }
        in_job && /^    resource_class:/ {
            sub(/^    resource_class:[[:space:]]+/, "")
            print
            exit
        }
    ' "$CONFIG")"
    case "$rc" in
        coasys/marvin|coasys/marvin-light)
            checked=$((checked + 1))
            if [ "$group" != "$GROUP" ]; then
                fail "$job (resource_class $rc) has serial-group '${group:-<none>}', want '$GROUP'"
            else
                echo "ok $job"
            fi
            ;;
        "")
            fail "$job has no resource_class in the jobs section"
            ;;
        *)
            echo "skip $job: resource_class $rc is not a self-hosted runner"
            ;;
    esac
done < <(awk '
    /^  nightly-llm-e2e:/ { in_wf = 1; next }
    in_wf && /^  [^ ]/ { exit }
    in_wf && /^    jobs:/ { in_jobs = 1; next }
    in_jobs && /^    [^ ]/ { exit }
    in_jobs && /^      - [A-Za-z0-9_-]+:?[[:space:]]*$/ {
        if (job != "") print job "\t" group
        job = $2
        sub(/:$/, "", job)
        group = ""
        next
    }
    in_jobs && job != "" && /^          serial-group: / {
        if (group != "") { group = "MULTIPLE"; next }
        group = substr($0, index($0, ": ") + 2)
        sub(/\r$/, "", group)
        sub(/[[:space:]]+$/, "", group)
    }
    END { if (job != "") print job "\t" group }
' "$CONFIG")

[ "$checked" -gt 0 ] || fail "no self-hosted job in workflow nightly-llm-e2e"
[ "$FAILED" = 0 ] && echo "ci-nightly-serial-group.test.sh: all passed ($checked jobs)"
exit "$FAILED"
