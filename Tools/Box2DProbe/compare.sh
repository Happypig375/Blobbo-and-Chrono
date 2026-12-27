#!/usr/bin/env bash
set -euo pipefail
export DOTNET_TieredCompilation=0 DOTNET_ReadyToRun=0
report="$(mktemp)"
trap 'rm -f "$report"' EXIT
failed=0
for name in Managed Bindings Hugh; do
    if ! dotnet build "$name/$name.csproj" -c Release; then
        failed=1
        continue
    fi
    echo "### $name" >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
    for trial in 1 2 3; do
        if dotnet "$name/bin/Release/net11.0/$name.dll" > "$report" 2>&1; then
            cat "$report"
            sed 's/^/    /' "$report" >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
        else
            cat "$report"
            if [[ "$name" == Hugh ]] && grep -Eq "GLIBC_2\.43.*not found" "$report"; then
                echo "::warning::HughPH package failed to load due to its glibc 2.43 dependency."
                echo "**Package failed to load** (requires glibc 2.43)." >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
            else
                echo "**Failed on trial $trial**" >> "${GITHUB_STEP_SUMMARY:-/dev/null}"
                failed=1
            fi
            break
        fi
    done
done
exit "$failed"
