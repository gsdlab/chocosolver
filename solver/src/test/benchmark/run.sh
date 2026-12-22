#!/bin/bash
# Native Java Choco strategy benchmark; see README.md for workload semantics.
# Usage: run.sh <dir with .cfr models> [strategy...]
set -eo pipefail

if [ $# -lt 1 ] || [ ! -d "$1" ]; then
    echo "Usage: $0 <dir with .cfr models> [strategy...]" >&2
    exit 2
fi
# Resolve before changing directory; read in place so relative imports still work.
models_src=$(cd -- "$1" && pwd)
shift
strategies=("$@")
if [ ${#strategies[@]} -eq 0 ]; then
    strategies=(minDomLB domOverWDeg domOverWDegRef activityBased conflictHistory
                failureRateBased failureLengthBased pickOnDom)
fi
shopt -s nullglob
models=("$models_src"/*.cfr)
if [ ${#models[@]} -eq 0 ]; then
    echo "No .cfr models in $models_src" >&2
    exit 2
fi
# GNU timeout is called gtimeout on some macOS installations.
if command -v timeout >/dev/null; then
    timer=timeout
elif command -v gtimeout >/dev/null; then
    timer=gtimeout
else
    echo "GNU timeout (or gtimeout) is required" >&2
    exit 2
fi
cd "$(dirname "$0")/../../.."
out=target/benchmark
mkdir -p "$out/results" "$out/logs"
rm -f "$out/results/"*.csv "$out/logs/"*.log

# Build reactor dependencies from this checkout, without installing them globally.
mvn -f ../pom.xml -pl solver -am -B -q -DskipTests package org.apache.maven.plugins:maven-dependency-plugin:3.7.0:build-classpath \
    -Dmdep.outputFile=target/benchmark/classpath.txt
classpath=target/classes:target/test-classes:$(cat "$out/classpath.txt")
benchmark=(java -Xss64m -cp "$classpath" org.clafer.compiler.StrategyBenchmark)

available=$("${benchmark[@]}" --strategies)
for strategy in "${strategies[@]}"; do
    if ! printf '%s\n' "$available" | grep -Fxq -- "$strategy"; then
        echo "Unknown strategy: $strategy" >&2
        exit 2
    fi
done

optimization=()
for cfr in "${models[@]}"; do
    name=$(basename -- "$cfr" .cfr)
    if kind=$("$timer" -k 5s 60s "${benchmark[@]}" --classify "$cfr" 2>"$out/logs/classify.$name.log"); then
        case "$kind" in
            optimization) optimization+=("$cfr");;
            satisfaction) ;;
            *) echo "Unexpected classification for $cfr: $kind" >&2; exit 1;;
        esac
    else
        echo "Cannot classify $cfr; workloads A/B will record its failure (see logs)." >&2
    fi
done
echo "${#models[@]} models, ${#optimization[@]} with objectives"

# One JVM per model, with an untimed warm-up and a separate timed run.
bench() {
    local strategy=$1 workload=$2 n=$3 limit=$4 mode=$5
    shift 5
    local csv="$out/results/$workload.$strategy.csv"
    local cfr name output row code status quoted
    local extra=()
    if [ -n "$mode" ]; then extra=("$mode"); fi
    : > "$csv"
    for cfr in "$@"; do
        name=$(basename -- "$cfr" .cfr)
        if output=$("$timer" -k 5s "$(( limit * 3 / 1000 + 10 ))s" "${benchmark[@]}" \
            "${extra[@]}" "$strategy" "$n" "$limit" "$cfr" 2>"$out/logs/$workload.$strategy.$name.log"); then
            row=$(printf '%s\n' "$output" | tail -n 1)
            if [ -z "$row" ] || [[ "$row" == model,strategy,status,* ]]; then
                echo "Missing benchmark result for $cfr" >&2
                return 1
            fi
        else
            code=$?
            status=error
            if [ "$code" -eq 124 ] || [ "$code" -eq 137 ]; then status=killed; fi
            quoted=${name//\"/\"\"}
            row="\"$quoted\",$strategy,$status,0,0,0,0,process-$code"
        fi
        printf '%s\n' "$row" >> "$csv"
    done
}

workload() {
    local name=$1 n=$2 limit=$3 mode=$4
    shift 4
    [ $# -gt 0 ] || return 0
    local strategy pid failed=0
    local pids=()
    for strategy in "${strategies[@]}"; do
        bench "$strategy" "$name" "$n" "$limit" "$mode" "$@" &
        pids+=("$!")
    done
    for pid in "${pids[@]}"; do
        wait "$pid" || failed=1
    done
    [ "$failed" -eq 0 ] || return 1
    echo "workload $name done"
}

workload A 10 10000 "" "${models[@]}"
workload B 100000 30000 --exhaustive "${models[@]}"
workload C 100000 60000 --exhaustive "${optimization[@]}"
