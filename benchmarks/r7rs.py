#!/usr/bin/env python3
"""Run Capy and locally installed Schemes against ecraven/r7rs-benchmarks.

Capy can also be compared with itself: each --capy-config runs Capy with its own
environment, and optionally its own executable. With --gc-stats, Capy logs every GC pause
(CAPY_GC_LOG=1) and the report shows pause counts, totals, maxima and percentiles.
"""

import argparse
import csv
import html
import math
import os
import platform
import re
import shutil
import signal
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional

import matplotlib.pyplot as plt


ROOT = Path(__file__).resolve().parent.parent
SUITE = Path(__file__).resolve().parent / "r7rs-benchmarks"
CHEZ_LIBRARIES = Path(__file__).resolve().parent / "chez-libraries"
RESULT_RE = re.compile(r"^\+!CSVLINE!\+[^,]+,([^,]+),([\d.]+)(?:,([\d.]+))?$", re.MULTILINE)
# A GC summary line of `CAPY_GC_LOG=1` (crates/capy/src/heap/logging.rs). One per pause.
GC_LINE_RE = re.compile(
    r"GC #(\d+): pause=([\d.]+)(us|ms|s), heap=([\d.]+ ?[KMGTP]?i?B) -> ([\d.]+ ?[KMGTP]?i?B)"
)
DURATION_UNITS = {"us": 1e-6, "ms": 1e-3, "s": 1.0}
SIZE_UNITS = {"B": 1, "KiB": 1 << 10, "MiB": 1 << 20, "GiB": 1 << 30, "TiB": 1 << 40, "PiB": 1 << 50}


@dataclass
class CapyConfig:
    """A Capy variant: its own name, executable and environment."""

    name: str
    capy: Path
    env: dict = field(default_factory=dict)

    @property
    def label(self):
        return f"capy:{self.name}"


@dataclass
class Pause:
    seconds: float
    heap_before: int
    heap_after: int


@dataclass
class Run:
    jiffy_seconds: float
    current_second_seconds: Optional[float]
    wall_seconds: float
    max_rss_bytes: Optional[int]
    pauses: Optional[list]  # None unless GC stats were collected


@dataclass
class Result:
    returncode: int
    stdout: str
    stderr: str
    max_rss_bytes: Optional[int]


def parse_capy_config(spec, default_capy):
    """Parse `NAME:KEY=VALUE,KEY=VALUE`. The key `capy` sets the executable."""
    name, sep, rest = spec.partition(":")
    if not name or not sep and rest:
        raise ValueError(f"bad --capy-config {spec!r}: expected NAME:KEY=VALUE,...")
    if not re.fullmatch(r"[\w.+-]+", name):
        raise ValueError(f"bad --capy-config name {name!r}")
    config = CapyConfig(name, default_capy)
    for item in filter(None, (item.strip() for item in rest.split(","))):
        key, sep, value = item.partition("=")
        if not sep:
            raise ValueError(f"bad --capy-config item {item!r}: expected KEY=VALUE")
        if key == "capy":
            config.capy = Path(value)
        else:
            config.env[key] = value
    return config


def parse_size(text):
    match = re.fullmatch(r"([\d.]+) ?([KMGTP]?i?B)", text.strip())
    if not match:
        raise ValueError(f"bad size {text!r}")
    return round(float(match.group(1)) * SIZE_UNITS[match.group(2)])


def gc_pauses(output):
    return [
        Pause(float(pause) * DURATION_UNITS[unit], parse_size(before), parse_size(after))
        for _, pause, unit, before, after in GC_LINE_RE.findall(output)
    ]


def percentile(values, fraction):
    """Nearest-rank percentile of a non-empty list."""
    ordered = sorted(values)
    return ordered[max(0, math.ceil(fraction * len(ordered)) - 1)]


def run_measured(command, cwd, input_text, timeout, env=None):
    """Run `command` like subprocess.run, and also return its peak resident set size.

    The child is reaped with os.wait4 to read its own rusage: RUSAGE_CHILDREN would give the
    maximum over every child so far. The figure covers the descendants the child waited for,
    so for `./bench` it includes the compiler.
    """
    process = subprocess.Popen(
        command,
        cwd=cwd,
        env=env,
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    outputs = {}

    def read(name, stream):
        outputs[name] = stream.read()

    def write():
        try:
            process.stdin.write(input_text)
            process.stdin.close()
        except BrokenPipeError:
            pass

    threads = [
        threading.Thread(target=read, args=("stdout", process.stdout)),
        threading.Thread(target=read, args=("stderr", process.stderr)),
        threading.Thread(target=write),
    ]
    for thread in threads:
        thread.daemon = True
        thread.start()
    timed_out = threading.Event()

    def kill():
        timed_out.set()
        try:
            os.killpg(process.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

    timer = threading.Timer(timeout, kill)
    timer.start()
    try:
        _, status, usage = os.wait4(process.pid, 0)
    finally:
        timer.cancel()
    process.returncode = os.waitstatus_to_exitcode(status)
    for thread in threads:
        thread.join()
    if timed_out.is_set():
        raise subprocess.TimeoutExpired(command, timeout)
    # ru_maxrss is in bytes on macOS and in KiB on Linux.
    max_rss = usage.ru_maxrss if sys.platform == "darwin" else usage.ru_maxrss * 1024
    return Result(process.returncode, outputs.get("stdout", ""), outputs.get("stderr", ""), max_rss)


def patch_common_timing(text):
    """Emit the raw (current-second) delta alongside the jiffy timing on CSV lines.

    The harness concatenates src/common.scm into every generated benchmark
    program (both the Capy path and the upstream ./bench path share this
    file), so patching it here covers Capy and Chez alike. The precise
    (unrounded) (- t1 t0) is used rather than the rounded secs2 shown to
    humans, so sub-millisecond runs still report a nonzero value. It is
    wrapped in inexact so implementations with exact rationals (e.g. Chez's
    shim, whose fractional time is an exact ratio) still print decimals.
    """
    old = '               (display secs)\n               (newline)'
    new = '               (display secs)\n               (display ",")\n               (display (inexact (- t1 t0)))\n               (newline)'
    if text.count(old) != 1:
        raise ValueError("common.scm CSV emission not found exactly once")
    return text.replace(old, new)


def patch_chez_time_shim(text):
    """Give Chez's (scheme time) shim fractional (current-second) precision.

    Uses Chez's native (current-time)/(time-second)/(time-nanosecond), read
    once per call. Previously current-second returned whole integer seconds,
    which made the (current-second) delta useless; current-jiffy is fixed
    alongside it since it was defined in terms of current-second.
    """
    old_second = "  (define (current-second)\n    (time-second (current-time)))"
    new_second = (
        "  (define (current-second)\n"
        "    (let ((t (current-time)))\n"
        "      (+ (time-second t) (/ (time-nanosecond t) 1000000000))))"
    )
    old_jiffy = "  (define (current-jiffy)\n    (+ (current-second) (/ (time-nanosecond (current-time)) 1000000000)))"
    new_jiffy = (
        "  (define (current-jiffy)\n"
        "    (let ((t (current-time)))\n"
        "      (+ (time-second t) (/ (time-nanosecond t) 1000000000))))"
    )
    if text.count(old_second) != 1 or text.count(old_jiffy) != 1:
        raise ValueError("chez time.sls shim does not match the expected shape")
    return text.replace(old_second, new_second).replace(old_jiffy, new_jiffy)
IMPLEMENTATIONS = {
    "capy": ("capy",),
    "chez": ("chez",),
    "chibi": ("chibi-scheme",),
    "chicken": ("chicken-csc",),
    "gambitc": ("gsc",),
    "gauche": ("gosh",),
    "guile": ("guile",),
    "kawa": ("kawa",),
    "mit": ("mit-scheme",),
    "petite-chez": ("petite",),
    "racket": ("racket", "raco"),
    "sagittarius": ("sagittarius",),
}


def benchmark_sources(suite, names):
    names = [name for names in names for name in names.split(",")]
    sources = {
        source.stem: source
        for source in suite.joinpath("src").glob("*.scm")
        if "(define (run-benchmark)" in source.read_text()
    }
    missing = sorted(set(names) - sources.keys())
    if missing:
        raise ValueError(f"unknown benchmark(s): {', '.join(missing)}")
    return [sources[name] for name in names] if names else sorted(sources.values())


def run_capy(config, suite, source, timeout, gc_stats):
    input_file = suite / "inputs" / f"{source.stem}.input"
    program = suite / "capy" / source.name
    if not program.exists():
        program.parent.mkdir(exist_ok=True)
        program.write_text(
            source.read_text()
            + (suite / "src" / "common.scm").read_text()
            + '\n(define (this-scheme-implementation-name) "capy")\n'
            + (suite / "src" / "common-postlude.scm").read_text()
        )

    env = {**os.environ, **config.env}
    if gc_stats:
        env["CAPY_GC_LOG"] = "1"
    return run_measured(
        [str(config.capy), "-s", str(program)], suite, input_file.read_text(), timeout, env
    )


def run_upstream(implementation, suite, source, timeout):
    return run_measured(["./bench", "-r", "1", implementation, source.stem], suite, "", timeout)


def elapsed_seconds(result, implementation, source):
    """Return (jiffy_seconds, current_second_seconds_or_None) from the CSV line."""
    output = result.stdout + result.stderr
    if result.returncode:
        raise RuntimeError(f"{implementation} {source.stem} failed:\n{output}")
    matches = RESULT_RE.findall(output)
    if not matches:
        raise RuntimeError(f"{implementation} {source.stem} produced no timing:\n{output}")
    _, jiffy_seconds, current_second_seconds = matches[-1]
    return (
        float(jiffy_seconds),
        float(current_second_seconds) if current_second_seconds else None,
    )


def write_plot(samples, output, metric=lambda run: run.jiffy_seconds,
               xlabel="time (seconds; lower is better)", title="R7RS benchmarks"):
    """Plot the mean of `metric` over the runs, per benchmark and implementation. Runs where
    `metric` is None are left out."""
    values = {
        implementation: {
            benchmark: [value for value in map(metric, runs) if value is not None]
            for benchmark, runs in implementation_samples.items()
        }
        for implementation, implementation_samples in samples.items()
    }
    values = {
        implementation: {benchmark: v for benchmark, v in benchmarks.items() if v}
        for implementation, benchmarks in values.items()
    }
    values = {implementation: benchmarks for implementation, benchmarks in values.items() if benchmarks}
    if not values:
        return False
    implementations = sorted(values)
    benchmarks = sorted(
        {benchmark for implementation_values in values.values() for benchmark in implementation_values},
        key=lambda benchmark: min(
            statistics.mean(implementation_values[benchmark])
            for implementation_values in values.values()
            if benchmark in implementation_values
        ),
    )
    height = max(5, len(benchmarks) * (0.28 * len(implementations) + 0.15))
    figure, axis = plt.subplots(figsize=(12, height))
    bar_height = 0.8 / len(implementations)

    for index, implementation in enumerate(implementations):
        positions = []
        means = []
        deviations = []
        for position, benchmark in enumerate(benchmarks):
            points = values[implementation].get(benchmark)
            if not points:
                continue
            positions.append(position + index * bar_height)
            means.append(statistics.mean(points))
            deviations.append(statistics.stdev(points) if len(points) > 1 else 0)
        axis.barh(positions, means, bar_height, xerr=deviations, capsize=2, label=implementation)

    axis.set_yticks(
        [position + bar_height * (len(implementations) - 1) / 2 for position in range(len(benchmarks))],
        benchmarks,
    )
    axis.invert_yaxis()
    axis.set_xscale("log")
    axis.set_xlabel(xlabel)
    axis.set_title(title)
    axis.grid(axis="x", linestyle="--", alpha=0.4)
    axis.legend()
    figure.tight_layout()
    figure.savefig(output, dpi=150)
    plt.close(figure)
    return True


def max_pause(run):
    return max((pause.seconds for pause in run.pauses), default=0.0) if run.pauses is not None else None


def machine_specs(capy, capy_configs):
    cpu = platform.processor() or platform.machine()
    memory = "unknown"
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                cpu = line.split(":", 1)[1].strip()
                break
        for line in Path("/proc/meminfo").read_text().splitlines():
            if line.startswith("MemTotal:"):
                memory = f"{int(line.split()[1]) / 1024 / 1024:.1f} GiB"
                break
    except OSError:
        pass
    return [
        ("Operating system", platform.platform()),
        ("CPU", cpu),
        ("Logical CPUs", str(os.cpu_count())),
        ("Memory", memory),
        ("Python", platform.python_version()),
        ("Capy executable", str(capy)),
    ] + [
        (
            f"Capy config {config.name}",
            " ".join([str(config.capy)] + [f"{key}={value}" for key, value in config.env.items()]),
        )
        for config in capy_configs
    ]


def format_bytes(count):
    if count is None:
        return "n/a"
    for unit in ("B", "KiB", "MiB", "GiB"):
        if count < 1024 or unit == "GiB":
            return f"{count:.0f} {unit}" if unit == "B" else f"{count:.1f} {unit}"
        count /= 1024


def format_ms(seconds):
    return "n/a" if seconds is None else f"{seconds * 1000:.3f}"


def gc_summary(runs):
    """Pause statistics over every pause of `runs`, or None without GC stats."""
    if any(run.pauses is None for run in runs):
        return None
    pauses = [pause.seconds for run in runs for pause in run.pauses]
    return {
        "gcs_per_run": statistics.mean(len(run.pauses) for run in runs),
        "total_per_run": statistics.mean(sum(p.seconds for p in run.pauses) for run in runs),
        "max": max(pauses, default=None),
        "p50": percentile(pauses, 0.50) if pauses else None,
        "p99": percentile(pauses, 0.99) if pauses else None,
        "heap_peak": max((p.heap_before for run in runs for p in run.pauses), default=None),
    }


def write_report(samples, failures, specs, output, plots):
    rows = []
    gc_rows = []
    for implementation, implementation_samples in sorted(samples.items()):
        for benchmark, times in sorted(implementation_samples.items()):
            jiffies = [run.jiffy_seconds for run in times]
            current_seconds = [run.current_second_seconds for run in times if run.current_second_seconds is not None]
            walls = [run.wall_seconds for run in times]
            rss = [run.max_rss_bytes for run in times if run.max_rss_bytes is not None]
            deviation = statistics.stdev(jiffies) if len(jiffies) > 1 else 0
            current_second_mean = (
                f"{statistics.mean(current_seconds):.6f}" if current_seconds else "n/a"
            )
            rows.append(
                "<tr>"
                f"<td>{html.escape(implementation)}</td>"
                f"<td>{html.escape(benchmark)}</td>"
                f"<td>{statistics.mean(jiffies):.6f}</td>"
                f"<td>{deviation:.6f}</td>"
                f"<td>{current_second_mean}</td>"
                f"<td>{statistics.mean(walls):.6f}</td>"
                f"<td>{format_bytes(max(rss) if rss else None)}</td>"
                f"<td>{len(times)}</td>"
                "</tr>"
            )
            summary = gc_summary(times)
            if summary is not None:
                gc_rows.append(
                    "<tr>"
                    f"<td>{html.escape(implementation)}</td>"
                    f"<td>{html.escape(benchmark)}</td>"
                    f"<td>{summary['gcs_per_run']:.1f}</td>"
                    f"<td>{format_ms(summary['total_per_run'])}</td>"
                    f"<td>{format_ms(summary['p50'])}</td>"
                    f"<td>{format_ms(summary['p99'])}</td>"
                    f"<td>{format_ms(summary['max'])}</td>"
                    f"<td>{format_bytes(summary['heap_peak'])}</td>"
                    "</tr>"
                )
    failed_rows = [
        "<tr>"
        f"<td>{html.escape(implementation)}</td>"
        f"<td>{html.escape(benchmark)}</td>"
        f"<td>{html.escape(error)}</td>"
        "</tr>"
        for implementation, benchmark, error in failures
    ]
    spec_rows = "".join(
        f"<tr><th>{html.escape(name)}</th><td>{html.escape(value)}</td></tr>"
        for name, value in specs
    )
    images = "".join(
        f"<img src=\"{html.escape(os.path.relpath(plot, output.parent))}\" alt=\"{html.escape(alt)}\">"
        for plot, alt in plots
    )
    output.write_text(
        "<!doctype html><html><head><meta charset=\"utf-8\">"
        "<title>R7RS benchmark report</title>"
        "<style>body{font:16px system-ui,sans-serif;margin:2rem;max-width:1200px}"
        "table{border-collapse:collapse;margin:1rem 0}th,td{border:1px solid #bbb;padding:.4rem .6rem;text-align:left}"
        "th{background:#eee}img{max-width:100%;height:auto}</style></head><body>"
        "<h1>R7RS benchmark report</h1><h2>Machine</h2><table>"
        f"{spec_rows}</table><h2>Plots</h2>{images}"
        "<h2>Results</h2><table><tr><th>Implementation</th><th>Benchmark</th>"
        "<th>Mean jiffy seconds</th><th>Std. dev. seconds</th>"
        "<th>Mean (current-second) seconds</th><th>Mean wall seconds</th>"
        "<th>Peak RSS (max of runs)</th><th>Runs</th></tr>"
        f"{''.join(rows)}</table>"
        "<p>Peak RSS is the resident set size of the process; for implementations run through "
        "<code>./bench</code> it includes the compiler.</p>"
        + (
            "<h2>GC pauses</h2><p>Over every pause of every run, from Capy's GC log: a pause "
            "runs from stopping the mutators to resuming them. Times in milliseconds.</p>"
            "<table><tr><th>Implementation</th><th>Benchmark</th><th>GCs per run</th>"
            "<th>Total pause per run</th><th>p50</th><th>p99</th><th>Max</th>"
            "<th>Peak heap before a GC</th></tr>"
            f"{''.join(gc_rows)}</table>"
            if gc_rows
            else ""
        )
        + (
            "<h2>Failures</h2><table><tr><th>Implementation</th><th>Benchmark</th><th>Error</th></tr>"
            f"{''.join(failed_rows)}</table>"
            if failed_rows
            else ""
        )
        + "</body></html>"
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--benchmark", action="append", default=[], help="benchmark to run; repeatable (default: all)")
    parser.add_argument("--implementation", action="append", default=[], help="Scheme to run; repeatable or comma-separated (default: installed implementations)")
    parser.add_argument("--capy", type=Path, default="capy", help="Capy executable")
    parser.add_argument(
        "--capy-config",
        action="append",
        default=[],
        metavar="NAME:KEY=VALUE,...",
        help="run Capy as implementation capy:NAME with these environment variables; the key "
        "`capy` sets its executable (default --capy). Repeatable. Without --implementation, only "
        "the configs run. Example: --capy-config ims:MMTK_PLAN=IncrementalMarkSweep",
    )
    parser.add_argument(
        "--gc-stats",
        action="store_true",
        help="collect Capy GC pauses (sets CAPY_GC_LOG=1, which also makes MMTk count live "
        "bytes in every GC, a small overhead)",
    )
    parser.add_argument("--pauses-csv", type=Path, default=ROOT / "benchmarks" / "r7rs-pauses.csv", help="every GC pause, with --gc-stats")
    parser.add_argument("--runs", type=int, default=5, help="timed runs per benchmark (default: 5)")
    parser.add_argument("--timeout", type=int, default=300, help="per-run timeout in seconds (default: 300)")
    parser.add_argument("--csv", type=Path, default=ROOT / "benchmarks" / "r7rs-results.csv", help="raw result CSV")
    parser.add_argument("--output", type=Path, default=ROOT / "benchmarks" / "r7rs-benchmark.png", help="output plot path")
    parser.add_argument("--report", type=Path, default=ROOT / "benchmarks" / "r7rs-report.html", help="HTML report path")
    parser.add_argument("--self-test", action="store_true", help="check the result parser")
    args = parser.parse_args()

    if args.self_test:
        assert RESULT_RE.search("+!CSVLINE!+capy,fib:40:5,1.234567")
        match = RESULT_RE.search("+!CSVLINE!+capy,fib:40:5,1.234567,1.234500")
        assert match and match.groups() == ("fib:40:5", "1.234567", "1.234500")
        patched = patch_common_timing(
            '               (display secs)\n               (newline)'
        )
        assert "(display (inexact (- t1 t0)))" in patched
        chez_shim = patch_chez_time_shim(
            "  (define (current-second)\n    (time-second (current-time)))"
            "\n  (define (current-jiffy)\n    (+ (current-second) (/ (time-nanosecond (current-time)) 1000000000)))"
        )
        assert "(time-second t)" in chez_shim and "(time-nanosecond t)" in chez_shim
        pauses = gc_pauses(
            ";; INFO(capy::gc): GC #1: pause=812.50us, heap=1.50MiB -> 512 B, freed=1.50MiB, free=2.00GiB, total=2.00GiB\n"
            ";; INFO(capy::gc): GC space ms: live=1 B, used=2 B (1 pages, 50.0% live)\n"
            ";; INFO(capy::gc): GC #2: pause=1.25s, heap=3.00GiB -> 1.00KiB, freed=3.00GiB, free=1 B, total=3.00GiB"
        )
        assert pauses == [
            Pause(812.5e-6, 3 << 19, 512),
            Pause(1.25, 3 << 30, 1024),
        ], pauses
        assert percentile([3, 1, 2, 4], 0.5) == 2 and percentile([3, 1, 2, 4], 0.99) == 4
        config = parse_capy_config("cs:capy=/x/capy,A=1,B=two", Path("capy"))
        assert (config.label, config.capy, config.env) == ("capy:cs", Path("/x/capy"), {"A": "1", "B": "two"})
        result = run_measured([sys.executable, "-c", "import sys; print(sys.stdin.read().upper())"], None, "hi", 30)
        assert result.returncode == 0 and result.stdout == "HI\n" and result.max_rss_bytes > 0
        print("self-test passed")
        return
    if args.runs < 1 or args.timeout < 1:
        parser.error("--runs and --timeout must be positive")
    if not SUITE.joinpath("bench").is_file():
        parser.error(f"R7RS submodule is not initialized: {SUITE}")

    try:
        capy_configs = [parse_capy_config(spec, args.capy) for spec in args.capy_config]
    except ValueError as error:
        parser.error(str(error))
    duplicates = sorted({c.name for c in capy_configs if [d.name for d in capy_configs].count(c.name) > 1})
    if duplicates:
        parser.error(f"duplicate --capy-config name(s): {', '.join(duplicates)}")
    implementations = [name for names in args.implementation for name in names.split(",")]
    unknown_implementations = sorted(set(implementations) - IMPLEMENTATIONS.keys())
    if unknown_implementations:
        parser.error(f"unknown implementation(s): {', '.join(unknown_implementations)}")
    if not implementations and not capy_configs:
        implementations = [
            name for name, commands in IMPLEMENTATIONS.items() if name == "capy" or all(shutil.which(command) for command in commands)
        ]
    if "capy" in implementations and not args.capy.is_file():
        parser.error(f"Capy executable not found: {args.capy}")
    for config in capy_configs:
        if not config.capy.is_file():
            parser.error(f"Capy executable of config {config.name} not found: {config.capy}")
        config.capy = config.capy.resolve()
    args.capy = args.capy.resolve()
    # Every Capy run goes through a config; plain `capy` is the default one.
    configs = {config.label: config for config in capy_configs}
    if "capy" in implementations:
        configs["capy"] = CapyConfig("capy", args.capy)
    runners = [name for name in implementations if name != "capy"]
    labels = (["capy"] if "capy" in implementations else []) + [c.label for c in capy_configs] + runners
    samples = {label: {} for label in labels}
    failures = []

    with tempfile.TemporaryDirectory(prefix="r7rs-benchmarks-") as directory:
        suite = Path(directory) / "suite"
        shutil.copytree(SUITE, suite, ignore=shutil.ignore_patterns("results.*", "all.csv", "out"))
        # cat, tail and slatex write their results here; the upstream tree does not ship it
        (suite / "outputs").mkdir(exist_ok=True)
        if "chez" in runners:
            shutil.copytree(CHEZ_LIBRARIES, suite / "chez-libraries")
            bench = suite / "bench"
            bench.write_text(
                bench.read_text().replace("/home/nex/scheme/chez", str(suite / "chez-libraries"))
            )
            shim = suite / "chez-libraries" / "scheme" / "time.sls"
            shim.write_text(patch_chez_time_shim(shim.read_text()))
        common = suite / "src" / "common.scm"
        common.write_text(patch_common_timing(common.read_text()))
        for source in benchmark_sources(suite, args.benchmark):
            print(f"{source.stem}:", flush=True)
            for implementation in labels:
                times = []
                print(f"  {implementation}:", flush=True)
                config = configs.get(implementation)

                for run in range(args.runs):
                    print(f"    run {run + 1}/{args.runs}...", end="", flush=True)
                    try:
                        wall_start = time.monotonic()
                        result = (
                            run_capy(config, suite, source, args.timeout, args.gc_stats)
                            if config
                            else run_upstream(implementation, suite, source, args.timeout)
                        )
                        wall_seconds = time.monotonic() - wall_start
                        jiffy_seconds, current_second_seconds = elapsed_seconds(result, implementation, source)
                    except (OSError, RuntimeError, subprocess.TimeoutExpired) as error:
                        print(f" FAILED: {error}", file=sys.stderr)
                        lines = [line.strip() for line in str(error).splitlines() if line.strip()]
                        summary = next((line for line in lines if line.startswith("Exception:")), lines[0])
                        failures.append((implementation, source.stem, summary))
                        break
                    pauses = gc_pauses(result.stdout + result.stderr) if config and args.gc_stats else None
                    times.append(Run(jiffy_seconds, current_second_seconds, wall_seconds, result.max_rss_bytes, pauses))
                    extra = [f"wall {wall_seconds:.6f}s"]
                    if current_second_seconds is not None:
                        extra.insert(0, f"current-second {current_second_seconds:.6f}s")
                    if result.max_rss_bytes is not None:
                        extra.append(f"rss {format_bytes(result.max_rss_bytes)}")
                    if pauses is not None:
                        extra.append(
                            f"{len(pauses)} GCs, pause total {format_ms(sum(p.seconds for p in pauses))}ms "
                            f"max {format_ms(max((p.seconds for p in pauses), default=0.0))}ms"
                        )
                    print(f" {jiffy_seconds:.6f}s ({', '.join(extra)})")
                if times:
                    samples[implementation][source.stem] = times
                    jiffies = [run.jiffy_seconds for run in times]
                    deviation = statistics.stdev(jiffies) if len(jiffies) > 1 else 0
                    print(f"    mean {statistics.mean(jiffies):.6f}s (std {deviation:.6f}s)")

    samples = {implementation: times for implementation, times in samples.items() if times}
    if not samples:
        print("no successful runs", file=sys.stderr)
        return 1

    args.csv.parent.mkdir(parents=True, exist_ok=True)
    with args.csv.open("w", newline="") as file:
        writer = csv.writer(file)
        writer.writerow(
            [
                "implementation", "benchmark", "run", "seconds", "seconds_current_second", "seconds_wall",
                "max_rss_bytes", "gc_count", "gc_pause_total_seconds", "gc_pause_max_seconds",
            ]
        )
        for implementation, implementation_samples in samples.items():
            for benchmark, times in implementation_samples.items():
                writer.writerows(
                    (
                        implementation,
                        benchmark,
                        index + 1,
                        f"{run.jiffy_seconds:.6f}",
                        f"{run.current_second_seconds:.6f}" if run.current_second_seconds is not None else "",
                        f"{run.wall_seconds:.6f}",
                        run.max_rss_bytes if run.max_rss_bytes is not None else "",
                        len(run.pauses) if run.pauses is not None else "",
                        f"{sum(p.seconds for p in run.pauses):.6f}" if run.pauses is not None else "",
                        f"{max_pause(run):.6f}" if run.pauses is not None else "",
                    )
                    for index, run in enumerate(times)
                )
    written = [args.csv]

    if args.gc_stats:
        args.pauses_csv.parent.mkdir(parents=True, exist_ok=True)
        with args.pauses_csv.open("w", newline="") as file:
            writer = csv.writer(file)
            writer.writerow(["implementation", "benchmark", "run", "gc", "pause_seconds", "heap_before_bytes", "heap_after_bytes"])
            for implementation, implementation_samples in samples.items():
                for benchmark, times in implementation_samples.items():
                    for index, run in enumerate(times):
                        for gc, pause in enumerate(run.pauses or []):
                            writer.writerow(
                                [implementation, benchmark, index + 1, gc + 1, f"{pause.seconds:.6f}", pause.heap_before, pause.heap_after]
                            )
        written.append(args.pauses_csv)

    args.output.parent.mkdir(parents=True, exist_ok=True)
    plots = []
    if write_plot(samples, args.output):
        plots.append((args.output, "R7RS benchmark times"))
    extra_plots = [
        ("rss", lambda run: run.max_rss_bytes / (1 << 20) if run.max_rss_bytes is not None else None,
         "peak RSS (MiB; lower is better)", "Peak resident set size"),
        ("max-pause", lambda run: max_pause(run) * 1000 if run.pauses else None,
         "max GC pause (ms; lower is better)", "Longest GC pause per run"),
        ("pause-total", lambda run: sum(p.seconds for p in run.pauses) * 1000 if run.pauses else None,
         "total GC pause (ms; lower is better)", "Total GC pause time per run"),
    ]
    for suffix, metric, xlabel, title in extra_plots:
        path = args.output.with_name(f"{args.output.stem}-{suffix}{args.output.suffix}")
        if write_plot(samples, path, metric, xlabel, title):
            plots.append((path, title))
    written += [path for path, _ in plots]
    args.report.parent.mkdir(parents=True, exist_ok=True)
    write_report(samples, failures, machine_specs(args.capy, capy_configs), args.report, plots)
    written.append(args.report)
    for path in written:
        print(f"wrote {path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
