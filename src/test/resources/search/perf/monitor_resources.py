#!/usr/bin/env python3
"""
PERFORMANCE TEST TOOL, NOT PRODUCTION CODE: see README.md.

Runs a command, measure_search.py for instance, and samples meanwhile the CPU and the memory of docker containers and
local processes. Prints, for each of them, the averages and maximums while the command runs, after the ones of a few
seconds before it starts (idle).

CPU: 100 % is one core. Memory: the container memory, as docker stats gives it, or the resident memory of the processes.

Example, the network-modification-server run from its jar and the postgres of the docker compose:
    ./monitor_resources.py --process network-modification-server --container gridstudyrte-postgres-1 -- ./measure_search.py
"""
import argparse, json, os, re, subprocess, sys, threading, time

parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
parser.add_argument("--container", action="append", default=[], help="docker container to sample, repeatable")
parser.add_argument("--process", action="append", default=[], help="local processes to sample, by a part of their command line, repeatable")
parser.add_argument("--interval", type=float, default=1.0, help="seconds between 2 samples of the processes (default %(default)s)")
parser.add_argument("--idle", type=float, default=5.0, help="seconds sampled before running the command (default %(default)s)")
parser.add_argument("--csv", help="file to write all the samples to")
parser.add_argument("command", nargs=argparse.REMAINDER, help="the command to run, after --")
args = parser.parse_args()
command = args.command[1:] if args.command[:1] == ["--"] else args.command
if not command or not (args.container or args.process):
    parser.error("give at least a --container or a --process, and a command after --")

samples = []  # (time, target, phase, cpu %, memory MiB)
phase = "idle"
stop = threading.Event()
lock = threading.Lock()

last_sampled = {}

def record(target, cpu, memory):
    now = time.time()
    with lock:
        # docker stats may print a container twice in a row
        if now - last_sampled.get(target, 0) < 0.5:
            return
        last_sampled[target] = now
        samples.append((now, target, phase, cpu, memory))

UNITS = {"B": 1 / 2**20, "KiB": 1 / 2**10, "MiB": 1, "GiB": 2**10, "kB": 1e3 / 2**20, "MB": 1e6 / 2**20, "GB": 1e9 / 2**20}

def to_mib(size):
    value, unit = re.fullmatch(r"([\d.]+)\s*([A-Za-z]+)", size.strip()).groups()
    return float(value) * UNITS[unit]

def sample_containers():
    # docker stats streams a line per container about every second
    stats = subprocess.Popen(["docker", "stats", "--format", "{{json .}}", *args.container], stdout=subprocess.PIPE, text=True)
    for line in stats.stdout:
        if stop.is_set():
            break
        for found in re.findall(r"\{.*?\}", line):
            stat = json.loads(found)
            record(stat["Name"], float(stat["CPUPerc"].rstrip("%")), to_mib(stat["MemUsage"].split("/")[0]))
    stats.terminate()

TICKS = os.sysconf("SC_CLK_TCK")

def pids(pattern):
    found = subprocess.run(["pgrep", "-f", pattern], capture_output=True, text=True).stdout.split()
    return [pid for pid in found if int(pid) not in (os.getpid(), os.getppid()) and not is_monitor(pid)]

def is_monitor(pid):
    # the shell running this script holds the pattern too
    try:
        with open(f"/proc/{pid}/cmdline") as cmdline:
            return "monitor_resources" in cmdline.read()
    except FileNotFoundError:
        return True

def cpu_seconds_and_memory(pid):
    with open(f"/proc/{pid}/stat") as stat:
        fields = stat.read().rsplit(")", 1)[1].split()
    with open(f"/proc/{pid}/status") as status:
        rss_kb = next(int(line.split()[1]) for line in status if line.startswith("VmRSS:"))
    return (int(fields[11]) + int(fields[12])) / TICKS, rss_kb / 1024

def sample_processes():
    previous = {}
    while not stop.is_set():
        now = time.time()
        for pattern in args.process:
            cpu_total, memory_total = 0.0, 0.0
            for pid in pids(pattern):
                try:
                    cpu_seconds, memory = cpu_seconds_and_memory(pid)
                except (FileNotFoundError, StopIteration):
                    continue
                if pid in previous:
                    last_time, last_cpu = previous[pid]
                    cpu_total += 100 * (cpu_seconds - last_cpu) / (now - last_time)
                previous[pid] = (now, cpu_seconds)
                memory_total += memory
            record(pattern, cpu_total, memory_total)
        stop.wait(args.interval)

for pattern in args.process:
    if not pids(pattern):
        sys.exit(f"no process matching {pattern}")
threads = []
if args.container:
    threads.append(threading.Thread(target=sample_containers, daemon=True))
if args.process:
    threads.append(threading.Thread(target=sample_processes, daemon=True))
for thread in threads:
    thread.start()

time.sleep(args.idle)
phase = "run"
start = time.time()
result = subprocess.run(command)
duration = time.time() - start
stop.set()

def stats(values):
    return (sum(values) / len(values), max(values)) if values else (float("nan"), float("nan"))

print(f"\n{' '.join(command)}: {duration:.1f} s")
print(f"{'':40} {'CPU idle':>9} {'CPU avg':>9} {'CPU max':>9} {'RAM idle':>10} {'RAM avg':>10} {'RAM max':>10}")
with lock:
    targets = list(dict.fromkeys(target for _, target, _, _, _ in samples))
    for target in targets:
        idle = [s for s in samples if s[1] == target and s[2] == "idle"]
        run = [s for s in samples if s[1] == target and s[2] == "run"]
        cpu_idle, _ = stats([s[3] for s in idle[1:]] or [s[3] for s in idle])
        cpu_avg, cpu_max = stats([s[3] for s in run])
        memory_idle, _ = stats([s[4] for s in idle])
        memory_avg, memory_max = stats([s[4] for s in run])
        print(f"{target[:40]:40} {cpu_idle:8.0f}% {cpu_avg:8.0f}% {cpu_max:8.0f}% "
              f"{memory_idle:7.0f} Mo {memory_avg:7.0f} Mo {memory_max:7.0f} Mo")
    if args.csv:
        with open(args.csv, "w") as csv:
            csv.write("time,target,phase,cpu_percent,memory_mib\n")
            csv.writelines(f"{t:.1f},{target},{p},{cpu:.1f},{memory:.1f}\n" for t, target, p, cpu, memory in samples)
sys.exit(result.returncode)
