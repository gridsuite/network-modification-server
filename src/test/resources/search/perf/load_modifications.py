#!/usr/bin/env python3
"""
PERFORMANCE TEST TOOL, NOT PRODUCTION CODE: see README.md.

Creates the modifications of large-dataset.json.gz on a network-modification-server, --runs times.

Each run creates the 9533 modifications of the file in a new group, and appends their uuids to uuids.txt, read by
measure_search.py.
"""
import argparse, gzip, json, time, uuid, urllib.request
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--url", default="http://localhost:5007", help="network-modification-server url (default %(default)s)")
parser.add_argument("--runs", type=int, default=1, help="number of times the file is created (default %(default)s)")
args = parser.parse_args()

dataset = Path(__file__).resolve().parent / "large-dataset.json.gz"
bodies = [json.dumps({"first": modification, "second": []}).encode() for modification in json.load(gzip.open(dataset))]

def create(group, body):
    request = urllib.request.Request(f"{args.url}/v1/network-modifications?groupUuid={group}", data=body,
                                     headers={"Content-Type": "application/json"}, method="POST")
    with urllib.request.urlopen(request, timeout=300) as response:
        return json.loads(response.read())["modificationUuids"]

with ThreadPoolExecutor(8) as executor, open("uuids.txt", "a") as uuids_file:
    for run in range(1, args.runs + 1):
        start = time.time()
        group = uuid.uuid4()
        # the first modification creates the group: alone, so that it is not created twice
        created = [create(group, bodies[0])] + list(executor.map(lambda body: create(group, body), bodies[1:]))
        uuids_file.writelines(u + "\n" for uuids in created for u in uuids)
        uuids_file.flush()
        print(f"run {run}/{args.runs}: {len(bodies)} modifications created in {time.time() - start:.1f} s", flush=True)
