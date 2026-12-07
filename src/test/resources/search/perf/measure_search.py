#!/usr/bin/env python3
"""
PERFORMANCE TEST TOOL, NOT PRODUCTION CODE: see README.md.

Searches the modifications of uuids.txt, written by load_modifications.py, with several searches, and prints the time
of each.
"""
import argparse, json, time, urllib.error, urllib.request

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--url", default="http://localhost:5007", help="network-modification-server url (default %(default)s)")
parser.add_argument("--count", type=int, help="number of modifications to search in, the first ones of uuids.txt (default all)")
parser.add_argument("--repeat", type=int, default=3, help="searches of each kind, after a first one warming up (default %(default)s)")
args = parser.parse_args()

with open("uuids.txt") as uuids_file:
    uuids = uuids_file.read().split()[:args.count]

lines = [f"LINE_M_{i:05d}" for i in range(4000)] + [f"LINE_TAB_{t}_{i:05d}" for t in range(4) for i in range(1500)]
SEARCHES = {
    "load LOAD_M_00042": [{"equipmentType": "LOAD", "equipmentIds": ["LOAD_M_00042"]}],
    # the naming filter of the generators GEN_F_0 to GEN_F_9, created by create_filters.py
    "targetP of the naming filter": [{"equipmentType": "GENERATOR", "namingFilterIds": ["0f0f0f0f-0000-0000-0000-000000000001"], "attributes": ["targetP"]}],
    "13 equipments": [
        {"equipmentType": "LINE", "equipmentIds": ["LINE_M_00010", "LINE_M_03999", "LINE_TAB_2_00777", "LINE_C_00500", "LINE_CO_3_00002", "LINE_D_00050", "LINE_OS_00099"]},
        {"equipmentType": "TWO_WINDINGS_TRANSFORMER", "equipmentIds": ["TWT_M_01234", "TWT_TAB_0_00999", "TWT_C_00042"]},
        {"equipmentType": "GENERATOR", "equipmentIds": ["GEN_F_3", "GEN_M_00001", "GEN_CO_1_00000"]}],
    "10000 lines": [{"equipmentType": "LINE", "equipmentIds": lines}],
    "targetP of every generator": [{"equipmentType": "GENERATOR", "attributes": ["targetP"]}],
    "x of 10000 lines": [{"equipmentType": "LINE", "equipmentIds": lines, "attributes": ["x"]}],
}

def search(criteria):
    body = json.dumps({"modificationUuids": uuids, "criteria": criteria}).encode()
    request = urllib.request.Request(f"{args.url}/v1/network-modifications/search", data=body,
                                     headers={"Content-Type": "application/json"}, method="POST")
    start = time.time()
    with urllib.request.urlopen(request, timeout=3600) as response:
        results = json.loads(response.read())
    return int((time.time() - start) * 1000), len(results)

print(f"search in {len(uuids)} modifications")
for name, criteria in SEARCHES.items():
    try:
        search(criteria)
        measures = [search(criteria) for _ in range(args.repeat)]
        print(f"{name:30} {measures[0][1]:6} results   " + "  ".join(f"{ms} ms" for ms, _ in measures), flush=True)
    except urllib.error.HTTPError as e:
        print(f"{name:30} error {e.code}: {e.read().decode()[:150]}", flush=True)
