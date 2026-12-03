#!/usr/bin/env python3
"""
PERFORMANCE TEST TOOL, NOT PRODUCTION CODE: see README.md.

Creates in a filter-server the 3 filters the modifications of large-dataset.json.gz use, with their
uuids: a naming filter of the generators GEN_F_0 to GEN_F_9, a filter on criteria of the generators, and one of the
loads. The filters already there are left as they are.
"""
import argparse, json, urllib.error, urllib.request

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--url", default="http://localhost:5027", help="filter-server url (default %(default)s)")
args = parser.parse_args()

def id_begins_with(equipment_type, prefix):
    return {"type": "EXPERT", "equipmentType": equipment_type, "rules": {"dataType": "COMBINATOR", "combinator": "AND", "rules": [
        {"dataType": "STRING", "field": "ID", "operator": "BEGINS_WITH", "value": prefix}]}}

FILTERS = {
    "0f0f0f0f-0000-0000-0000-000000000001": {"type": "IDENTIFIER_LIST", "equipmentType": "GENERATOR",
                                             "filterEquipmentsAttributes": [{"equipmentID": f"GEN_F_{i}"} for i in range(10)]},
    "0f0f0f0f-0000-0000-0000-000000000002": id_begins_with("GENERATOR", "GEN"),
    "0f0f0f0f-0000-0000-0000-000000000003": id_begins_with("LOAD", "LOAD"),
}

for filter_id, content in FILTERS.items():
    try:
        urllib.request.urlopen(f"{args.url}/v1/filters/{filter_id}").close()
        print(f"{filter_id}: already there")
        continue
    except urllib.error.HTTPError as e:
        if e.code != 404:
            raise
    request = urllib.request.Request(f"{args.url}/v1/filters?id={filter_id}", data=json.dumps(content).encode(),
                                     headers={"Content-Type": "application/json"}, method="POST")
    urllib.request.urlopen(request).close()
    print(f"{filter_id}: created, {content['type']} {content['equipmentType']}")
