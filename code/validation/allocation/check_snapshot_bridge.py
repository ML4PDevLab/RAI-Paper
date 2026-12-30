"""Bounded read-only check of release denominators against a later database.

Use an authorized MONGODB_URI and run this only to start a new dated comparison.
Three indexed single-domain lookups stop at one more than the release denominator.
No article text, IDs or database credentials are written to the receipt.
"""
import argparse
from collections import Counter
from datetime import date, datetime, timezone
import os

from pymongo import MongoClient

CASES = [
    ("Solomon Islands", "SLB", "sibconline.com.sb", 2025, 3, 4),
    ("Solomon Islands", "SLB", "sibconline.com.sb", 2025, 4, 8),
    ("Timor Leste", "TLS", "independente.tl", 2025, 4, 3),
]


def check(db, case):
    country, code, domain, year, month, released = case
    start, end = datetime(year, month, 1), datetime(year + month // 12, month % 12 + 1, 1)
    clauses = []
    for language, field in [("en", "en_cliff_locations"), ({"$ne": "en"}, "cliff_locations")]:
        clauses.append({"language": language, "$or": [
            {f"{field}.{code}": {"$exists": True}}, {field: {}}, {field: {"$exists": False}},
        ]})
    criteria = {"include": True, "source_domain": domain,
                "date_publish": {"$gte": start, "$lt": end}, "$or": clauses}
    projection = {"_id": 0, "language": 1, "en_cliff_locations": 1, "cliff_locations": 1}
    coll = db[f"articles-{year}-{month}"]
    rows = coll.find(criteria, projection).hint("source_domain_1").max_time_ms(8000).limit(released + 1)
    routes = Counter()
    for row in rows:
        field = "en_cliff_locations" if row.get("language") == "en" else "cliff_locations"
        if field not in row:
            route = "missing"
        elif row[field] == {}:
            route = "empty"
        else:
            route = "explicit"
        routes[route] += 1
    return [country, date(year, month, 1).isoformat(), domain, released, sum(routes.values()),
            routes["explicit"], routes["empty"], routes["missing"]]


if __name__ == "__main__":
    import csv
    import sys
    parser = argparse.ArgumentParser(description=__doc__)
    parser.parse_args()
    writer = csv.writer(sys.stdout, lineterminator="\n")
    writer.writerow(["checked_utc_date", "country", "month", "domain", "released_all_news",
                     "eligible_records_retrieved", "explicit_in_retrieval", "empty_in_retrieval", "missing_in_retrieval"])
    with MongoClient(os.environ["MONGODB_URI"], serverSelectionTimeoutMS=4000, socketTimeoutMS=10000,
                     maxPoolSize=1, appname="rai-jpr-readonly-bridge") as client:
        for case in CASES:
            writer.writerow([datetime.now(timezone.utc).date().isoformat(), *check(client.ml4p, case)])
