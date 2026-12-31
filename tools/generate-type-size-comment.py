import argparse
import json
import sys

import jinja2

parser = argparse.ArgumentParser()
parser.add_argument("--reports", required=True, metavar="REPORT", nargs="+")
parser.add_argument("--template", required=True)
parser.add_argument("--output", required=True)
parser.add_argument("--github-actions", action="store_true")
args = parser.parse_args()

rows = []
for report_path in args.reports:
    with open(report_path) as f:
        report = json.load(f)
    if not isinstance(report, list):
        print(f"skipping non-list report file: {report_path}", file=sys.stderr)
        continue
    rows.extend(report)

rows.sort(key=lambda row: (row["type"], row["platform"]))

# compare-sizes.py reports a size of 0 for a type that does not exist
resized = [row for row in rows if row["old_size"] and row["new_size"]]
added = sorted({row["type"] for row in rows if not row["old_size"]})
removed = sorted({row["type"] for row in rows if not row["new_size"]})

with open(args.template) as f:
    template = jinja2.Template(f.read())

with open(args.output, "w") as f:
    f.write(template.render(resized=resized, added=added, removed=removed))

if args.github_actions:
    print("%s" % len(rows))
