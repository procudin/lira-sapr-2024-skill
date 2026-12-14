"""Compare verified Live tables with a fresh COM snapshot, without opening LIRA."""
import json
from pathlib import Path
import sys

TABLES = ("nodes", "elements", "restraints", "stiffnesses", "assignments",
          "table14", "table15", "table17", "table22", "table28", "cases", "rsn")
KINDS = ("added", "removed", "changed")


def index(name, rows):
    if name == "loads":
        # A target can have several loads, including identical repetitions.
        groups = {}
        for row in rows:
            key = tuple(row[k] for k in ("case", "target", "code", "direction"))
            groups.setdefault(key, []).append(row["values"])
        return {key: sorted(values) for key, values in groups.items()}
    if name in ("rsn", "rsuRows"):
        return dict(enumerate(rows, 1))
    by_id = {row[0]: row for row in rows}
    if len(by_id) != len(rows):
        raise ValueError(f"{name}: номера строк повторяются")
    return by_id


def compare(before, current, inputs):
    prev = before["tables"]
    old_inputs = before.get("inputs")
    result = {"unknown": [], "compared": [], "delta": {}, "counts": {}}
    pairs = [(key, prev.get(key), current[key]) for key in TABLES if key in current]
    for key in ("loads", "rsuRows"):
        compatible = old_inputs and all(old_inputs[k] == inputs[k] for k in ("units", "length"))
        pairs.append((key, old_inputs[key] if compatible else None, inputs[key]))
    for name, old, new in pairs:
        if old is None:
            result["unknown"].append(name)
            continue
        left, right = index(name, old), index(name, new)
        result["compared"].append(name)
        changes = {kind: [] for kind in KINDS}
        for key in sorted(left.keys() | right.keys()):
            if key in left and key in right and left[key] == right[key]:
                continue
            kind = "added" if key not in left else "removed" if key not in right else "changed"
            label = dict(zip(("case", "target", "code", "direction"), key)) if name == "loads" else key
            changes[kind].append({"id": label, "before": left.get(key), "after": right.get(key)})
        if any(changes.values()):
            result["delta"][name] = changes
            result["counts"][name] = {k: len(v) for k, v in changes.items()}
    return result


if __name__ == "__main__":
    folder = Path(sys.argv[1])
    def read(name):
        return json.loads((folder / name).read_text(encoding="utf-8-sig"))
    report = compare(read("before.json"), read("model.json"), read("readback.json"))
    with (folder / "changes.json").open("x", encoding="utf-8") as file:
        json.dump(report, file, ensure_ascii=False, allow_nan=False, indent=2)
    for fields in report["delta"].values():
        for key in fields:
            fields[key] = fields[key][:3]
    print(json.dumps(report, ensure_ascii=True, allow_nan=False))
