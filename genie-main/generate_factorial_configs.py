#!/usr/bin/env python3
"""Generate GEnIE user configs and a manifest for a full factorial experiment."""

import argparse
import csv
from decimal import Decimal
import io
from itertools import product
import json
from math import prod
from pathlib import Path
import re


IDENTIFIER = r"[A-Za-z_][A-Za-z_0-9]*"
SCALAR = r"""(?:"(?:[^"\r\n]|"")*"|'(?:[^'\r\n]|'')*'|[^\s!,#'"]+)"""


def config_literal(value):
    if isinstance(value, bool):
        return ".true." if value else ".false."
    if isinstance(value, (int, Decimal)):
        return str(value)
    if isinstance(value, str) and re.fullmatch(SCALAR, value):
        return value
    raise ValueError(f"Expected a scalar config value, got {value!r}")


def load_design(path):
    def unique_keys(pairs):
        obj = {}
        for name, value in pairs:
            if name in obj:
                raise ValueError(f"Duplicate JSON key: {name}")
            obj[name] = value
        return obj

    def invalid_constant(value):
        raise ValueError(f"Invalid JSON number: {value}")

    design = json.loads(path.read_text(), parse_float=Decimal, parse_constant=invalid_constant,
                        object_pairs_hook=unique_keys)
    if not isinstance(design, dict) or design.keys() - {"factors", "products"}:
        raise ValueError("The design must contain a factors object and optional products object.")
    factors = design.get("factors")
    products = design.get("products", {})
    if not isinstance(factors, dict) or not factors or not isinstance(products, dict):
        raise ValueError("Provide at least one factor and an object for any derived products.")
    if factors.keys() & products.keys():
        raise ValueError("A name cannot be both a factor and a derived product.")
    for name in (*factors, *products):
        if not re.fullmatch(IDENTIFIER, name) or name == "run_id":
            raise ValueError(f"Invalid parameter name: {name}")
    for name, values in factors.items():
        if not isinstance(values, list) or not values:
            raise ValueError(f"{name} must have a nonempty list of levels.")
        rendered = [config_literal(value) for value in values]
        if len(set(values)) != len(values) or len(set(rendered)) != len(values):
            raise ValueError(f"{name} contains duplicate levels.")
    for name, terms in products.items():
        if not isinstance(terms, list) or not terms:
            raise ValueError(f"{name} must have a nonempty list of factors or numeric constants.")
        for term in terms:
            if isinstance(term, str) and term in factors:
                values = factors[term]
            else:
                values = [term]
            if any(type(value) not in (int, Decimal) for value in values):
                raise ValueError(f"{name} needs numeric constants or numeric factors, got {term!r}.")
    return factors, products


def template_edits(template, factors, products):
    product_inputs = {term for terms in products.values() for term in terms if isinstance(term, str)}
    edits = {}
    for name in (*factors, *products):
        assignment = rf"^[ \t]*{re.escape(name)}[ \t]*=[ \t]*([^\r\n]*)"
        matches = list(re.finditer(assignment, template, re.MULTILINE))
        if not matches and name in product_inputs:
            continue
        if len(matches) != 1:
            raise ValueError(f"Expected exactly one assignment for {name} in the template, found {len(matches)}.")
        value = re.match(rf"{SCALAR}(?=[ \t]*(?:[!,#]|$))", matches[0][1])
        if value is None:
            raise ValueError(f"Expected a scalar assignment for {name} in the template.")
        start = matches[0].start(1)
        edits[name] = (start, start + value.end())
    return sorted(edits.items(), key=lambda edit: edit[1][0])


def render_config(template, edits, settings):
    sections = []
    cursor = 0
    for name, (start, end) in edits:
        sections.extend((template[cursor:start], config_literal(settings[name])))
        cursor = end
    sections.append(template[cursor:])
    return "".join(sections)


def generate(template_path, design_path, output_dir, prefix):
    factors, products = load_design(design_path)
    with template_path.open(encoding="utf-8", newline="") as file:
        template = file.read()
    edits = template_edits(template, factors, products)
    count = prod(map(len, factors.values()))
    digits = max(3, len(str(count)))
    manifest_path = output_dir / "manifest.csv"

    manifest = io.StringIO(newline="")
    writer = csv.writer(manifest, lineterminator="\n")
    writer.writerow(["run_id", *factors, *products])
    pending = []
    for index, combination in enumerate(product(*factors.values()), start=1):
        run_id = f"{prefix}_{index:0{digits}d}"
        path = output_dir / run_id
        settings = dict(zip(factors, combination))
        for name, terms in products.items():
            settings[name] = prod(settings[term] if isinstance(term, str) else term for term in terms)
        writer.writerow([run_id, *(config_literal(value) for value in settings.values())])

        if not path.exists():
            pending.append((path, settings))
        elif path.read_bytes() != render_config(template, edits, settings).encode("utf-8"):
            raise ValueError(f"Existing config differs: {path}")

    contents = manifest.getvalue().encode("utf-8")
    if manifest_path.exists() and manifest_path.read_bytes() != contents:
        raise ValueError(f"Existing manifest differs: {manifest_path}")

    output_dir.mkdir(parents=True, exist_ok=True)
    for path, settings in pending:
        with path.open("xb") as file:
            file.write(render_config(template, edits, settings).encode("utf-8"))
    if not manifest_path.exists():
        with manifest_path.open("xb") as file:
            file.write(contents)
    return count


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""Example design JSON:
  {
    "factors": {
      "eg_qminSi_a": [0.4, 0.6],
      "si_quota_ratio": [2, 3]
    },
    "products": {
      "eg_qmaxSi_a": ["eg_qminSi_a", "si_quota_ratio"]
    }
  }
Factor levels are used in the given order, with the first factor varying slowest.
A factor used in a product can be absent from the template. It still appears
in the manifest. Products can also include numeric constants. String levels
are written as supplied, so include GEnIE quotes in the value when required.""",
    )
    parser.add_argument("template", type=Path, help="GEnIE user config to copy")
    parser.add_argument("design", type=Path, help="JSON file defining factor names and levels")
    parser.add_argument("output_dir", type=Path, help="Directory for generated configs and manifest.csv")
    parser.add_argument("--prefix", default="run", help="Prefix for numbered configs (default: run)")
    args = parser.parse_args()
    if not re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_.-]*", args.prefix):
        parser.error("Prefix must start with a letter or digit and use only letters, digits, dots, underscores or hyphens.")
    try:
        count = generate(args.template, args.design, args.output_dir, args.prefix)
    except (OSError, ValueError, ArithmeticError) as error:
        parser.exit(1, f"{parser.prog}: {error}\n")
    print(f"{count} configs and manifest.csv in {args.output_dir}")


if __name__ == "__main__":
    main()
