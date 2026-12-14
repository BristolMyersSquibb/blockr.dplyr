# Writes inst/js/<name>-block.schema.json for the blocks ported with
# blockModule(), from the descriptions of their state args. Run from the
# package root: python3 dev/schemas.py
import json

S = {"type": "string"}
B = {"type": "boolean"}
STRS = {"type": "array", "items": S}

def arr(props, required=()):
    item = {"type": "object", "properties": props}
    if required:
        item["required"] = list(required)
    return {"type": "array", "items": item}

def d(x, text):
    return {**x, "description": text}

blocks = {
    "arrange": {
        "columns": d(arr({"column": S, "direction": {"type": "string", "enum": ["asc", "desc"]}},
                         ["column", "direction"]),
                     "Columns to sort by, in order, each with a direction of asc or desc."),
    },
    "filter": {
        "conditions": d(arr({
            "type": {"type": "string", "enum": ["values", "numeric", "expr"]},
            "column": S,
            "values": {"type": "array", "items": {"type": ["string", "number", "boolean"]}},
            "mode": {"type": "string", "enum": ["include", "exclude"]},
            "op": {"type": "string", "enum": [">", ">=", "<", "<=", "==", "!="]},
            "value": {"type": "number"},
            "expr": S,
            "colType": {"type": ["string", "null"]},
        }, ["type"]),
            "Conditions, combined by operator. 'values' keeps (mode include) or drops "
            "(mode exclude) rows whose column is one of values, given as strings, also "
            "for numeric columns. 'numeric' compares column with value by op. 'expr' "
            "is an R expression as a string."),
        "operator": d({"type": "string", "enum": ["&", "|"]},
                      "How conditions combine: & keeps rows that match all, | rows that match any."),
        "preserve_order": d(B, "Keep rows in the order in which the conditions match them."),
    },
    "join": {
        "type": d({"type": "string", "enum": ["left_join", "inner_join", "right_join",
                                              "full_join", "semi_join", "anti_join"]},
                  "The dplyr join function."),
        "keys": d(arr({"xCol": S, "op": {"type": "string", "enum": ["==", ">=", ">", "<=", "<"]},
                       "yCol": S}, ["xCol", "op", "yCol"]),
                  "Column pairs to match, a column of x, an operator and a column of y."),
        "exprs": d(STRS, "R expressions for join_by(), as strings."),
        "suffix_x": d(S, "Suffix of overlapping column names from x."),
        "suffix_y": d(S, "Suffix of overlapping column names from y."),
    },
    "mutate": {
        "mutations": d(arr({"name": S, "expr": S}, ["name", "expr"]),
                       "New or changed columns, each a name and an R expression as a string."),
        "by": d(STRS, "Grouping columns. Group here, not with group_by() in an expression."),
    },
    "summarize": {
        "summaries": d(arr({"type": {"type": "string", "enum": ["simple", "expr"]},
                            "name": S, "func": S, "col": S, "expr": S}, ["type"]),
                       "Summaries. 'simple' applies func, such as mean or n, to col, empty "
                       "for n. 'expr' is an R expression as a string."),
        "by": d(STRS, "Grouping columns. Group here, not with group_by() in an expression."),
    },
    "bind-rows": {
        "id_name": d(S, "Name of a column that says which input each row came from, empty for none."),
    },
    "bind-cols": {},
    "rename": {
        "renames": d({"type": "object", "additionalProperties": S},
                     "New column names mapped to the old names."),
    },
    "slice": {
        "type": d({"type": "string", "enum": ["head", "tail", "min", "max", "sample", "custom"]},
                  "Which rows: head, tail, min or max of order_by, a sample, or custom rows."),
        "n": d({"type": "integer", "minimum": 0}, "Number of rows."),
        "prop": d({"type": ["number", "null"], "minimum": 0, "maximum": 1},
                  "Proportion of rows, in place of n."),
        "order_by": d(S, "Column to rank by, for min and max."),
        "with_ties": d(B, "Keep all rows tied at the cutoff, for min and max."),
        "weight_by": d(S, "Column of weights, for sample."),
        "replace": d(B, "Sample with replacement."),
        "rows": d(S, "Row positions as an R expression, such as 1:5, for custom."),
        "by": d(STRS, "Grouping columns, to slice within each group."),
    },
    "pivot-longer": {
        "cols": d(STRS, "Columns to pivot into rows."),
        "names_to": d(S, "Name of the new column that holds the column names."),
        "values_to": d(S, "Name of the new column that holds the values."),
        "values_drop_na": d(B, "Drop rows with missing values."),
        "names_prefix": d(S, "Regular expression stripped from the start of the names."),
    },
    "pivot-wider": {
        "names_from": d(STRS, "Columns whose values become the new column names."),
        "values_from": d(STRS, "Columns whose values fill the new columns."),
        "id_cols": d(STRS, "Columns that identify each row, empty for the remaining columns."),
        "values_fill": {"description": "Value that fills missing cells."},
        "names_sep": d(S, "Separator joining the names from several columns."),
        "names_prefix": d(S, "Prefix of every new column name."),
        "values_fn": d({"type": ["string", "null"]}, "Function, such as mean or sum, that aggregates duplicate cells."),
    },
    "unite": {
        "col": d(S, "Name of the new column."),
        "cols": d(STRS, "Columns to paste together."),
        "sep": d(S, "Separator between the values."),
        "remove": d(B, "Remove the input columns."),
        "na_rm": d(B, "Drop missing values before pasting."),
    },
    "separate": {
        "col": d(S, "Column to split."),
        "into": d(STRS, "Names of the new columns."),
        "sep": d(S, "Separator, a string or a regular expression."),
        "remove": d(B, "Remove the column that is split."),
        "convert": d(B, "Convert the new columns to numbers or logicals where they fit."),
        "extra": d({"type": "string", "enum": ["warn", "drop", "merge"]},
                   "What to do with pieces beyond into."),
        "fill": d({"type": "string", "enum": ["warn", "right", "left"]},
                  "What to do when there are fewer pieces than into."),
    },
}

# State args with a NULL default, which R writes as null, may also be unset.
optional = {"prop", "values_fill", "values_fn"}

for name, props in blocks.items():
    schema = {
        "$schema": "http://json-schema.org/draft-07/schema#",
        "type": "object",
        "properties": props,
        "required": [k for k in props if k not in optional],
        "additionalProperties": False,
    }
    with open(f"inst/js/{name}-block.schema.json", "w") as f:
        f.write(json.dumps(schema, indent=2) + "\n")
