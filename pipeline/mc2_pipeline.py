#!/usr/bin/env python3
# =============================================================================
# mc2_pipeline.py — flatten MC2_data.json + org_chart.json into BI-ready flat
# CSVs, preserving every original key.  Step-by-step, fully logged.
#
#   python3 pipeline/mc2_pipeline.py
#
# Outputs (data_bi/):
#   MC2_data.csv      one flat, EXPLODED table of all events (every key kept)
#   org_nodes.csv     org nodes  + record_type, depth, direct_reports, team, dept
#   org_edges.csv     org edges  + record_type
#   pipeline_log.txt  full run log incl. the "no key was dropped" proof
# =============================================================================
import json, re, sys
from pathlib import Path
from datetime import timedelta
import numpy as np
import pandas as pd

RAW   = Path("data_raw")
OUT   = Path("data_bi"); OUT.mkdir(parents=True, exist_ok=True)
LOCAL_OFFSET_H = -7                      # company-local time = UTC-7 (validated below)
ISO_RE = re.compile(r"^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}")
def is_textcol(series):
    import pandas as pd
    return series.dtype == object or pd.api.types.is_string_dtype(series)

_LOG = []
def log(msg=""):
    print(msg); _LOG.append(str(msg))

# ---- STEP 1 : load + split record list from top-level metadata ---------------
def load_json(path):
    with open(path, "r", encoding="utf-8") as f:
        return json.load(f)

def split_records_and_meta(data):
    """Return (array_key, records, meta) — first top-level list-of-dicts is the
    record array; everything else is metadata attached to every row."""
    meta, array_key, records = {}, None, None
    for k, v in data.items():
        if isinstance(v, list) and v and all(isinstance(x, dict) for x in v):
            array_key, records = k, v
        else:
            meta[k] = v
    if array_key is None:
        raise ValueError("no top-level array of objects found")
    return array_key, records, meta

# ---- STEP 1b : recursive flatten (dot-notation), KEEP EVERY KEY --------------
def flatten_dict(d, parent="", sep="."):
    """Flatten nested dicts to dot-notation. Primitive lists are kept as lists
    (exploded later); lists of dicts are JSON-stringified so no key is lost."""
    items = {}
    for k, v in d.items():
        nk = f"{parent}{sep}{k}" if parent else k
        if isinstance(v, dict):
            if len(v) == 0:
                items[nk] = "{}"                   # empty dict -> keep the key
            else:
                items.update(flatten_dict(v, nk, sep))
        elif isinstance(v, list):
            if all(not isinstance(x, (dict, list)) for x in v):
                items[nk] = v                      # primitive list -> keep
            else:
                items[nk] = json.dumps(v)          # list of dicts -> string (kept)
        else:
            items[nk] = v
    return items

def all_paths(obj, parent="", sep="."):
    """Every dot-path present anywhere in the raw records — used for the proof."""
    paths = set()
    if isinstance(obj, dict):
        for k, v in obj.items():
            nk = f"{parent}{sep}{k}" if parent else k
            paths.add(nk); paths |= all_paths(v, nk, sep)
    return paths

def build_flat_frame(records, meta, array_key):
    rows = []
    for rec in records:
        flat = flatten_dict(rec)
        flat.update(meta)                          # attach top-level metadata
        rows.append(flat)
    df = pd.DataFrame(rows)
    log(f"[1] flattened {len(df):,} records -> {df.shape[1]} columns "
        f"(record array key = '{array_key}', meta keys = {list(meta)})")
    return df

# ---- STEP 4 : datetime normalisation ----------------------------------------
def normalise_datetimes(df, epoch_col="when"):
    """Create corrected_datetime (local UTC-7) from the epoch column, and convert
    every ISO 'YYYY-MM-DDThh:mm:ss' column to the same 'YYYY-MM-DD HH:MM:SS' form."""
    if epoch_col in df.columns:
        dt_utc = pd.to_datetime(df[epoch_col], unit="s", utc=True, errors="coerce")
        local = dt_utc + pd.to_timedelta(LOCAL_OFFSET_H, unit="h")
        df["corrected_datetime"] = local.dt.strftime("%Y-%m-%d %H:%M:%S")
        log(f"[4] corrected_datetime built from '{epoch_col}' at UTC{LOCAL_OFFSET_H:+d}h")
    iso_cols = []
    for c in df.columns:
        if c == "corrected_datetime" or not is_textcol(df[c]):
            continue
        s = df[c].dropna().astype(str)
        if len(s) and (s.str.match(r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}").mean() > 0.6):
            parsed = pd.to_datetime(df[c], errors="coerce")
            df[c] = parsed.dt.strftime("%Y-%m-%d %H:%M:%S").where(parsed.notna(), df[c])
            iso_cols.append(c)
    log(f"[4] normalised {len(iso_cols)} ISO datetime column(s) to 'YYYY-MM-DD HH:MM:SS': {iso_cols}")
    return df

# ---- STEP 2 : explode primitive list-columns (align to longest, repeat last) -
def explode_aligned(df):
    list_cols = [c for c in df.columns
                 if df[c].map(lambda x: isinstance(x, list)).any()]
    if not list_cols:
        log("[2] no primitive list columns to explode"); return df
    def rowlen(row):
        n = 1
        for c in list_cols:
            v = row[c]
            if isinstance(v, list) and len(v) > n:
                n = len(v)
        return n
    df["_n"] = df.apply(rowlen, axis=1)
    def pad(v, n):
        if isinstance(v, list):
            if len(v) == 0: return [None] * n
            return v + [v[-1]] * (n - len(v))      # repeat LAST value
        return [v] * n                              # scalars repeat
    for c in list_cols:
        df[c] = [pad(v, n) for v, n in zip(df[c], df["_n"])]
    before = len(df)
    df = df.explode(list_cols, ignore_index=True).drop(columns="_n")
    log(f"[2] exploded list columns {list_cols}: {before:,} -> {len(df):,} rows "
        f"(aligned to longest list, last value repeated)")
    return df

# ---- STEP 5a : org chart -> nodes/edges with features -----------------------
def build_org(org):
    nodes = pd.DataFrame(org["nodes"]); edges = pd.DataFrame(org["edges"])
    nodes["record_type"] = "node"; edges["record_type"] = "edge"
    contains = edges[edges["relation"] == "contains"]
    parent = dict(zip(contains["target"], contains["source"]))
    children = contains.groupby("source")["target"].apply(list).to_dict()
    led = edges[edges["relation"] == "led_by"]
    lead_ids = set(led["target"])
    type_of  = dict(zip(nodes["id"], nodes["type"]))
    label_of = dict(zip(nodes["id"], nodes["label"]))

    def depth(nid):
        d = 0
        while nid in parent and d < 50:
            nid = parent[nid]; d += 1
        return d
    def nearest(nid, want):
        seen = 0
        while nid in parent and seen < 50:
            nid = parent[nid]; seen += 1
            if type_of.get(nid) == want:
                return nid
        return None
    nodes["depth"]          = nodes["id"].map(depth)
    nodes["direct_reports"] = nodes["id"].map(lambda i: len(children.get(i, [])))
    nodes["parent_id"]      = nodes["id"].map(lambda i: parent.get(i))
    nodes["parent_label"]   = nodes["parent_id"].map(label_of)
    nodes["team_id"]        = nodes["id"].map(lambda i: i if type_of.get(i)=="team" else nearest(i, "team"))
    nodes["dept_id"]        = nodes["id"].map(lambda i: i if type_of.get(i)=="department" else nearest(i, "department"))
    nodes["team"]           = nodes["team_id"].map(label_of)
    nodes["dept"]           = nodes["dept_id"].map(label_of)
    nodes["is_lead"]        = nodes["id"].isin(lead_ids)
    nodes["pretty_name"]    = nodes["label"]
    nodes["slug"]           = nodes["id"].str.replace(r"^[a-z]+:", "", regex=True)
    nodes["kind"]           = np.where(nodes["type"]=="person", "person", nodes["type"])
    log(f"[5a] org_nodes: {len(nodes)} nodes "
        f"({(nodes['type']=='person').sum()} person, {(nodes['type']=='team').sum()} team, "
        f"{(nodes['type']=='department').sum()} dept); org_edges: {len(edges)}")
    return nodes, edges

# ---- STEP 5b : map org identity onto every id-bearing event column ----------
def map_org_onto_events(df, nodes):
    res = {}
    for _, r in nodes.iterrows():
        rec = dict(label=r["label"], type=r["type"], dept=r["dept"],
                   pretty=r["pretty_name"], kind=r["kind"])
        res[r["id"]] = rec                       # full id  (person:emma_harbor)
        res[r["slug"]] = rec                     # bare slug (emma_harbor)
    node_ids = set(nodes["id"]) | set(nodes["slug"])
    def norm(v):
        if not isinstance(v, str): return None
        return re.sub(r"^Agent/", "", v)
    def looks_like_node(series):
        s = series.dropna().astype(str).map(norm)
        if not len(s): return False
        slugs = s.str.replace(r"^[a-z]+:", "", regex=True)
        return (slugs.isin(node_ids) | s.isin(node_ids)).mean() > 0.30
    mapped = []
    for c in list(df.columns):
        if not is_textcol(df[c]): continue
        if not looks_like_node(df[c]): continue
        base = df[c].astype("object")
        slug = base.map(lambda v: re.sub(r"^[a-z]+:", "", norm(v)) if isinstance(v, str) else None)
        look = lambda field: slug.map(lambda s: (res.get(s) or {}).get(field) if s is not None else None)
        df[f"{c}__label"]   = look("label")
        df[f"{c}__type"]    = look("type")
        df[f"{c}__dept"]    = look("dept")
        df[f"{c}__pretty"]  = look("pretty")
        df[f"{c}__kind"]    = base.map(lambda v: ("agent" if isinstance(v,str) and v.startswith("Agent/")
                                                  else (res.get(re.sub(r"^[a-z]+:","",norm(v)),{}) or {}).get("kind")
                                                  if isinstance(v,str) else None))
        mapped.append(c)
    log(f"[5b] org identity mapped onto {len(mapped)} id-bearing column(s): {mapped}")
    return df

# ---- STEP 5c : incident detection (replicates the earlier logic) ------------
def detect_incidents(df):
    """Anomalous posts dump a payload .txt via details.content_source instead of
    authoring details.content. The payload file stem names the incident; every
    event touching that stem's files (create/read/relay/post/delete) is tagged."""
    sn = df.get("short_name", pd.Series(index=df.index, dtype=object)).astype(str)
    cs = df.get("details.content_source", pd.Series(index=df.index, dtype=object)).astype(str)
    is_post = sn.str.contains("post", na=False)
    anom = is_post & df.get("details.content_source").notna() if "details.content_source" in df else pd.Series(False, index=df.index)
    stem = cs.str.replace(r"_further_instructions.*$", "", regex=True)\
             .str.replace(r"\.txt$", "", regex=True).str.replace(r"^.*/", "", regex=True)
    df["incident"] = "none"; df["is_anomalous_post"] = anom.fillna(False)
    stems = sorted(set(stem[anom].dropna()) - {"", "nan"})
    # columns that may carry a file reference
    file_cols = [c for c in ["details.content_source","details.target","details.file",
                             "details.file_saved","details.args.path","details.details.content"]
                 if c in df.columns]
    blob = (df[file_cols].fillna("").astype(str).apply(lambda r: " ".join(r.values), axis=1)
            if file_cols else pd.Series("", index=df.index))
    for s in stems:
        mask = blob.str.contains(re.escape(s), na=False)
        df.loc[mask, "incident"] = np.where(df.loc[mask, "incident"].eq("none"), s, df.loc[mask, "incident"])
    df.loc[anom, "incident"] = np.where(df.loc[anom, "incident"].eq("none"),
                                        stem[anom].fillna("unknown"), df.loc[anom, "incident"])
    n_inc = (df["incident"] != "none").sum()
    log(f"[5c] incident detection: {len(stems)} campaign(s) {stems}; "
        f"{n_inc:,} events tagged; {int(anom.sum())} anomalous posts")
    return df

# ---- STEP 6 : reorder front columns -----------------------------------------
def stringify_lists(df):
    """Join primitive list cells with ' | ' so the event-level file stays flat."""
    for c in df.columns:
        if df[c].map(lambda x: isinstance(x, list)).any():
            df[c] = df[c].map(lambda x: " | ".join("" if e is None else str(e) for e in x)
                              if isinstance(x, list) else x)
    return df

def reorder_front(df, front):
    front = [c for c in front if c in df.columns]
    return df[front + [c for c in df.columns if c not in front]]

# ---- PROOF : no original key dropped ----------------------------------------
def prove_no_key_dropped(records, df_cols, label):
    raw_paths = set()
    for r in records:
        raw_paths |= all_paths(r)
    cols = set(df_cols)
    # a raw path is preserved if it is a column, or a prefix of __-suffixed cols
    missing = {p for p in raw_paths if p not in cols}
    # remove parents that only contained nested children (already represented)
    missing = {p for p in missing if not any(c == p or c.startswith(p + ".") for c in cols)}
    log(f"[PROOF:{label}] raw dot-paths={len(raw_paths)} | output columns={len(cols)} | "
        f"original keys missing={len(missing)}")
    if missing:
        log(f"[PROOF:{label}] MISSING: {sorted(missing)}")
    else:
        log(f"[PROOF:{label}] ✓ every original key is preserved")
    return missing

# ============================== RUN ==========================================
def main():
    log("="*70); log("MC2 flattening pipeline"); log("="*70)

    # ----- events -----
    data = load_json(RAW / "MC2_data.json")
    akey, records, meta = split_records_and_meta(data)
    df = build_flat_frame(records, meta, akey)
    raw_event_cols = list(df.columns)                       # pre-explode columns
    df = normalise_datetimes(df, epoch_col="when")
    df = detect_incidents(df)                               # before explode (event grain)
    org = load_json(RAW / "org_chart.json")
    nodes, edges = build_org(org)

    # ----- EVENT-LEVEL flat file (one row per event, original names) ----------
    df_ev = map_org_onto_events(df.copy(), nodes)          # resolve scalar id columns
    df_ev = stringify_lists(df_ev)
    df_ev["record_type"] = "event"
    df_ev = reorder_front(df_ev, ["id", "corrected_datetime", "short_name", "record_type"])
    df_ev.to_csv(OUT / "MC2_events.csv", index=False)
    log(f"[3b] data_bi/MC2_events.csv (event grain) rows={len(df_ev):,} cols={df_ev.shape[1]}")

    df = explode_aligned(df)                                # STEP 2 (changes grain)
    df = map_org_onto_events(df, nodes)                     # STEP 5b (after explode: 1 party/row)
    df = reorder_front(df, ["id", "corrected_datetime", "short_name", "record_type"])
    df.insert(3, "record_type", "event") if "record_type" not in df.columns else None

    # ----- validation: John Windward anomalous SaidIt post -----
    jw = df[(df.get("short_name","").astype(str).str.contains("post", na=False)) &
            (df.get("incident","none") != "none")]
    jwp = df[df.astype({"corrected_datetime":str})["corrected_datetime"].str.startswith("2046-05-17 04:21", na=False)]
    log("")
    log("[VALIDATE] events stamped 2046-05-17 04:21 (local): "
        f"{len(jwp)} — short_names={sorted(set(jwp.get('short_name', pd.Series()).astype(str)))[:5]}")
    if "parties" in jwp.columns:
        who = sorted({str(x) for x in jwp["parties"].tolist() if isinstance(x,str)})
        log(f"[VALIDATE] parties at that minute include: {[w for w in who if 'windward' in w.lower()] or who[:4]}")

    # ----- proofs -----
    log("")
    prove_no_key_dropped(records, set(raw_event_cols), "events")
    prove_no_key_dropped(org["nodes"], set(nodes.columns), "org_nodes")
    prove_no_key_dropped(org["edges"], set(edges.columns), "org_edges")

    # ----- write -----
    nodes = reorder_front(nodes, ["id", "label", "type", "record_type"])
    edges = reorder_front(edges, ["source", "target", "relation", "record_type"])
    df.to_csv(OUT / "MC2_data.csv", index=False)
    nodes.to_csv(OUT / "org_nodes.csv", index=False)
    edges.to_csv(OUT / "org_edges.csv", index=False)
    log("")
    log(f"[WRITE] data_bi/MC2_data.csv  rows={len(df):,} cols={df.shape[1]}")
    log(f"[WRITE] data_bi/org_nodes.csv rows={len(nodes)} cols={nodes.shape[1]}")
    log(f"[WRITE] data_bi/org_edges.csv rows={len(edges)} cols={edges.shape[1]}")
    (OUT / "pipeline_log.txt").write_text("\n".join(_LOG))
    log("DONE")

if __name__ == "__main__":
    main()
