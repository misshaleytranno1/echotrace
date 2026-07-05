"""
mc2_chains.py — incident identification for the Tenant-Thread log.

Identifies the 3 independent incident chains (campaigns) only. No other chain
reconstruction is performed — every other event is left unchained
(chain_type = "Other", chain_id = NA).

  Incident campaigns   chain_type="Incident", chain_id="Campaign_<base>"
  Everything else       chain_type="Other",    chain_id=NA

Input : data_bi/MC2_data.csv  (one row per (event, participant); parties[0] = actor)
Output: data_bi/MC2_data_enriched.csv  (original rows + chain_type, chain_id, step_in_chain, is_virus)

Run:  python3 pipeline/mc2_chains.py
"""
import os
import pandas as pd, numpy as np

HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BI   = os.path.join(HERE, "data_bi")
INSTR_SUFFIX = "_further_instructions.md"


# ----------------------------------------------------------------- Step 1: flatten
def flatten(df):
    """One row per event, sorted by time, with decoded helper columns. parties[0]=actor."""
    d = df.copy()
    d["dt"]   = pd.to_datetime(d["corrected_datetime"], errors="coerce")
    d["_row"] = np.arange(len(d))
    ev = d.sort_values(["dt", "id", "_row"]).drop_duplicates("id", keep="first").reset_index(drop=True)
    ev["actor"]    = ev["parties"].astype(str).str.replace("Agent/", "", regex=False)
    ev["target"]   = ev["details.target"]
    ev["argpath"]  = ev["details.args.path"]
    ev["csource"]  = ev["details.content_source"]
    ev["task"]     = ev["details.task"]
    ev["is_virus"] = ev["details.virus"].astype(str).eq("True")
    return ev


# ------------------------------------------------ Step 2: identify the incident campaigns
def discover_campaigns(ev):
    """Anomalous posts -> (base, exit_node) seeds: a saidit_post whose content_source ends .txt."""
    posts = ev[(ev["short_name"] == "saidit_post") &
               ev["csource"].astype(str).str.endswith(".txt", na=False)]
    out = []
    for _, p in posts.iterrows():
        base = p["csource"][:-4]
        out.append(dict(base=base, payload=p["csource"], instr=base + INSTR_SUFFIX,
                        exit_node=p["actor"], post_when=p["when"]))
    return pd.DataFrame(out)


def build_campaign(ev, c):
    """All events touching <base>.txt or <base>_further_instructions.md, + patient-zero/hops."""
    foi = {c["payload"], c["instr"]}
    members = ev[ev["target"].isin(foi) | ev["argpath"].isin(foi) | ev["csource"].isin(foi)]
    edges = ev[(ev["short_name"] == "queue_subordinate_task") &
               (ev["task"].astype(str) == "read_file") &
               (ev["argpath"] == c["instr"])].sort_values("when")
    pz = edges["actor"].iloc[0] if len(edges) else None
    agents = pd.unique(np.concatenate([edges["actor"].values,
                                       edges["details.target"].astype(str).values])) if len(edges) else []
    return members["id"].tolist(), dict(base=c["base"], patient_zero=pz, exit_node=c["exit_node"],
                                         n_events=len(members), n_hops=len(edges), n_agents=len(agents))


# ------------------------------------------------------- Step 3: compose (incidents only)
def build(df):
    ev = flatten(df)
    seeds = discover_campaigns(ev)

    id2chain, id2type, camp_rows = {}, {}, []
    for _, c in seeds.iterrows():
        ids, info = build_campaign(ev, c)
        for i in ids:
            id2chain[i] = "Campaign_" + c["base"]; id2type[i] = "Incident"
        camp_rows.append(info)
    campaigns = pd.DataFrame(camp_rows)

    # everything not part of an incident campaign is left unchained
    ev["chain_id"]   = ev["id"].map(id2chain)
    ev["chain_type"] = ev["id"].map(id2type).fillna("Other")
    ev.loc[ev["chain_type"] == "Incident", "step_in_chain"] = (
        ev[ev["chain_type"] == "Incident"]
          .sort_values(["chain_id", "dt", "_row"], kind="stable")
          .groupby("chain_id").cumcount() + 1
    )
    return ev, campaigns, seeds


# ----------------------------------------------------------- Step 4: validation
def validate(ev, campaigns, seeds):
    checks = {
        "campaigns == 3":                   len(campaigns) == 3,
        "single exit node (john_windward)": seeds.exit_node.nunique() == 1,
        "every incident event has one chain": (
            ev[ev.chain_type == "Incident"].groupby("id").chain_id.nunique() == 1
        ).all(),
        "no chain leakage outside Incident": ev[ev.chain_type != "Incident"].chain_id.isna().all(),
    }
    for k, v in checks.items():
        print(("PASS" if v else "FAIL"), "-", k)
    return checks


# ----------------------------------------------------------- Step 5: write CSV
def main():
    df = pd.read_csv(os.path.join(BI, "MC2_data.csv"), low_memory=False)
    ev, campaigns, seeds = build(df)
    print(f"\n{len(df):,} participant-rows -> {len(ev):,} events")
    print(ev.chain_type.value_counts().to_string())
    print("incident chains:", int(ev[ev.chain_type == 'Incident'].chain_id.nunique()))
    print("\ncampaign catalogue:"); print(campaigns.to_string(index=False))
    print()
    checks = validate(ev, campaigns, seeds)

    out = df.copy()
    m = ev.set_index("id")[["chain_type", "chain_id", "step_in_chain", "is_virus"]]
    for c in m.columns:
        out[c] = out["id"].map(m[c])
    cols = list(df.columns) + ["chain_type", "chain_id", "step_in_chain", "is_virus"]
    out[cols].to_csv(os.path.join(BI, "MC2_data_enriched.csv"), index=False)
    print(f"\nwrote data_bi/MC2_data_enriched.csv: {len(out):,} rows x {len(cols)} cols ; "
          f"incident rows: {int((out['chain_type']=='Incident').sum())}")
    assert all(checks.values()), "VALIDATION FAILED"
    print("ALL VALIDATION CHECKS PASSED")


if __name__ == "__main__":
    main()
