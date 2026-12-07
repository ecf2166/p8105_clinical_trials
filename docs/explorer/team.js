"use strict";

const results = window.teamResults;
const get = id => document.getElementById(id);
const formatCount = new Intl.NumberFormat("en-US").format;
const percent = fraction => (fraction * 100).toFixed(1) + "%";

function element(tag, text, className) {
  const node = document.createElement(tag);
  if (text != null) node.textContent = text;
  if (className) node.className = className;
  return node;
}

function tableRow(body, values) {
  const row = element("tr");
  for (const value of values) row.append(element("td", value));
  body.append(row);
}

function placePicker(control, places, render) {
  for (const place of [...places].sort((a, b) => a.location.localeCompare(b.location))) {
    control.add(new Option(place.location, place.iso3));
  }
  // Carry the selected map location into either analysis when it is eligible.
  const requested = new URLSearchParams(window.location.search).get("country");
  const initial = [requested, "NGA"].find(id => places.some(p => p.iso3 === id));
  if (initial) control.value = initial;
  if (requested && !places.some(place => place.iso3 === requested)) {
    const message = control.id === "mix-place"
      ? " has no result meeting the classified-trial minimum. "
      : " has no matched study locations in this period. ";
    control.closest("label").before(element("p", requested + message +
      "Showing " + control.selectedOptions[0].text + ".", "note"));
  }
  control.addEventListener("change", () => render(control.value));
  render(control.value);
}

function showActivity() {
  const activityYears = results.activity_years || [2010, 2023];
  const activityPeriod = activityYears[0] + "–" + activityYears[activityYears.length - 1];
  const peak = results.starts.reduce((best, row) => row.n > best.n ? row : best);
  get("start-story").textContent = "Across " + activityPeriod + ", the largest number of studies in this extract started in " +
    peak.year + " (" + formatCount(peak.n) + " studies).";
  const bars = element("div", null, "annual-bars");
  for (const row of results.starts) {
    const column = element("div", null, "year-column");
    const track = element("div", null, "year-bar");
    const bar = element("i");
    bar.style.height = (100 * row.n / peak.n) + "%";
    track.append(bar);
    column.append(element("span", formatCount(row.n)), track, element("span", row.year));
    bars.append(column);
  }
  get("annual-chart").append(bars);

  const top = results.activity.slice(0, 10);
  for (const place of top) {
    const line = element("div", null, "rank-line");
    const bar = element("i");
    bar.style.width = (100 * place.studies / top[0].studies) + "%";
    line.append(element("span", place.location), bar, element("strong", formatCount(place.studies)));
    get("leaders").append(line);
  }
  placePicker(get("activity-place"), results.activity, iso => {
    const place = results.activity.find(row => row.iso3 === iso);
    const counts = new Map(results.activity_causes.filter(row => row.iso3 === iso)
      .map(row => [row.analysis_cause, row.studies]));
    get("activity-story").textContent = place.location + " participated in " + formatCount(place.studies) +
      " studies starting in " + activityPeriod + ". Of these, " + formatCount(place.with_mesh) +
      " had a direct MeSH condition term.";
    const body = get("activity-rows");
    body.replaceChildren();
    const sorted = [...results.categories].sort((a, b) =>
      (counts.get(b) || 0) - (counts.get(a) || 0) || a.localeCompare(b));
    for (const cause of sorted) {
      const n = counts.get(cause) || 0;
      tableRow(body, [cause, formatCount(n), place.with_mesh ? percent(n / place.with_mesh) : "—"]);
    }
  });
}

function showPriorities() {
  get("mix-window").textContent = results.window + ". The table includes locations with at least " +
    results.minimum + " classified trials (" + results.mix.length + " locations).";
  placePicker(get("mix-place"), results.mix, iso => {
    const summary = results.mix.find(row => row.iso3 === iso);
    get("mix-story").textContent = "In " + summary.location + ", " + summary.top_burden +
      " accounted for the largest share of burden. " + summary.top_research +
      " accounted for the largest share of trial activity. Across all categories, the mismatch was " +
      percent(summary.mismatch) + " among " + formatCount(summary.n_classified_trials) + " classified trials.";
    const body = get("mix-rows");
    body.replaceChildren();
    const rows = results.mix_rows.filter(row => row.iso3 === iso).sort((a,b) => b.daly_share - a.daly_share);
    const chart = get("mix-bars");
    chart.replaceChildren();
    for (const row of rows.slice(0, 5)) {
      const line = element("div", null, "mix-line");
      line.append(element("strong", row.analysis_cause));
      for (const [key, name] of [["daly_share", "Burden"], ["trial_share", "Trials"]]) {
        const pair = element("div", null, "mix-pair");
        const track = element("div", null, "mix-track");
        const bar = element("i", null, key);
        bar.style.width = percent(row[key]);
        track.append(bar);
        pair.append(element("span", name), track, element("span", percent(row[key])));
        line.append(pair);
      }
      chart.append(line);
    }
    for (const row of rows) {
      const diff = Math.round(1000 * (row.trial_share - row.daly_share)) / 10;
      tableRow(body, [row.analysis_cause, percent(row.daly_share), percent(row.trial_share),
        (diff > 0 ? "+" : "") + diff.toFixed(1)]);
    }
  });
  for (const row of results.sensitivity) {
    tableRow(get("lag-rows"), [row.lag, row.window, row.countries, percent(row.mismatch), row.rho.toFixed(2)]);
  }
}

for (const note of document.querySelectorAll(".mapping")) {
  note.textContent = results.proposals
    ? "These disease assignments include approved and eligible proposed MeSH mappings."
    : "These disease assignments use approved MeSH mappings.";
}
if (get("activity-place")) showActivity();
if (get("mix-place")) showPriorities();
