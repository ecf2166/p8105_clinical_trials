"use strict";
const {locations, records, start, end} = window.atlasData;
const {shapes, grid} = window.atlasGeography;
const byId = id => document.getElementById(id);
const places = new Map(locations.map(place => [place.iso3, place]));
const orderedPlaces = [...locations].sort((a,b) => a.name.localeCompare(b.name));
const mapIds = new Map(locations.filter(p => p.map_id != null).map(p => [Number(p.map_id), p.iso3]));
const categories = [...new Set(records.map(row => row.cause))].sort();
const incomeGroups = ["Low income", "Lower middle income", "Upper middle income", "High income"];
const count = n => n.toLocaleString("en-US");
const pct = n => n == null ? "—" : n.toFixed(2) + "%";
const gap = n => n == null ? "—" : (Math.abs(n) < .005 ? "0.00" : (n > 0 ? "+" : "−") + Math.abs(n).toFixed(2));
const coverage = p => p.eligible ? pct(100*p.approved/p.eligible) : "—";
const ns = "http://www.w3.org/2000/svg";
const requested = new URLSearchParams(window.location.search);
const requestedPlace = requested.get("country");
let country = places.has(requestedPlace) ? requestedPlace : "NGA";
if (requestedPlace && !places.has(requestedPlace)) {
  byId("atlas-notice").textContent = requestedPlace + " has no matched DALY location. Showing Nigeria.";
  byId("atlas-notice").hidden = false;
}
let measure = "gap";
let current = new Map();
let scale = 1, offset = {x:0,y:0}, drag = null, dragged = false;
const shapeNodes = [];
const gapBins = {cuts:[-5,-1,-.1,.1,1,5], colors:["#a54220","#d37345","#ebaa87","#f7f0d5","#a4d2bc","#4a9b85","#075e59"],
  labels:["< −5","−5 to < −1","−1 to < −0.1","−0.1 to < 0.1","0.1 to < 1","1 to < 5","≥ 5"]};
const shareBins = {cuts:[.1,1,5,10,20],colors:["#eef0d7","#cde3c6","#93c9ab","#59a38e","#257c72","#064f51"],
  labels:["< 0.1%","0.1 to < 1%","1 to < 5%","5 to < 10%","10 to < 20%","≥ 20%"]};
function addOption(select, text, value) {select.add(new Option(text, value));}
for (const name of categories) {
  addOption(byId("cause"), name, name);
  addOption(byId("income-cause"), name, name);
}
byId("cause").value = categories.includes(requested.get("cause")) ? requested.get("cause") : "Neglected tropical diseases and malaria";
addOption(byId("compare"),"Choose a second location","");
for (const p of orderedPlaces) {
  addOption(byId("place"),p.name,p.iso3);
  addOption(byId("compare"),p.name,p.iso3);
}
if (places.has(requested.get("compare"))) byId("compare").value = requested.get("compare");
byId("scope").textContent = start+"–"+end+"  ·  "+locations.length+" locations  ·  "+categories.length+" disease categories";

function totals(rows) {
  return rows.reduce((acc,row) => ({daly:acc.daly+row.daly,trials:acc.trials+row.trials}),{daly:0,trials:0});
}
// Always calculate percentages from counts. Map totals include all DALY locations.
// The minimum-trial control filters directory rows only.
function shares(row, all) {
  const burden = all.daly ? 100*row.daly/all.daly : null;
  const research = all.trials ? 100*row.trials/all.trials : null;
  return {burden, research, gap:burden == null || research == null ? null : research-burden};
}
function updateDisease() {
  const name = byId("cause").value;
  byId("income-cause").value = name;
  const rows = records.filter(r => r.cause === name);
  const all = totals(rows);
  current = new Map(rows.map(r => [r.iso3,{...r,...shares(r,all)}]));
  document.querySelectorAll(".cause-name").forEach(el => el.textContent=name);
  updateMap(); updateProfile(); updateIncome(rows); updateDirectory();
}
function updateProfile() {
  byId("activity-link").href = "activity.html?country=" + encodeURIComponent(country);
  byId("priorities-link").href = "priorities.html?country=" + encodeURIComponent(country);
  byId("place").value=country;
  const p=places.get(country), r=current.get(country);
  byId("profile").innerHTML='<div class="metric"><div class="big '+(r.gap<0?"negative":"positive")+'">'+gap(r.gap)+' <small>pp</small></div><div class="note">Trial share minus burden share</div></div>';
  const dl=document.createElement("dl"); dl.className="profile-data";
  for (const [name,val] of [["Trial share",pct(r.research)],["Burden share",pct(r.burden)],["Trial participations",count(r.trials)],["Eligible trials, all causes",count(p.eligible)],["Mapping coverage",coverage(p)]]) {
    const pair=document.createElement("div"), term=document.createElement("dt"), value=document.createElement("dd");
    term.textContent=name; value.textContent=val; pair.append(term,value);dl.append(pair);
  }
  byId("profile").append(dl);
  const compare=byId("compare");
  for(const option of compare.options) option.disabled=option.value===country;
  if(compare.value===country) compare.value="";
  updateComparison();
}
function updateComparison(){
  const out=byId("comparison"), other=current.get(byId("compare").value);
  out.textContent=other ? "Gap "+gap(other.gap)+" pp · Trial share "+pct(other.research)+" · Burden share "+pct(other.burden)+" · "+count(other.trials)+" participations · Coverage "+coverage(places.get(other.iso3)) : "";
}
function choose(iso) {country=iso;updateProfile();highlight();}
function highlight(){for (const {node,iso} of shapeNodes) node.classList.toggle("selected",iso===country);}
function svgPath(d){const node=document.createElementNS(ns,"path");node.setAttribute("d",d);return node;}
const graticule=svgPath(grid);graticule.setAttribute("fill","none");graticule.setAttribute("stroke","#d1e2d9");graticule.setAttribute("stroke-width",".8");byId("land").append(graticule);
for (const shape of shapes) {
  const node=svgPath(shape.path), iso=shape.id==null ? null : mapIds.get(Number(shape.id));
  node.setAttribute("class",iso?"shape linked":"shape");
  byId("land").append(node); shapeNodes.push({node,iso});
  node.addEventListener("click",()=>{if(iso && !dragged)choose(iso);});
  node.addEventListener("pointermove",event=>{
    if(dragged||event.pointerType==="touch")return;
    const tip=byId("tip"), pane=tip.parentElement.getBoundingClientRect(),r=current.get(iso);
    tip.textContent=r ? places.get(iso).name+" · "+(measure==="gap"?gap(r.gap)+" pp":pct(r[measure])) : shape.name+" · No data";
    tip.hidden=false;
    tip.style.left=Math.max(2,Math.min(pane.width-tip.offsetWidth-4,event.clientX-pane.left+8))+"px";
    tip.style.top=Math.max(0,event.clientY-pane.top-tip.offsetHeight-6)+"px";
  });
  node.addEventListener("pointerleave",()=>byId("tip").hidden=true);
}
function updateMap() {
  const bins=measure==="gap"?gapBins:shareBins;
  for (const {node,iso} of shapeNodes){
    const val=current.get(iso)?.[measure];
    node.setAttribute("fill",val==null?"#aab1b4":bins.colors[bins.cuts.filter(c=>val>=c).length]);
  }
  byId("legend").replaceChildren();
  const title=document.createElement("strong");title.textContent=measure==="gap"?"Gap (pp)":measure==="burden"?"Burden share":"Trial share";
  byId("legend").append(title);
  [...bins.labels,"No data"].forEach((label,i)=>{
    const item=document.createElement("span"), swatch=document.createElement("i");
    swatch.className="swatch";swatch.style.background=bins.colors[i]||"#aab1b4";item.append(swatch,label);byId("legend").append(item);
  });
  highlight();
}
function updateIncome(rows){
  const chart=byId("income-chart");chart.replaceChildren();
  const matched=rows.filter(r=>places.get(r.iso3).income_group);
  const all=totals(matched);
  for(const group of incomeGroups){
    const subtotal=totals(matched.filter(r=>places.get(r.iso3).income_group===group));
    const v=shares(subtotal,all), line=document.createElement("div");line.className="income-row";
    const groupName=document.createElement("strong");groupName.textContent=group;
    const track=document.createElement("div");track.className="track";track.setAttribute("aria-hidden","true");
    for(const kind of ["burden","research"]){if(v[kind]!=null){const dot=document.createElement("i");dot.className="dot "+kind;dot.style.left=v[kind]+"%";track.append(dot);}}
    const values=document.createElement("span");values.className="values";values.textContent=pct(v.burden)+" burden · "+pct(v.research)+" trials";
    line.append(groupName,track,values);chart.append(line);
  }
  const missing=rows.filter(r=>!places.get(r.iso3).income_group).map(r=>places.get(r.iso3).name);
  byId("income-note").textContent="Both shares use the "+matched.length+" locations with FY2024 income classifications. Locations without a classification: "+missing.join(", ")+".";
}
function updateDirectory(){
  const q=byId("search").value.trim().toLowerCase(), threshold=Number(byId("threshold").value), order=byId("order").value;
  const matches=orderedPlaces.filter(p=>p.eligible>=threshold && (p.name+" "+p.iso3).toLowerCase().includes(q));
  if(order!=="name")matches.sort((a,b)=>{
    const x=current.get(a.iso3),y=current.get(b.iso3);
    if(order==="count")return y.trials-x.trials;
    return order==="low"?x.gap-y.gap:y.gap-x.gap;
  });
  byId("found").textContent=matches.length+" of "+locations.length+" locations · Threshold uses eligible trials across all categories.";
  const body=byId("rows");body.replaceChildren();
  for(const p of matches){
    const r=current.get(p.iso3),tr=document.createElement("tr"), name=document.createElement("td"), btn=document.createElement("button");
    btn.textContent=p.name;btn.onclick=()=>{choose(p.iso3);byId("place").focus();};name.append(btn);tr.append(name);
    for(const value of [pct(r.burden),pct(r.research),gap(r.gap),count(r.trials),coverage(p)]){
      const td=document.createElement("td");td.textContent=value;tr.append(td);
    }
    body.append(tr);
  }
}
byId("cause").onchange=updateDisease;
byId("income-cause").onchange = event => {
  byId("cause").value = event.target.value;
  updateDisease();
};
byId("place").onchange=e=>choose(e.target.value);
byId("compare").onchange=updateComparison;
byId("measures").onclick=e=>{
  if(e.target.tagName!=="BUTTON")return;
  measure=e.target.value;
  for(const b of byId("measures").children)b.setAttribute("aria-pressed",String(b===e.target));
  updateMap();
};
byId("order").onchange=byId("threshold").onchange=byId("search").oninput=updateDirectory;

// Zoom around the map centre, allowing a drag to move across a zoomed map.
function moveMap(){
  offset.x=Math.min(0,Math.max(920*(1-scale),offset.x)); offset.y=Math.min(0,Math.max(456*(1-scale),offset.y));
  byId("land").setAttribute("transform","translate("+offset.x+","+offset.y+") scale("+scale+")");
  byId("map").classList.toggle("zoomed",scale>1);byId("minus").disabled=scale===1;byId("plus").disabled=scale>=4;
}
function zoom(next){const ratio=next/scale;offset={x:460+(offset.x-460)*ratio,y:228+(offset.y-228)*ratio};scale=next;moveMap();}
byId("plus").onclick=()=>zoom(Math.min(4,scale*2));byId("minus").onclick=()=>zoom(Math.max(1,scale/2));byId("reset").onclick=()=>zoom(1);
const map=byId("map");
map.onpointerdown=e=>{dragged=false;if(scale>1)drag={x:e.clientX,y:e.clientY,ox:offset.x,oy:offset.y};};
map.onpointermove=e=>{
  if(!drag)return;const dx=e.clientX-drag.x,dy=e.clientY-drag.y;
  if(Math.abs(dx)+Math.abs(dy)<4&&!dragged)return;dragged=true;map.setPointerCapture(e.pointerId);byId("tip").hidden=true;
  const units=920/map.getBoundingClientRect().width;offset={x:drag.ox+dx*units,y:drag.oy+dy*units};moveMap();
};
window.addEventListener("pointerup",()=>{drag=null;});map.onpointercancel=()=>{drag=null;};
updateDisease();moveMap();
