###############################################################################
#' Export advanced population projection analysis dashboard as HTML
#'
#' @description Generates a rich, self-contained \code{.html} analytical
#'   dashboard for comparing, diagnosing, and selecting population projection
#'   methods.  The dashboard provides method-comparison tools, convergence
#'   analysis, distribution diagnostics, and a structured ranking system —
#'   all filterable by major and minor area without requiring a Shiny server.
#'
#' @details
#' Five analytical tabs:
#' \describe{
#'   \item{\strong{Overview}}{KPI cards, population trajectory coloured by
#'     method, and an uncertainty fan (min–max band) per minor area.}
#'   \item{\strong{Method Comparison}}{Scatter X vs Y, relative divergence
#'     lines, and CV% bar showing inter-method disagreement.}
#'   \item{\strong{Growth Analysis}}{Average growth rate per method, growth
#'     distribution box-plot, and rank-stability bar chart.}
#'   \item{\strong{Distribution}}{Share dot-plot, stacked-bar 100%, and share
#'     deviation from cross-method mean.}
#'   \item{\strong{Data Table}}{Full searchable / downloadable projection table.}
#' }
#'
#' Sidebar filters are hierarchical: selecting a major area automatically
#' restricts the minor-area options to those belonging to the selected majors.
#' Each filter has a live search box and a clear button.
#'
#' @param df Data frame from \code{\link{methods_application}} or
#'   \code{\link{methods_application_n}}.  Required columns: those named in
#'   \code{area_vars}, plus \code{date}, \code{population}, \code{method}.
#' @param area_vars Character vector of area identifier columns, ordered from
#'   broadest (major) to finest (minor).  Default \code{c("area1", "area2")}.
#' @param census_data Optional data frame of observed census populations to
#'   overlay on trajectory charts.  Must contain the same area columns as
#'   \code{area_vars} plus \code{date} and \code{population}.  Default
#'   \code{NULL}.
#' @param path Output directory.  Created recursively if it does not exist.
#'   Default \code{getwd()}.
#' @param file_name Output file name without extension.
#'   Default \code{"pop_analysis_dashboard"}.
#' @param title Page title shown in the browser tab and header bar.
#'   Default \code{"Population Projection Analysis"}.
#'
#' @return Invisibly returns the full path to the written HTML file.
#'
#' @importFrom withr with_dir
#' @importFrom htmltools tagList tags div save_html HTML htmlEscape
#' @importFrom htmlwidgets saveWidget
#' @importFrom jsonlite toJSON
#' @importFrom DT datatable
#' @importFrom dplyr group_by summarise mutate arrange ungroup across all_of
#'   left_join filter select lag n distinct
#'
#' @export
export_pop_analysis <- function(
    df,
    area_vars   = c("area1", "area2"),
    census_data = NULL,
    path        = getwd(),
    file_name   = "pop_analysis_dashboard",
    title       = "Population Projection Analysis"
) {
  # ---- 0. validate ------------------------------------------------------------
  area_vars <- intersect(area_vars, names(df))
  if (length(area_vars) < 2L)
    stop("`area_vars` must resolve to at least 2 columns (major + minor).")
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)

  area_major <- area_vars[1L]
  area_minor <- area_vars[2L]
  out_path   <- file.path(path, paste0(file_name, ".html"))

  # ---- 1. pre-compute analytical datasets -------------------------------------

  # base projections aggregated to (major, minor, date, method)
  base_cols <- c(area_vars, "date", "method", "population")
  proj <- df[, intersect(base_cols, names(df)), drop = FALSE] |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(area_vars, "date", "method")))) |>
    dplyr::summarise(population = sum(.data$population, na.rm = TRUE),
                     .groups = "drop")

  # major-area totals per method + date
  major_totals <- proj |>
    dplyr::group_by(dplyr::across(dplyr::all_of(
      c(area_major, "date", "method")))) |>
    dplyr::summarise(total = sum(.data$population, na.rm = TRUE),
                     .groups = "drop")

  # shares
  proj_share <- proj |>
    dplyr::left_join(major_totals, by = c(area_major, "date", "method")) |>
    dplyr::mutate(share = .data$population / .data$total * 100)

  # growth rates (log, per year)
  proj_growth <- proj |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(area_vars, "method")))) |>
    dplyr::arrange(.data$date) |>
    dplyr::mutate(
      dt         = .data$date - dplyr::lag(.data$date),
      growth_log = (log(.data$population) - dplyr::lag(log(.data$population))) /
        .data$dt * 100
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(!is.na(.data$growth_log))

  # method divergence per (minor, date) — CV across methods
  proj_div <- proj |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(area_vars, "date")))) |>
    dplyr::summarise(
      pop_mean  = mean(.data$population, na.rm = TRUE),
      pop_sd    = stats::sd(.data$population, na.rm = TRUE),
      pop_min   = min(.data$population, na.rm = TRUE),
      pop_max   = max(.data$population, na.rm = TRUE),
      cv        = stats::sd(.data$population, na.rm = TRUE) /
        mean(.data$population, na.rm = TRUE) * 100,
      n_methods = dplyr::n(),
      .groups   = "drop"
    )

  # method list (wide format no longer needed – comparison done in JS from PROJ)
  methods_sorted <- sort(unique(proj$method))

  # fan (min/max/mean envelope across methods per minor area)
  fan <- proj_div |>
    dplyr::select(dplyr::all_of(
      c(area_vars, "date", "pop_min", "pop_max", "pop_mean")))

  # summary stats per method + date — keep area_major so the JS major filter
  # can match rows correctly (filterRows checks r[AREA_MAJOR])
  method_summary <- major_totals

  # hierarchy map: major -> vector of minors
  hier_df <- proj |>
    dplyr::select(dplyr::all_of(area_vars)) |>
    dplyr::distinct() |>
    dplyr::group_by(dplyr::across(dplyr::all_of(area_major))) |>
    dplyr::summarise(
      minors = list(sort(unique(.data[[area_minor]]))),
      .groups = "drop"
    )
  hier_list <- stats::setNames(hier_df$minors,
                                as.character(hier_df[[area_major]]))

  # ---- 2. unique filter values ------------------------------------------------
  all_major   <- sort(unique(as.character(proj[[area_major]])))
  all_minor   <- sort(unique(as.character(proj[[area_minor]])))
  all_methods <- methods_sorted

  # ---- 3. serialise to JSON ---------------------------------------------------
  to_j <- function(x) jsonlite::toJSON(x, dataframe = "rows",
                                        na = "null", auto_unbox = TRUE)
  proj_json        <- to_j(proj)
  proj_share_json  <- to_j(proj_share)
  proj_growth_json <- to_j(proj_growth)
  proj_div_json    <- to_j(proj_div)
  method_sum_json  <- to_j(method_summary)
  fan_json         <- to_j(fan)
  hier_json        <- jsonlite::toJSON(hier_list, auto_unbox = FALSE)
  census_json      <- if (!is.null(census_data)) to_j(census_data) else "[]"
  methods_json     <- jsonlite::toJSON(methods_sorted,  auto_unbox = FALSE)
  all_minor_json   <- jsonlite::toJSON(all_minor,        auto_unbox = FALSE)
  all_major_json   <- jsonlite::toJSON(all_major,        auto_unbox = FALSE)

  # ---- 4. DT table (via temp file) --------------------------------------------
  .widget_html <- function(widget) {
    tmp <- tempfile(fileext = ".html")
    on.exit(unlink(tmp), add = TRUE)
    htmlwidgets::saveWidget(widget, tmp, selfcontained = TRUE)
    paste(readLines(tmp, warn = FALSE), collapse = "\n")
  }
  tbl_html <- .widget_html(
    DT::datatable(
      proj,
      extensions = "Buttons",
      options    = list(dom = "Bfrtip", buttons = list("csv", "excel"),
                        pageLength = 50, scrollX = TRUE,
                        autoWidth = TRUE, searching = TRUE),
      rownames   = FALSE
    )
  )

  # ---- 5. CSS -----------------------------------------------------------------
  css <- '
    :root {
      --accent:#1a6b9a; --accent2:#e07b39; --dark:#1e2d3b;
      --light:#f4f7fb;  --border:#dce3ec;  --text:#2c3e50;
      --muted:#7f8c9a;  --green:#27ae60;   --red:#e74c3c;
    }
    *,*::before,*::after { box-sizing:border-box; margin:0; padding:0; }
    body { font-family:"Inter","Roboto",sans-serif;
           background:var(--light); color:var(--text); }
    /* header */
    .hdr { background:var(--dark); color:#fff; padding:0 24px; height:54px;
           display:flex; align-items:center; gap:14px;
           box-shadow:0 2px 8px rgba(0,0,0,.3);
           position:sticky; top:0; z-index:200; }
    .hdr h1 { font-size:1.05rem; font-weight:700; letter-spacing:.02em; }
    .hdr .badge { background:var(--accent); color:#fff; font-size:.68rem;
                  padding:2px 8px; border-radius:10px; font-weight:700; }
    /* layout */
    .layout { display:flex; min-height:calc(100vh - 54px); }
    .sidebar { width:250px; flex-shrink:0; background:#fff;
               border-right:1px solid var(--border); padding:14px 10px 20px;
               overflow-y:auto; position:sticky; top:54px;
               height:calc(100vh - 54px); }
    .content { flex:1; padding:20px; min-width:0; overflow-x:hidden; }
    /* filter blocks */
    .filter-block { margin-bottom:10px; }
    .filter-header { display:flex; align-items:center;
                     justify-content:space-between; margin-bottom:3px; }
    .filter-title { font-size:.67rem; font-weight:700; color:var(--accent);
                    text-transform:uppercase; letter-spacing:.08em; }
    .filter-clear { font-size:.65rem; color:var(--muted); cursor:pointer;
                    background:none; border:none; padding:1px 5px;
                    border-radius:3px; }
    .filter-clear:hover { background:#fee; color:var(--red); }
    .filter-search { width:100%; padding:4px 7px; font-size:.75rem;
                     border:1px solid var(--border); border-radius:5px;
                     margin-bottom:3px; color:var(--text); background:#fff; }
    .filter-search:focus { outline:none; border-color:var(--accent); }
    .cb-group { max-height:120px; overflow-y:auto; padding:3px 5px;
                background:var(--light); border:1px solid var(--border);
                border-radius:5px; }
    .cb-label { display:flex; align-items:center; gap:6px; padding:2px 0;
                font-size:.76rem; cursor:pointer; color:var(--text); }
    .cb-label:hover { color:var(--accent); }
    .cb-label.hidden { display:none !important; }
    .cb-input { accent-color:var(--accent); flex-shrink:0; }
    /* radio selected state: bold label */
    input[type="radio"].cb-input:checked + .cb-text {
      font-weight:700; color:var(--accent);
    }
    .sb-divider { border:none; border-top:1px solid var(--border); margin:10px 0; }
    .sb-apply { width:100%; margin-top:8px; padding:8px; background:var(--accent);
                color:#fff; border:none; border-radius:6px; font-size:.82rem;
                font-weight:700; cursor:pointer; }
    .sb-apply:hover { background:var(--dark); }
    /* tabs */
    .tab-bar { display:flex; border-bottom:2px solid var(--border);
               margin-bottom:20px; flex-wrap:wrap; }
    .tab-btn { padding:9px 14px; border:none; background:none; cursor:pointer;
               font-size:.84rem; color:var(--muted); font-weight:500;
               border-bottom:2px solid transparent; margin-bottom:-2px;
               transition:all .15s; white-space:nowrap; }
    .tab-btn:hover { color:var(--accent); }
    .tab-btn.active { color:var(--accent);
                      border-bottom-color:var(--accent); font-weight:700; }
    .tab-pane { display:none; }
    .tab-pane.active { display:block; }
    /* KPI */
    .kpi-row { display:grid; gap:12px; margin-bottom:18px;
               grid-template-columns:repeat(auto-fit,minmax(150px,1fr)); }
    .kpi { background:#fff; border-radius:10px; padding:14px 16px;
           border:1px solid var(--border);
           box-shadow:0 1px 4px rgba(0,0,0,.06); }
    .kpi .lbl { font-size:.67rem; color:var(--muted); text-transform:uppercase;
                letter-spacing:.07em; }
    .kpi .val { font-size:1.35rem; font-weight:700; color:var(--dark);
                margin:4px 0 2px; line-height:1; }
    .kpi .sub { font-size:.71rem; color:var(--muted); }
    .up { color:var(--green); } .dn { color:var(--red); }
    /* cards */
    .row-2 { display:grid; grid-template-columns:1fr 1fr; gap:14px;
              margin-bottom:14px; }
    @media(max-width:960px){ .row-2 { grid-template-columns:1fr; } }
    .card { background:#fff; border-radius:10px; border:1px solid var(--border);
            box-shadow:0 1px 4px rgba(0,0,0,.06); padding:14px;
            margin-bottom:14px; }
    .card-title { font-size:.74rem; font-weight:700; color:var(--dark);
                  text-transform:uppercase; letter-spacing:.06em;
                  margin-bottom:3px; }
    .card-sub { font-size:.69rem; color:var(--muted); margin-bottom:8px; }
    .plt    { width:100%; height:400px; }
    .plt-lg { width:100%; height:470px; }
    .plt-sm { width:100%; height:320px; }
    /* comparison */
    .cmp-row { display:flex; gap:12px; align-items:center; flex-wrap:wrap;
               margin-bottom:12px; background:#fff; padding:10px 14px;
               border-radius:8px; border:1px solid var(--border); }
    .cmp-row label { font-size:.77rem; color:var(--muted); font-weight:600; }
    .cmp-row select { padding:5px 8px; border:1px solid var(--border);
                      border-radius:5px; font-size:.79rem; min-width:155px; }
    .info { font-size:.69rem; color:var(--muted); font-style:italic; margin-top:5px; }
  '

  # ---- 6. JS ------------------------------------------------------------------
  js <- paste0('
const PROJ   = ', proj_json,        ';
const SHARE  = ', proj_share_json,  ';
const GROWTH = ', proj_growth_json, ';
const DIV    = ', proj_div_json,    ';
const MSUM   = ', method_sum_json,  ';
const FAN    = ', fan_json,         ';
const CENSUS = ', census_json,      ';
const HIER   = ', hier_json,        ';
const ALL_MINOR   = ', all_minor_json,   ';
const ALL_MAJOR   = ', all_major_json,   ';
const ALL_METHODS = ', methods_json,     ';
const AREA_MAJOR  = "', area_major, '";
const AREA_MINOR  = "', area_minor, '";

// ---- Colours ----------------------------------------------------------------
const PAL_M=["#1a6b9a","#e07b39","#27ae60","#c0392b","#8e44ad","#16a085",
             "#d35400","#2980b9","#f39c12","#7f8c8d","#2ecc71","#e74c3c",
             "#3498db","#e67e22","#1abc9c","#6c3483","#1a5276","#784212"];
const PAL_A=["#264653","#2a9d8f","#e9c46a","#f4a261","#e76f51","#457b9d",
             "#6d6875","#b5838d","#023047","#219ebc","#8ecae6","#ffb703",
             "#fb8500","#023e8a","#ef233c","#8d99ae","#2b2d42"];
const _mi={}, _ai={};
function colM(m){ if(_mi[m]===undefined)_mi[m]=Object.keys(_mi).length;
                  return PAL_M[_mi[m]%PAL_M.length]; }
function colA(a){ if(_ai[a]===undefined)_ai[a]=Object.keys(_ai).length;
                  return PAL_A[_ai[a]%PAL_A.length]; }

const CFG={ displayModeBar:true, scrollZoom:true, responsive:true,
            modeBarButtonsToRemove:["lasso2d","select2d"] };

function BL(extra={}){ return Object.assign({
  font:{ family:"Inter,Roboto,sans-serif", size:11 },
  plot_bgcolor:"#fff", paper_bgcolor:"#fff",
  margin:{ t:36, b:72, l:65, r:20 },
  hovermode:"closest",
  legend:{ orientation:"h", y:-0.28, font:{ size:10 } }
}, extra); }

// ---- Filter helpers ---------------------------------------------------------
function getChecked(group){
  return Array.from(
    document.querySelectorAll(`.cb-input[data-group="${group}"]:checked`)
  ).map(el=>el.value);
}

// Reset radio group to first option and trigger sync
function clearRadio(group){
  const radios = document.querySelectorAll(`.cb-input[data-group="${group}"]`);
  radios.forEach((rb, i) => {
    rb.checked = (i === 0);
    rb.closest(".cb-label").classList.remove("hidden");
    rb.closest(".cb-label").style.display = "";
  });
  const inp = document.querySelector(`input[data-searchgroup="${group}"]`);
  if(inp) inp.value = "";
  syncMinors();
}

// Hierarchical sync: radio major selection controls visible minors
function syncMinors(){
  const selMaj = getChecked(AREA_MAJOR);  // always length 1 (radio)
  let valid = new Set();
  if(selMaj.length === 0){
    ALL_MINOR.forEach(m => valid.add(m));
  } else {
    selMaj.forEach(maj => { (HIER[maj]||[]).forEach(mn => valid.add(mn)); });
  }
  // Show/hide minors and re-check all visible ones
  document.querySelectorAll(`.cb-input[data-group="${AREA_MINOR}"]`).forEach(cb => {
    const lbl = cb.closest(".cb-label");
    if(valid.has(cb.value)){
      lbl.style.display = "";
      cb.checked = true;   // auto-select all minors of the chosen major
    } else {
      lbl.style.display = "none";
      cb.checked = false;
    }
  });
  applyFilters();
}

function filterRows(rows, useMaj=true, useMin=true, useMeth=true){
  const maj = useMaj  ? getChecked(AREA_MAJOR) : [];
  const min = useMin  ? getChecked(AREA_MINOR)  : [];
  const mth = useMeth ? getChecked("method")    : [];
  return rows.filter(r=>{
    if(maj.length && !maj.includes(String(r[AREA_MAJOR]))) return false;
    if(min.length && !min.includes(String(r[AREA_MINOR])))  return false;
    if(mth.length && !mth.includes(r.method))               return false;
    return true;
  });
}

// Live search within each filter block
function filterSearch(inp){
  const q   = inp.value.toLowerCase();
  const grp = inp.dataset.searchgroup;
  document.querySelectorAll(`.cb-label[data-labelgroup="${grp}"]`).forEach(lbl=>{
    if(lbl.style.display==="none") return; // already hidden by hierarchy
    const txt = lbl.querySelector(".cb-text").textContent.toLowerCase();
    lbl.classList.toggle("hidden", q!==""&&!txt.includes(q));
  });
}

// Clear all checkboxes in a group (re-check all, restore visibility)
function clearFilter(group){
  document.querySelectorAll(`.cb-input[data-group="${group}"]`).forEach(cb=>{
    cb.checked=true;
    const lbl=cb.closest(".cb-label");
    lbl.style.display="";
    lbl.classList.remove("hidden");
  });
  const inp=document.querySelector(`input[data-searchgroup="${group}"]`);
  if(inp) inp.value="";
  applyFilters();
}

// ---- Number formatting ------------------------------------------------------
function fmt(n,d=0){ if(n==null||isNaN(n))return"-";
  return n.toLocaleString("en-US",{maximumFractionDigits:d}); }
function fmtP(n,d=1){ if(n==null||isNaN(n))return"-"; return n.toFixed(d)+"%"; }

// ============================================================================
// TAB 1 — OVERVIEW
// ============================================================================
function drawOverview(){
  // Trajectory uses only major + method filter (no minor) to show total
  const trajRows = filterRows(MSUM, true, false, true);
  // Fan and minor charts use full filter
  const fanRows  = filterRows(DIV,  true, true,  false);

  // KPI cards
  const dates   = [...new Set(trajRows.map(r=>r.date))].sort((a,b)=>a-b);
  if(!dates.length){
    document.getElementById("kpi-row").innerHTML=
      `<div class="kpi"><div class="lbl">No data</div>
       <div class="val">—</div></div>`;
    Plotly.react("plt-traj",[],BL(),CFG);
    Plotly.react("plt-fan", [],BL(),CFG);
    return;
  }
  const firstDt=dates[0], lastDt=dates[dates.length-1];

  const tL={}, tF={};
  trajRows.forEach(r=>{
    if(r.date===lastDt)  tL[r.method]=(tL[r.method]||0)+r.total;
    if(r.date===firstDt) tF[r.method]=(tF[r.method]||0)+r.total;
  });
  const vL=Object.values(tL), vF=Object.values(tF);
  const mL=vL.length?vL.reduce((a,b)=>a+b,0)/vL.length:0;
  const mF=vF.length?vF.reduce((a,b)=>a+b,0)/vF.length:0;
  const growth=mF>0?(mL/mF-1)*100:0;
  const cv=vL.length>1
    ?Math.sqrt(vL.reduce((s,v)=>s+Math.pow(v-mL,2),0)/vL.length)/mL*100:0;
  const nM=[...new Set(filterRows(PROJ,true,true,true).map(r=>r.method))].length;
  const nA=[...new Set(filterRows(PROJ,true,true,true).map(r=>r[AREA_MINOR]))].length;
  const upDn=growth>=0
    ?`<span class="up">▲ ${fmtP(growth)}</span>`
    :`<span class="dn">▼ ${fmtP(Math.abs(growth))}</span>`;

  document.getElementById("kpi-row").innerHTML=`
    <div class="kpi"><div class="lbl">Mean projected total</div>
      <div class="val">${fmt(mL)}</div>
      <div class="sub">Year ${lastDt}</div></div>
    <div class="kpi"><div class="lbl">Total growth</div>
      <div class="val">${upDn}</div>
      <div class="sub">${firstDt} → ${lastDt}</div></div>
    <div class="kpi"><div class="lbl">Method spread (CV)</div>
      <div class="val">${fmtP(cv)}</div>
      <div class="sub">Across methods at ${lastDt}</div></div>
    <div class="kpi"><div class="lbl">Methods / areas</div>
      <div class="val">${nM} / ${nA}</div>
      <div class="sub">Selected</div></div>`;

  // Trajectory traces — aggregate (sum) across selected major areas per method+date
  const tgAgg={};
  trajRows.forEach(r=>{
    const k=r.method+"|"+r.date;
    if(!tgAgg[k]) tgAgg[k]={method:r.method,date:r.date,total:0};
    tgAgg[k].total+=r.total;
  });
  const tg={};
  Object.values(tgAgg).forEach(v=>{
    if(!tg[v.method]) tg[v.method]={x:[],y:[]};
    tg[v.method].x.push(v.date);
    tg[v.method].y.push(v.total);
  });
  const trajTraces=Object.entries(tg).sort(([a],[b])=>a.localeCompare(b))
    .map(([m,g])=>({ x:g.x,y:g.y, mode:"lines+markers",type:"scatter",name:m,
      line:{width:2.5,color:colM(m)},marker:{size:6},
      hovertemplate:`<b>${m}</b><br>%{x}: %{y:,.0f}<extra></extra>` }));

  if(CENSUS.length){
    const cg={};
    filterRows(CENSUS,true,false,false).forEach(r=>{cg[r.date]=(cg[r.date]||0)+r.population;});
    const cx=Object.keys(cg).map(Number).sort((a,b)=>a-b);
    trajTraces.push({ x:cx, y:cx.map(d=>cg[d]), mode:"markers",type:"scatter",
      name:"Observed (census)",
      marker:{size:11,symbol:"diamond",color:"#c0392b",line:{color:"#fff",width:2}},
      hovertemplate:"Census %{x}: %{y:,.0f}<extra></extra>" });
  }

  Plotly.react("plt-traj", trajTraces, BL({
    title:{text:"Projected Major-Area Total by Method",font:{size:13}},
    xaxis:{title:"Year"}, yaxis:{title:"Population",rangemode:"tozero"}
  }), CFG);

  // ---- Fan by minor area: band = min–max across selected methods -------------
  // Built directly from filtered PROJ so method filter is respected
  const projForFan = filterRows(PROJ, true, true, true);
  const fanByArea2 = {};
  projForFan.forEach(r => {
    const a = String(r[AREA_MINOR]);
    if(!fanByArea2[a]) fanByArea2[a] = {};
    if(!fanByArea2[a][r.date]) fanByArea2[a][r.date] = [];
    fanByArea2[a][r.date].push(r.population);
  });
  const fanTraces2 = [];
  Object.entries(fanByArea2)
    .sort(([a],[b]) => a.localeCompare(b))
    .forEach(([a, byDate]) => {
      const col = colA(a);
      const dts  = Object.keys(byDate).map(Number).sort((x,y) => x-y);
      const lo   = dts.map(d => Math.min(...byDate[d]));
      const hi   = dts.map(d => Math.max(...byDate[d]));
      const mean = dts.map(d => byDate[d].reduce((s,v)=>s+v,0)/byDate[d].length);
      // shaded band (min–max across methods)
      fanTraces2.push({
        x: [...dts, ...[...dts].reverse()],
        y: [...hi,  ...[...lo].reverse()],
        fill: "toself", fillcolor: col+"30",
        line: {color:"transparent"}, type: "scatter",
        name: a+" range", showlegend: false, hoverinfo: "skip"
      });
      // mean line
      fanTraces2.push({
        x: dts, y: mean, mode: "lines", type: "scatter", name: a,
        line: {color:col, width:2.2},
        hovertemplate: a+" — mean across methods<br>%{x}: %{y:,.0f}<extra></extra>"
      });
    });
  Plotly.react("plt-fan", fanTraces2, BL({
    title: {text:"Population Variation by Minor Area (band=min–max across methods, line=mean)",
            font:{size:13}},
    xaxis: {title:"Year"}, yaxis: {title:"Population", rangemode:"tozero"}
  }), CFG);
}

// ============================================================================
// TAB 2 — METHOD COMPARISON
// ============================================================================
function drawComparison(){
  const mx = document.getElementById("sel-mx").value;
  const my = document.getElementById("sel-my").value;
  if(!mx || !my){
    ["plt-sc-xy","plt-div"].forEach(id=>Plotly.react(id,[],BL(),CFG));
    return;
  }

  // Build lookup: { area|date -> { mx: val, my: val } } from filtered PROJ
  const projFiltered = filterRows(PROJ);   // respects all sidebar filters
  const lookup = {};
  projFiltered.forEach(r => {
    if(r.method !== mx && r.method !== my) return;
    const k = r[AREA_MINOR] + "|" + r.date;
    if(!lookup[k]) lookup[k] = { area: r[AREA_MINOR], date: r.date, vx: null, vy: null };
    if(r.method === mx) lookup[k].vx = r.population;
    if(r.method === my) lookup[k].vy = r.population;
  });

  // Keep only rows that have both X and Y
  const paired = Object.values(lookup).filter(r => r.vx != null && r.vy != null);
  const dates  = [...new Set(paired.map(r => r.date))].sort((a,b) => a-b);

  if(!dates.length || !paired.length){
    ["plt-sc-xy","plt-div"].forEach(id=>Plotly.react(id,[],BL({
      title:{text:"No data — select two different methods",font:{size:12}}
    }),CFG));
    return;
  }

  // ---- Scatter X vs Y -------------------------------------------------------
  const scTraces = dates.map(dt => {
    const s = paired.filter(r => r.date === dt);
    return {
      x: s.map(r => r.vx), y: s.map(r => r.vy),
      text: s.map(r => r.area),
      mode: "markers", type: "scatter", name: String(dt),
      marker: { size: 9, opacity: .8 },
      hovertemplate: "%{text}<br>X: %{x:,.0f}<br>Y: %{y:,.0f}<extra></extra>"
    };
  });
  const allV = paired.flatMap(r => [r.vx, r.vy]);
  const vMin = Math.min(...allV), vMax = Math.max(...allV);
  scTraces.push({
    x:[vMin,vMax], y:[vMin,vMax], mode:"lines", type:"scatter",
    name:"y = x", line:{dash:"dash",color:"#e74c3c",width:1.5}, hoverinfo:"skip"
  });
  Plotly.react("plt-sc-xy", scTraces, BL({
    title: { text: mx + "  vs  " + my, font:{size:12} },
    xaxis: { title: mx, rangemode:"tozero" },
    yaxis: { title: my, rangemode:"tozero" }
  }), CFG);

  // ---- Relative divergence (Y − X) / X × 100 per minor area ----------------
  const areas = [...new Set(paired.map(r => r.area))];
  const divTraces = areas.map(a => {
    const s = paired.filter(r => r.area === a && r.vx > 0)
                    .sort((p,q) => p.date - q.date);
    return {
      x: s.map(r => r.date),
      y: s.map(r => (r.vy - r.vx) / r.vx * 100),
      mode: "lines+markers", type: "scatter", name: a,
      line: { color: colA(a), width:1.8 }, marker: { size:5 },
      hovertemplate: a + "<br>%{x}: %{y:.2f}%<extra></extra>"
    };
  });
  divTraces.push({
    x:[dates[0], dates[dates.length-1]], y:[0,0],
    mode:"lines", type:"scatter", showlegend:false,
    line:{dash:"dot",color:"#aaa",width:1}, hoverinfo:"skip"
  });
  Plotly.react("plt-div", divTraces, BL({
    title: { text:"Relative Divergence: ("+my+" − "+mx+") / "+mx+" × 100", font:{size:12} },
    xaxis: { title:"Year" }, yaxis: { title:"Diff (%)" }
  }), CFG);

}

// ============================================================================
// TAB 3 — GROWTH ANALYSIS
// ============================================================================
function drawGrowth(){
  const rows=filterRows(GROWTH);
  const projRows=filterRows(PROJ);
  const methods=[...new Set(rows.map(r=>r.method))].sort();

  // Average growth line
  const ag={};
  rows.forEach(r=>{
    const k=r.method+"|"+r.date;
    if(!ag[k]) ag[k]={s:0,n:0,m:r.method,d:r.date};
    ag[k].s+=r.growth_log; ag[k].n++;
  });
  const byM={};
  Object.values(ag).forEach(v=>{
    if(!byM[v.m]) byM[v.m]={x:[],y:[]};
    byM[v.m].x.push(v.d); byM[v.m].y.push(v.s/v.n);
  });
  Plotly.react("plt-gr-line",
    Object.entries(byM).sort(([a],[b])=>a.localeCompare(b)).map(([m,g])=>({
      x:g.x,y:g.y,mode:"lines+markers",type:"scatter",name:m,
      line:{width:2,color:colM(m)},marker:{size:5},
      hovertemplate:`<b>${m}</b><br>%{x}: %{y:.3f}%/yr<extra></extra>`
    })),
    BL({title:{text:"Avg Annual Growth Rate by Method (%/yr, log)",font:{size:12}},
        xaxis:{title:"Year"},yaxis:{title:"%/yr"}}),CFG);

  // Box-plot
  Plotly.react("plt-gr-box",
    methods.map(m=>{ const s=rows.filter(r=>r.method===m);
      return { y:s.map(r=>r.growth_log),x:s.map(r=>r.method),
               type:"box",name:m,boxpoints:"outliers",
               marker:{color:colM(m),size:3},line:{color:colM(m)},
               hovertemplate:m+"<br>%{y:.3f}%<extra></extra>" }; }),
    BL({title:{text:"Growth Rate Distribution Across Minor Areas",font:{size:12}},
        xaxis:{title:"Method",tickangle:-30},yaxis:{title:"%/yr"},
        showlegend:false,margin:{t:36,b:110,l:65,r:20}}),CFG);

  // Rank stability
  const dates=[...new Set(projRows.map(r=>r.date))].sort((a,b)=>a-b);
  const lastDt=dates[dates.length-1];
  const rankMap={};
  methods.forEach(m=>{
    [...projRows.filter(r=>r.method===m&&r.date===lastDt)]
      .sort((a,b)=>b.population-a.population)
      .forEach((r,i)=>{
        const a=String(r[AREA_MINOR]);
        if(!rankMap[a]) rankMap[a]={};
        rankMap[a][m]=i+1;
      });
  });
  const stab=Object.entries(rankMap).map(([a,rk])=>{
    const v=Object.values(rk);
    return {area:a,range:Math.max(...v)-Math.min(...v),lo:Math.min(...v),hi:Math.max(...v)};
  }).sort((a,b)=>b.range-a.range);
  Plotly.react("plt-rank",[{
    x:stab.map(r=>r.area),y:stab.map(r=>r.range),type:"bar",
    text:stab.map(r=>`(${r.lo}–${r.hi})`),textposition:"outside",
    marker:{color:stab.map(r=>r.range),
            colorscale:[[0,"#27ae60"],[.5,"#f1c40f"],[1,"#e74c3c"]],
            showscale:true,colorbar:{title:"Positions",thickness:12}},
    hovertemplate:"%{x}<br>Range: %{y} positions<extra></extra>"
  }],BL({title:{text:`Rank Stability of Minor Areas at ${lastDt} (0=stable)`,font:{size:12}},
         xaxis:{title:"Minor Area",tickangle:-35},yaxis:{title:"Rank range"},
         showlegend:false,margin:{t:36,b:110,l:65,r:20}}),CFG);
}

// ============================================================================
// TAB 4 — DISTRIBUTION
// ============================================================================
function drawDistribution(){
  const rows=filterRows(SHARE);
  const dates=[...new Set(rows.map(r=>r.date))].sort((a,b)=>a-b);
  const lastDt=dates[dates.length-1];
  const methods=[...new Set(rows.map(r=>r.method))].sort();
  const minors=[...new Set(rows.map(r=>r[AREA_MINOR]))].sort();

  Plotly.react("plt-dot",
    methods.map(m=>{ const s=rows.filter(r=>r.method===m);
      return { x:s.map(r=>r.date),y:s.map(r=>r.share),text:s.map(r=>r[AREA_MINOR]),
               mode:"markers",type:"scatter",name:m,
               marker:{size:8,color:colM(m),opacity:.75},
               hovertemplate:"%{text}<br>%{x}: %{y:.2f}%<extra></extra>" }; }),
    BL({title:{text:"Minor-Area Share of Major Total by Method",font:{size:12}},
        xaxis:{title:"Year"},yaxis:{title:"Share (%)"}}),CFG);

  Plotly.react("plt-stack",
    minors.map(a=>{ const s=methods.map(m=>{
        const f=rows.find(r=>r[AREA_MINOR]===a&&r.method===m&&r.date===lastDt);
        return f?f.share:0; });
      return { x:methods,y:s,type:"bar",name:a,marker:{color:colA(a)},
               hovertemplate:a+"<br>%{x}: %{y:.2f}%<extra></extra>" }; }),
    BL({title:{text:`Minor-Area Share by Method at ${lastDt} (stacked=100%)`,font:{size:12}},
        xaxis:{title:"Method",tickangle:-30},yaxis:{title:"Share (%)"},
        barmode:"stack",margin:{t:36,b:110,l:65,r:20}}),CFG);

  const meanSh={};
  rows.filter(r=>r.date===lastDt).forEach(r=>{
    const k=r[AREA_MINOR];
    if(!meanSh[k]) meanSh[k]={s:0,n:0};
    meanSh[k].s+=r.share; meanSh[k].n++;
  });
  Object.keys(meanSh).forEach(k=>meanSh[k]=meanSh[k].s/meanSh[k].n);
  Plotly.react("plt-delta",
    methods.map(m=>{
      const s=rows.filter(r=>r.method===m&&r.date===lastDt)
        .sort((a,b)=>a[AREA_MINOR].localeCompare(b[AREA_MINOR]));
      return { x:s.map(r=>r[AREA_MINOR]),
               y:s.map(r=>r.share-(meanSh[r[AREA_MINOR]]||0)),
               type:"bar",name:m,marker:{color:colM(m)},
               hovertemplate:m+"<br>%{x}: %{y:.3f} pp<extra></extra>" }; }),
    BL({title:{text:`Share Deviation from Cross-Method Mean at ${lastDt} (pp)`,font:{size:12}},
        xaxis:{title:"Minor Area",tickangle:-35},yaxis:{title:"Δ Share (pp)"},
        barmode:"group",margin:{t:36,b:110,l:65,r:20}}),CFG);
}

// ============================================================================
// MASTER UPDATE + TAB SWITCH
// ============================================================================
function applyFilters(){
  const active=document.querySelector(".tab-btn.active");
  redrawTab(active?active.dataset.tab:"tab-overview");
}

function redrawTab(id){
  if(id==="tab-overview")      drawOverview();
  else if(id==="tab-comparison")  drawComparison();
  else if(id==="tab-growth")      drawGrowth();
  else if(id==="tab-distribution") drawDistribution();
}

function showTab(id){
  document.querySelectorAll(".tab-pane").forEach(p=>p.classList.remove("active"));
  document.querySelectorAll(".tab-btn").forEach(b=>b.classList.remove("active"));
  document.getElementById(id).classList.add("active");
  document.querySelector(`[data-tab="${id}"]`).classList.add("active");
  redrawTab(id);
  requestAnimationFrame(()=>{
    document.querySelectorAll(`#${id} .plt,#${id} .plt-lg,#${id} .plt-sm`)
      .forEach(el=>{ if(el.id) Plotly.Plots.resize(el.id); });
  });
}

// ============================================================================
// INIT
// ============================================================================
document.addEventListener("DOMContentLoaded",()=>{
  const sx=document.getElementById("sel-mx");
  const sy=document.getElementById("sel-my");
  ALL_METHODS.forEach((m,i)=>{
    [sx,sy].forEach(sel=>{
      const o=document.createElement("option");
      o.value=m; o.textContent=m;
      if(sel===sx&&i===0)                      o.selected=true;
      if(sel===sy&&i===ALL_METHODS.length-1)   o.selected=true;
      sel.appendChild(o);
    });
  });
  ALL_METHODS.forEach(m=>colM(m));
  ALL_MINOR.forEach(a=>colA(a));
  // Sync minor area filter to match the initially selected major (first radio).
  // syncMinors() calls applyFilters() -> drawOverview() internally, so no
  // extra drawOverview() call is needed here.
  syncMinors();
});
')

  # ---- 7. sidebar HTML --------------------------------------------------------
  make_filter_block <- function(group_id, label, values, onchange_js) {
    cb_items <- paste0(
      '<label class="cb-label" data-labelgroup="', group_id, '">',
      '<input type="checkbox" class="cb-input" data-group="', group_id,
      '" value="', htmltools::htmlEscape(as.character(values)),
      '" checked onchange="', onchange_js, '"> ',
      '<span class="cb-text">',
      htmltools::htmlEscape(as.character(values)), '</span></label>',
      collapse = "\n"
    )
    paste0(
      '<div class="filter-block">',
        '<div class="filter-header">',
          '<span class="filter-title">', htmltools::htmlEscape(label), '</span>',
          '<button class="filter-clear" ',
          'onclick="clearFilter(\'', group_id, '\')">&#10005; clear</button>',
        '</div>',
        '<input class="filter-search" type="text" placeholder="Search..." ',
        'data-searchgroup="', group_id, '" oninput="filterSearch(this)">',
        '<div class="cb-group">', cb_items, '</div>',
      '</div>'
    )
  }

  # Radio filter block (single-select) — used for Major Area
  make_radio_block <- function(group_id, label, values, onchange_js) {
    radio_items <- paste0(
      '<label class="cb-label" data-labelgroup="', group_id, '">',
      '<input type="radio" class="cb-input" name="radio_', group_id,
      '" data-group="', group_id,
      '" value="', htmltools::htmlEscape(as.character(values)),
      '"', ifelse(seq_along(values) == 1L, " checked", ""),
      ' onchange="', onchange_js, '"> ',
      '<span class="cb-text">',
      htmltools::htmlEscape(as.character(values)), '</span></label>',
      collapse = "\n"
    )
    paste0(
      '<div class="filter-block">',
        '<div class="filter-header">',
          '<span class="filter-title">', htmltools::htmlEscape(label), '</span>',
          '<button class="filter-clear" ',
          'onclick="clearRadio(\'', group_id, '\')">&#8635; reset</button>',
        '</div>',
        '<input class="filter-search" type="text" placeholder="Search..." ',
        'data-searchgroup="', group_id, '" oninput="filterSearch(this)">',
        '<div class="cb-group">', radio_items, '</div>',
      '</div>'
    )
  }

  sidebar_html <- paste0(
    make_radio_block(area_major, paste("Major Area (", area_major, ")"),
                     all_major, "syncMinors()"),
    make_filter_block(area_minor, paste("Minor Area (", area_minor, ")"),
                      all_minor, "applyFilters()"),
    make_filter_block("method", "Method", all_methods, "applyFilters()"),
    '<hr class="sb-divider">',
    '<button class="sb-apply" onclick="applyFilters()">&#8635; Apply Filters</button>'
  )

  # ---- 8. assemble page -------------------------------------------------------
  page <- htmltools::tagList(
    htmltools::tags$html(lang = "en",
      htmltools::tags$head(
        htmltools::tags$meta(charset = "UTF-8"),
        htmltools::tags$meta(name = "viewport",
                             content = "width=device-width,initial-scale=1"),
        htmltools::tags$title(title),
        htmltools::tags$link(rel = "stylesheet",
          href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700&display=swap"),
        htmltools::tags$script(src = "https://cdn.plot.ly/plotly-2.27.0.min.js"),
        htmltools::tags$style(htmltools::HTML(css))
      ),
      htmltools::tags$body(
        htmltools::div(class = "hdr",
          htmltools::tags$h1(title),
          htmltools::tags$span(class = "badge",
                               paste(length(all_methods), "methods"))),
        htmltools::div(class = "layout",
          htmltools::div(class = "sidebar", htmltools::HTML(sidebar_html)),
          htmltools::div(class = "content",
            htmltools::div(class = "tab-bar",
              htmltools::tags$button(class="tab-btn active",
                `data-tab`="tab-overview",
                onclick="showTab('tab-overview')","🏠 Overview"),
              htmltools::tags$button(class="tab-btn",
                `data-tab`="tab-comparison",
                onclick="showTab('tab-comparison')","↔ Comparison"),
              htmltools::tags$button(class="tab-btn",
                `data-tab`="tab-growth",
                onclick="showTab('tab-growth')","📈 Growth"),
              htmltools::tags$button(class="tab-btn",
                `data-tab`="tab-distribution",
                onclick="showTab('tab-distribution')","🧱 Distribution"),
              htmltools::tags$button(class="tab-btn",
                `data-tab`="tab-data",
                onclick="showTab('tab-data')","📋 Data")
            ),
            # OVERVIEW
            htmltools::div(id="tab-overview",class="tab-pane active",
              htmltools::div(id="kpi-row",class="kpi-row"),
              htmltools::div(class="card",
                htmltools::div(class="card-title","Projected Total by Method"),
                htmltools::div(class="card-sub",
                  "Major-area sum per method. Census points overlaid if provided."),
                htmltools::div(id="plt-traj",class="plt-lg")),
              htmltools::div(class="card",
                htmltools::div(class="card-title","Population Variation by Minor Area"),
                htmltools::div(class="card-sub",
                  "Band = min–max across selected methods per minor area. Line = mean. Colour = area."),
                htmltools::div(id="plt-fan",class="plt-lg"))
            ),
            # COMPARISON
            htmltools::div(id="tab-comparison",class="tab-pane",
              htmltools::div(class="cmp-row",
                htmltools::tags$label(`for`="sel-mx","Method X:"),
                htmltools::tags$select(id="sel-mx",onchange="drawComparison()"),
                htmltools::tags$label(`for`="sel-my","Method Y:"),
                htmltools::tags$select(id="sel-my",onchange="drawComparison()")),
              htmltools::div(class="row-2",
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Scatter X vs Y"),
                  htmltools::div(class="card-sub",
                    "Each point = one minor area at one date. Dashed = perfect agreement."),
                  htmltools::div(id="plt-sc-xy",class="plt")),
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Relative Divergence (Y−X)/X×100"),
                  htmltools::div(class="card-sub",
                    "Positive = Y projects more than X. One line per minor area."),
                  htmltools::div(id="plt-div",class="plt"))),
            ),
            # GROWTH
            htmltools::div(id="tab-growth",class="tab-pane",
              htmltools::div(class="card",
                htmltools::div(class="card-title","Average Annual Growth Rate"),
                htmltools::div(class="card-sub",
                  "Mean across selected minor areas. Log rate (%/yr)."),
                htmltools::div(id="plt-gr-line",class="plt")),
              htmltools::div(class="row-2",
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Growth Distribution by Method"),
                  htmltools::div(class="card-sub",
                    "Box-plot across minor areas. Outliers shown as points."),
                  htmltools::div(id="plt-gr-box",class="plt")),
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Rank Stability of Minor Areas"),
                  htmltools::div(class="card-sub",
                    "Range of rank positions across methods. 0 = perfectly stable."),
                  htmltools::div(id="plt-rank",class="plt")))
            ),
            # DISTRIBUTION
            htmltools::div(id="tab-distribution",class="tab-pane",
              htmltools::div(class="card",
                htmltools::div(class="card-title","Minor-Area Share Over Time"),
                htmltools::div(class="card-sub",
                  "Each dot = one area at one year. Colour = method."),
                htmltools::div(id="plt-dot",class="plt-lg")),
              htmltools::div(class="row-2",
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Stacked Share at Last Year"),
                  htmltools::div(class="card-sub",
                    "All bars sum to 100%. Colour = minor area."),
                  htmltools::div(id="plt-stack",class="plt")),
                htmltools::div(class="card",
                  htmltools::div(class="card-title","Share Deviation from Mean"),
                  htmltools::div(class="card-sub",
                    "How much each method redistributes relative to cross-method mean (pp)."),
                  htmltools::div(id="plt-delta",class="plt")))
            ),
            # DATA TABLE
            htmltools::div(id="tab-data",class="tab-pane",
              htmltools::div(class="card",
                htmltools::div(class="card-title","Full Projection Data"),
                htmltools::tags$iframe(srcdoc=tbl_html,
                  style="width:100%;height:620px;border:none;",
                  title="Projection data table")))
          ) # content
        ) # layout
      ), # body
      htmltools::tags$script(htmltools::HTML(js))
    ) # html
  )

  # ---- 9. write ---------------------------------------------------------------
  lib_subdir <- paste0(file_name, "_files")
  withr::with_dir(path, {
    htmltools::save_html(page, file = basename(out_path),
                         libdir = lib_subdir, background = "white")
  })
  lib_path <- file.path(path, lib_subdir)
  if (dir.exists(lib_path)) unlink(lib_path, recursive = TRUE)
  message("Dashboard saved to: ", out_path)
  invisible(out_path)
}
