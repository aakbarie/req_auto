"use strict";
document.documentElement.lang = "en";
const $ = (id) => document.getElementById(id);
const app = $("app");
let state,
  d,
  step = 0,
  dirty = false,
  busy = false,
  timer,
  request;
const e = (x) =>
  String(x ?? "").replace(
    /[&<>"']/g,
    (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c],
  );
const btn = (action, label, cls = "", idx = "") =>
  `<button type="button" class="${cls}" data-op="${action}" data-i="${idx}">${label}</button>`;
const badge = (x) => `<span class="pill ${e(x)}">${e(x)}</span>`;
const idq = (i) => "Q" + String(i + 1).padStart(2, "0");
const keys = () => [...d.cfg.groups.flatMap((g) => g.questions).map((_, i) => idq(i)), "W"];
const answered = (k) => d.a[k].trim().length > 0;
const owns = () => d.owner === state.user;
const flash = (msg, sticky = false) => {
  clearTimeout(timer);
  $("notice").textContent = msg;
  if (!sticky) timer = setTimeout(() => ($("notice").textContent = ""), 4500);
};
function setBusy(on) {
  busy = on;
  app.inert = on;
  document.body.classList.toggle("waiting", on);
}
function invoke(action, extra = {}) {
  if (busy) return;
  request = { scroll: window.scrollY, action };
  setBusy(true);
  if (action === "generate")
    flash(state.model ? "Drafting with the local model…" : "Organizing source excerpts…", true);
  const meta = d && d.rev ? { id: d.id, rev: d.rev } : {};
  Shiny.setInputValue("command", JSON.stringify({ action, ...meta, ...extra }), { priority: "event" });
}
function brand() {
  return `<header><div class="bar"><button type="button" class="brand" data-op="home" aria-label="Request studio home">
  <svg width="37" height="37" viewBox="0 0 40 40" aria-hidden="true"><rect width="40" height="40" rx="11" fill="#113946"/><path d="m8 25 12 7 12-7M8 19l12 7 12-7" stroke="#6ddec8" stroke-width="2.6" fill="none"/><path d="m7 13 13-7 13 7-13 7z" fill="white"/></svg>
  Request studio</button><span class="org">${e(state.org)}</span>
  <div class="user">${state.demo ? btn("role", "Switch role", "link") : ""}<b>${e(state.user)}</b></div></div></header>`;
}
function home() {
  const lines = Array.from(
    { length: 32 },
    (_, i) =>
      `<path d="M0 ${345 - i * 4} C160 ${260 - i * 11} 270 ${90 + i * 10} 423 ${158 - i * 2} S665 ${-55 + i * 10} 830 ${155 + i * 6}" stroke="${i % 5 ? "#6ee4c9" : "#b6eedd"}" opacity="${0.23 + i * 0.013}"/>`,
  ).join("");
  return `<main><section class="hero">
  <svg viewBox="0 0 820 340" aria-hidden="true" fill="none" preserveAspectRatio="none">${lines}</svg>
  <div class="kicker">Business requirements</div>
  <h1>What would make<br>your work easier?</h1>
  <p>Describe the problem in 20 questions and a wishlist.<br>Review the requirements before sharing them.</p>
  <div class="actions">${btn("new", "Start a request <span>→</span>", "mint")}${state.example ? btn("example", "Explore a sample", "ghost") : ""}</div>
  </section><div class="spread listing"><h2>${state.reviewer ? "Requests & approvals" : "My requests"}</h2>
  ${btn("home", "↻ &nbsp; Refresh", "link")}</div>
  <section class="card records">${state.entries.length ? state.entries.map((r, i) => `<button class="record" data-op="open" data-i="${i}"><div><strong>${e(r.title || "Untitled request")}</strong><small>${e(r.owner)} · v${r.rev} · ${e(r.stamp)} UTC</small></div>${badge(r.status)}<span>→</span></button>`).join("") : `<div class="empty"><strong>${state.reviewer ? "No requests waiting for review" : "No saved requests yet"}</strong><p>${state.reviewer ? "Submitted requests will appear here." : "Save a draft to pick up where you left off."}</p></div>`}</section></main>`;
}
function rail() {
  const n = keys().filter((k) => k !== "W" && answered(k)).length;
  return `<aside class="card"><small class="kicker">${e(d.cfg.version)}</small>
    <h3 id="progress">${n} of 20 answered</h3><progress value="${n}" max="20"></progress>
    <nav>${[...d.cfg.groups.map((g) => g.title), "Your wishlist"].map((title, i) => btn("step", `<span class="num">${i + 1}</span>${e(title)}`, step === i ? "selected" : "", i)).join("")}</nav>
    <p class="hint">Use “Unknown” when you’re unsure. Keep member and patient information out of your answers.</p></aside>`;
}
function interview() {
  let g = d.cfg.groups[step],
    offset = d.cfg.groups.slice(0, step).flatMap((x) => x.questions).length;
  let boxes = (g ? g.questions : [d.cfg.wishlist])
    .map((q, j) => {
      let k = g ? idq(j + offset) : "W";
      let unknown = d.a[k] === "Unknown" && !!g && k !== "Q01";
      return `<div class="question"><label for="${k}">${g ? `<span>${j + offset + 1}.</span> ` : ""}${e(q)}</label>
    <textarea data-answer="${k}" id="${k}" rows="${g ? 2 : 10}" maxlength="${g ? 3000 : 10000}" placeholder="${g ? "Type your answer…" : "I wish…"}" ${unknown ? "readonly" : ""}>${e(d.a[k])}</textarea>
    ${g && k !== "Q01" ? `<label class="check"><input type="checkbox" data-unknown="${k}" ${unknown ? "checked" : ""}>Unknown</label>` : ""}</div>`;
    })
    .join("");
  return `<main>${topline()}<div class="layout">${rail()}<section class="card paper">
    <div class="kicker">Part ${step + 1} of ${d.cfg.groups.length + 1}</div><h1>${e(g?.title || "Your wishlist")}</h1>
    <p>${e(g?.hint || "Write freely. Your ideas will stay separate from confirmed business rules.")}</p>
    ${boxes}<div class="spread bottom">${step ? btn("prev", "← Back", "link") : "<span></span>"}
    ${g ? btn("next", "Continue →", "primary") : btn("generate", "Draft requirements →", "primary")}</div></section></div></main>`;
}
function topline() {
  return `<div class="spread top">${btn("home", "← All requests", "link")}
    <div class="actions">${badge(d.status)}<small id="saved">${d.rev ? "v" + d.rev + " · Saved" : "New request"}</small>
    ${owns() && d.status === "Draft" ? btn("save", "Save draft", "outline") : ""}</div></div>`;
}
function setDirty() {
  dirty = true;
  if ($("saved")) $("saved").textContent = "Unsaved changes";
  if ($("progress")) {
    const n = keys().filter((k) => k !== "W" && answered(k)).length;
    $("progress").textContent = `${n} of 20 answered`;
    document.querySelector("progress").value = n;
  }
  $("exports").hidden = true;
}
function draw(scroll = 0) {
  app.innerHTML =
    brand() +
    (d ? (d.status === "Draft" ? interview() : assessment()) : home()) +
    `<footer>${state.demo ? "Demo · Synthetic information only · Data clears on disconnect" : "Private workspace · Save before leaving"}<span>${state.model ? "Local model · " + e(state.model) : "Source-only drafting"}</span></footer>`;
  $("exports").hidden = !d?.draft || dirty;
  window.scrollTo(0, scroll);
}
function field(k, label, value, opts = null, lock = false) {
  const shared = `data-key="${k}" ${lock ? "disabled" : ""}`;
  return `<label>${label}${
    opts
      ? `<select ${shared}>${opts.map((opt) => `<option ${value === opt ? "selected" : ""}>${e(opt)}</option>`).join("")}</select>`
      : `<textarea rows="2" maxlength="${k === "need" ? 10000 : 4000}" ${shared}>${e(value)}</textarea>`
  }</label>`;
}
function assessment() {
  const b = d.draft,
    edit = d.status === "Review" && owns(),
    judge = state.reviewer && !owns() && d.status === "Submitted";
  const forms = b.rows
    .map((r, i) => {
      const f = (k, l, opts) => field(k, l, r[k], opts, !edit);
      return `<details class="card req" data-row="${i}" ${i === 0 ? "open" : ""}>
    <summary><span class="code">${e(r.id)}</span><strong>${e(r.need.slice(0, 105))}</strong>${badge(r.decision)}</summary>
    <div class="body"><div class="source"><b>${e(r.origin)} · ${r.source === "W" ? "Wishlist" : e(r.source)}</b>
    <div>${e(r.quote)}</div></div>
    <div class="cols">${f("area", "Scope category")}${f("kind", "Type", ["Stakeholder", "Solution"])}${f("priority", "Priority", d.cfg.priorities)}</div>
    ${f("need", "Business requirement")}${f("rule", "Business rule or constraint")}
    ${f("scenario", "Use case")}${f("test", "Acceptance criterion · what would pass or fail?")}
    ${f("decision", "Your disposition", ["Pending", "Accept", "Exclude"])}</div></details>`;
    })
    .join("");
  let questions = d.cfg.groups.flatMap((g) => g.questions).concat([d.cfg.wishlist]);
  return `<main class="review">${topline()}<div class="kicker">Requirements review · ${e(d.owner)}</div>
    <h1>${e(d.a.Q01)}</h1><p>${e(b.method)} · ${b.rows.length} candidates. Validate every requirement and its source.</p>
    ${d.feedback ? `<div class="source"><b>Reviewer notes</b><div>${e(d.feedback)}</div></div>` : ""}
    <details class="card"><summary>Original interview & wishlist</summary><div class="body">${keys()
      .map((k, i) => `<b>${e(k)} · ${e(questions[i])}</b><p class="pre">${e(d.a[k])}</p>`)
      .join("")}</div></details>
    ${forms}
    ${
      edit && b.rows.length < 80
        ? `<details class="card"><summary>+ Add a requirement from a response</summary>
      <div class="body"><label>Evidence source<select id="extraSource">${keys()
        .map((k, i) =>
          ["", "unknown", "not sure", "i don't know", "tbd"].includes(d.a[k].trim().toLowerCase())
            ? ""
            : `<option value="${k}">${k} · ${e(k === "W" ? "Wishlist" : questions[i])}</option>`,
        )
        .join("")}</select></label>
      ${btn("add", "Add candidate", "outline")}</div></details>`
        : ""
    }
    <section class="card paper"><h2>Decisions & open items</h2>
    ${b.gaps.length ? `<ul>${b.gaps.map((g) => `<li>${e(g)}</li>`).join("")}</ul>` : "<p>Check for missing evidence before submitting.</p>"}
    <p>Compare scope, duration, integrations, risk, budget, affected services and existing project sizing. This is a provisional human classification.</p>
    ${field("level", "Project level", b.level, d.cfg.levels, !edit)}
    <label>Decisions, unresolved issues and owners<textarea data-key="notes" maxlength="6000" rows="4" ${edit ? "" : "disabled"}>${e(b.notes)}</textarea></label>
    ${edit ? `<div class="actions">${btn("revise", "Reopen answers", "link")}${btn("review", "Save review", "outline")}${btn("submit", "Send for review →", "primary")}</div>` : ""}
    ${judge ? `<label>Review decision and rationale<textarea id="feedback" maxlength="3000"></textarea></label><div class="actions">${btn("return", "Request changes", "outline")}${btn("approve", "Approve for technical assessment", "primary")}</div>` : ""}
    ${owns() && d.status === "Returned" ? btn("correct", "Revise requirements", "primary") : ""}
    ${owns() && d.status === "Submitted" ? `<p>Awaiting independent review.${state.demo ? " Switch roles above to try the reviewer workflow." : ""}</p>` : ""}
    ${d.status === "Approved" ? "<p>Approved for technical assessment. Download the handoff below.</p>" : ""}</section>
    <details class="card"><summary>Revision history</summary><div class="body">${d.history.map((h) => `<p>v${h.rev} · ${e(h.event)} · ${e(h.actor)} · ${e(h.stamp)} UTC</p>`).join("")}</div></details></main>`;
}

app.addEventListener("input", (ev) => {
  const t = ev.target,
    k = t.dataset.key,
    r = t.closest("[data-row]");
  if (t.dataset.answer) d.a[t.dataset.answer] = t.value;
  else if (t.dataset.unknown) {
    const id = t.dataset.unknown,
      box = $(id);
    if (t.checked) box.dataset.previous = box.value;
    box.value = t.checked ? "Unknown" : box.dataset.previous || "";
    box.readOnly = t.checked;
    d.a[id] = box.value;
  } else if (k && r) {
    const row = d.draft.rows[+r.dataset.row];
    row[k] = t.value;
    if (k === "decision") r.querySelector(".pill").outerHTML = badge(row.decision);
    if (k === "need") r.querySelector("strong").textContent = t.value.slice(0, 105);
  } else if (k) d.draft[k] = t.value;
  else if (t.id !== "feedback") return;
  setDirty();
});
app.addEventListener("click", (ev) => {
  const b = ev.target.closest("[data-op]");
  if (!b || busy) return;
  let op = b.dataset.op,
    i = Number(b.dataset.i);
  if (["home", "role"].includes(op) && dirty && !confirm("Leave without saving the latest changes?"))
    return;
  if (op === "add") {
    const k = $("extraSource").value,
      rows = d.draft.rows;
    rows.push({
      id: "REQ-" + String(rows.length + 1).padStart(3, "0"),
      source: k,
      quote: d.a[k],
      origin: "Proposed",
      area: "",
      kind: "Stakeholder",
      need: "",
      scenario: "",
      rule: "",
      test: "",
      priority: "Unrated",
      decision: "Pending",
    });
    setDirty();
    draw();
    const item = app.querySelector('[data-row="' + (rows.length - 1) + '"]');
    item.open = true;
    item.querySelector("[data-key=need]").focus();
    item.scrollIntoView();
    return;
  }
  if (op === "open") return invoke(op, { id: state.entries[i].id });
  if (["step", "prev", "next"].includes(op)) {
    step = op === "step" ? i : step + (op === "prev" ? -1 : 1);
    draw();
    return;
  }
  if (op === "generate") {
    const missing = keys().find((k) => !answered(k));
    if (missing) {
      step =
        missing === "W"
          ? d.cfg.groups.length
          : d.cfg.groups.findIndex(
              (g, j) =>
                d.cfg.groups.slice(0, j + 1).flatMap((z) => z.questions).length >=
                Number(missing.slice(1)),
            );
      draw();
      $(missing).focus();
      flash("Complete this field or mark it unknown.");
      return;
    }
  }
  if (
    op === "revise" &&
    !confirm("Reopening resets the current analysis. The prior saved revision stays in the history.")
  )
    return;
  if (["submit", "review"].includes(op)) return invoke(op, { edits: d.draft });
  if (["return", "approve"].includes(op)) return invoke(op, { feedback: $("feedback").value });
  if (["save", "generate"].includes(op)) return invoke(op, { a: d.a });
  invoke(op);
});
window.addEventListener("beforeunload", (ev) => {
  if (dirty) {
    ev.preventDefault();
    ev.returnValue = "";
  }
});
Shiny.addCustomMessageHandler("unavailable", (msg) => {
  setBusy(false);
  app.textContent = JSON.parse(msg);
});
Shiny.addCustomMessageHandler("problem", (msg) => {
  setBusy(false);
  flash(JSON.parse(msg));
});
Shiny.addCustomMessageHandler("workspace", (msg) => {
  state = JSON.parse(msg);
  d = state.entry;
  dirty = state.action === "example";
  setBusy(false);
  let saved = ["save", "review"].includes(state.action);
  if (!saved) step = 0;
  draw(saved ? request.scroll : 0);
  if (dirty) setDirty();
  flash(
    saved
      ? "Saved as revision " + d.rev
      : state.action === "return"
        ? "Changes requested. The request is back with its owner."
        : "",
  );
});
window.jQuery(document).on("shiny:sessioninitialized", () => invoke("home"));
