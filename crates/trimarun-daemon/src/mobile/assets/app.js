(() => {
  const TOKEN_KEY = "trimarun_mobile_token";
  if (location.hash && location.hash.includes("token=")) {
    const params = new URLSearchParams(location.hash.slice(1));
    const tok = params.get("token");
    if (tok) {
      localStorage.setItem(TOKEN_KEY, tok);
      history.replaceState(null, "", location.pathname + location.search);
    }
  }

  const state = {
    token: localStorage.getItem(TOKEN_KEY) || "",
    connected: false,
    error: "",
    status: null,
    threads: [],
    selectedId: null,
    snapshot: null,
    diff: null,
    diffScope: "uncommitted",
    pr: null,
    tab: "chat",
    composer: "",
    asideQ: "",
    commitMsg: "",
    newPath: "",
    newBranch: "",
    newHarness: "claude",
    reviewDraftTarget: null,
    reviewDraftText: "",
    reviewBatch: [],
    es: null,
  };

  function esc(s) {
    return String(s ?? "").replace(/[&<>"']/g, c => ({
      "&": "&amp;", "<": "&lt;", ">": "&gt;", "\"": "&quot;", "'": "&#39;"
    }[c]));
  }

  async function rpc(op, params = {}) {
    const res = await fetch("/api/rpc", {
      method: "POST",
      headers: {
        "Content-Type": "application/json",
        "Authorization": "Bearer " + state.token,
      },
      body: JSON.stringify({ op, ...params }),
    });
    if (res.status === 401) {
      state.connected = false;
      state.error = "Invalid or expired pairing token. Scan the QR code again.";
      render();
      throw new Error("Unauthorized");
    }
    const data = await res.json();
    if (!data.ok) throw new Error(data.error || "RPC failed");
    return data.result;
  }

  function connectEvents() {
    if (state.es) { state.es.close(); state.es = null; }
    if (!state.token) return;
    const es = new EventSource("/api/events?token=" + encodeURIComponent(state.token));
    state.es = es;
    es.onopen = () => { state.connected = true; state.error = ""; render(); };
    es.onerror = () => { state.connected = false; render(); };
    es.onmessage = (e) => {
      try { applyEvent(JSON.parse(e.data)); } catch (_) {}
    };
  }

  function applyEvent(ev) {
    if (!ev || !ev.type) return;
    switch (ev.type) {
      case "thread_updated": {
        const t = ev.thread;
        const idx = state.threads.findIndex(x => x.id === t.id);
        if (idx >= 0) state.threads[idx] = t; else state.threads.unshift(t);
        if (state.snapshot && state.snapshot.thread.id === t.id) {
          const finished = state.snapshot.thread.status === "running" && t.status === "idle";
          state.snapshot.thread = t;
          if (finished) refreshWorkspace(t.id);
        }
        break;
      }
      case "thread_deleted":
        state.threads = state.threads.filter(x => x.id !== ev.thread_id);
        if (state.selectedId === ev.thread_id) { state.selectedId = null; state.snapshot = null; }
        break;
      case "message_created":
        if (state.snapshot && state.snapshot.thread.id === ev.message.thread_id) {
          if (!state.snapshot.messages.some(m => m.id === ev.message.id)) {
            state.snapshot.messages.push(ev.message);
          }
        }
        break;
      case "message_delta":
        if (state.snapshot && state.snapshot.thread.id === ev.thread_id) {
          const m = state.snapshot.messages.find(x => x.id === ev.message_id);
          if (m) m.content += ev.delta;
        }
        break;
      case "message_updated":
        if (state.snapshot && state.snapshot.thread.id === ev.message.thread_id) {
          const idx = state.snapshot.messages.findIndex(x => x.id === ev.message.id);
          if (idx >= 0) state.snapshot.messages[idx] = ev.message;
        }
        break;
      case "tool_updated":
        if (state.snapshot && state.snapshot.thread.id === ev.tool_call.thread_id) {
          const idx = state.snapshot.tool_calls.findIndex(x => x.id === ev.tool_call.id);
          if (idx >= 0) state.snapshot.tool_calls[idx] = ev.tool_call;
          else state.snapshot.tool_calls.push(ev.tool_call);
        }
        break;
      case "approval_created":
        if (state.snapshot && state.snapshot.thread.id === ev.approval.thread_id) {
          state.snapshot.approvals.push(ev.approval);
        }
        break;
      case "approval_resolved":
        if (state.snapshot && state.snapshot.thread.id === ev.approval.thread_id) {
          const idx = state.snapshot.approvals.findIndex(x => x.id === ev.approval.id);
          if (idx >= 0) state.snapshot.approvals[idx] = ev.approval;
        }
        break;
      case "pending_updated":
        if (state.snapshot && state.snapshot.thread.id === ev.thread_id) {
          state.snapshot.pending_inputs = ev.pending_inputs;
        }
        break;
      case "aside_updated":
        if (state.snapshot && state.snapshot.thread.id === ev.aside.thread_id) {
          const idx = state.snapshot.asides.findIndex(x => x.id === ev.aside.id);
          if (idx >= 0) state.snapshot.asides[idx] = ev.aside;
          else state.snapshot.asides.push(ev.aside);
        }
        break;
    }
    render();
  }

  async function bootstrap() {
    if (!state.token) { render(); return; }
    try {
      state.status = await rpc("status");
      state.threads = await rpc("list_threads");
      state.connected = true;
      state.error = "";
      connectEvents();
      if (!state.selectedId && state.threads.length > 0) {
        await selectThread(state.threads[0].id, false);
      }
      render();
    } catch (e) {
      state.error = e.message;
      render();
    }
  }

  async function selectThread(id, switchToChat = true) {
    state.selectedId = id;
    state.reviewBatch = [];
    state.reviewDraftTarget = null;
    try {
      state.snapshot = await rpc("get_thread", { thread_id: id });
      if (switchToChat) state.tab = "chat";
      render();
      await refreshWorkspace(id);
    } catch (e) {
      state.error = e.message;
      render();
    }
  }

  function scopePayload() {
    if (state.diffScope === "latest") return { kind: "latest_turn" };
    if (state.diffScope === "base") return { kind: "against_base" };
    return { kind: "uncommitted" };
  }

  async function refreshWorkspace(id) {
    try {
      state.diff = await rpc("git_diff", { thread_id: id, path: null, scope: scopePayload() });
      state.pr = await rpc("git_pr_status", { thread_id: id });
      render();
    } catch (_) {}
  }

  function parsePatch(patchText) {
    const files = [];
    let cur = null;
    let oldLine = 0, newLine = 0, hunkHeader = "";
    for (const raw of (patchText || "").split("\n")) {
      if (raw.startsWith("diff --git ")) {
        const m = raw.match(/ b\/(.+)$/);
        cur = { path: m ? m[1] : raw, lines: [] };
        files.push(cur);
        continue;
      }
      if (!cur) continue;
      if (raw.startsWith("+++ b/")) { cur.path = raw.slice(6); continue; }
      if (raw.startsWith("--- ") || raw.startsWith("index ") || raw.startsWith("new file") || raw.startsWith("deleted file")) continue;
      if (raw.startsWith("@@")) {
        hunkHeader = raw;
        const m = raw.match(/@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/);
        oldLine = m ? parseInt(m[1], 10) : 1;
        newLine = m ? parseInt(m[2], 10) : 1;
        cur.lines.push({ kind: "hunk", text: raw, old_line: null, new_line: null, hunkHeader });
      } else if (raw.startsWith("+")) {
        cur.lines.push({ kind: "add", text: raw.slice(1), old_line: null, new_line: newLine++, hunkHeader });
      } else if (raw.startsWith("-")) {
        cur.lines.push({ kind: "del", text: raw.slice(1), old_line: oldLine++, new_line: null, hunkHeader });
      } else if (raw.length > 0) {
        cur.lines.push({ kind: "ctx", text: raw.startsWith(" ") ? raw.slice(1) : raw, old_line: oldLine++, new_line: newLine++, hunkHeader });
      }
    }
    return files;
  }

  function render() {
    const root = document.getElementById("root");
    if (!state.token) {
      root.innerHTML = `
        <header><div class="brand"><span class="dot"></span> Trimarun Mobile</div></header>
        <div class="auth-screen">
          <h2 style="margin:0">Pair with Trimarun</h2>
          <p class="muted" style="text-align:center;margin:0">Run <code>trimarun pair</code> or click <b>Pair Mobile</b> in Trimarun Desktop and scan the QR code.</p>
          <input id="tok-in" type="password" placeholder="Capability token..." />
          <button id="tok-go" class="primary" style="width:100%">Connect</button>
          ${state.error ? `<div class="muted" style="color:var(--red)">${esc(state.error)}</div>` : ""}
        </div>`;
      document.getElementById("tok-go").onclick = () => {
        const v = document.getElementById("tok-in").value.trim();
        if (!v) return;
        state.token = v;
        localStorage.setItem(TOKEN_KEY, v);
        bootstrap();
      };
      return;
    }

    const snap = state.snapshot;
    const thread = snap ? snap.thread : null;
    const isRunning = thread && (thread.status === "running" || thread.status === "waiting_approval");
    const pendingApprovals = snap ? snap.approvals.filter(a => a.status === "pending") : [];
    const changedCount = state.diff && state.diff.files ? state.diff.files.length : 0;

    let bodyHtml = "";
    if (state.tab === "threads") {
      bodyHtml = `
        <div class="card">
          <div style="font-weight:600;margin-bottom:8px">New Thread</div>
          <div style="display:flex;flex-direction:column;gap:6px">
            <input id="new-path" placeholder="/path/to/repo" value="${esc(state.newPath)}" />
            <input id="new-branch" placeholder="Optional worktree branch (e.g. feat/fix)" value="${esc(state.newBranch)}" />
            <div class="row">
              <select id="new-harness" style="flex:1">
                <option value="claude" ${state.newHarness === "claude" ? "selected" : ""}>Claude Code</option>
                <option value="codex" ${state.newHarness === "codex" ? "selected" : ""}>Codex</option>
                <option value="agy" ${state.newHarness === "agy" ? "selected" : ""}>Antigravity</option>
              </select>
              <button id="create-thread" class="primary">Create</button>
            </div>
          </div>
        </div>
        ${state.threads.map(t => {
          const cls = t.status === "running" ? "live" : t.status === "waiting_approval" ? "warn" : t.status === "error" ? "err" : "";
          const active = t.id === state.selectedId ? "border-color:var(--accent);" : "";
          return `<div class="card" style="cursor:pointer;${active}" data-thread="${esc(t.id)}">
            <div class="row" style="justify-content:space-between">
              <div class="row"><span class="dot ${cls}"></span><b>${esc(t.title)}</b></div>
              <span class="badge">${esc(t.harness)}</span>
            </div>
            <div class="muted" style="margin-top:4px">${esc(t.branch || t.cwd)} · ${esc(t.mode)}</div>
          </div>`;
        }).join("")}
      `;
    } else if (state.tab === "chat") {
      if (!snap) {
        bodyHtml = `<div class="muted" style="text-align:center;padding:32px">Select a thread from Threads.</div>`;
      } else {
        bodyHtml = `
          ${pendingApprovals.map(a => `
            <div class="approval">
              <h4>Approval Required · ${esc(a.title)}</h4>
              <pre>${esc(a.detail.slice(0, 600))}</pre>
              <div class="row">
                <button class="ok" data-approve="${esc(a.id)}">Allow Once</button>
                <button class="danger" data-deny="${esc(a.id)}">Decline</button>
              </div>
            </div>
          `).join("")}
          ${snap.messages.map(m => `
            <div class="card msg ${esc(m.role)}">
              <div class="msg-head">
                <span>${m.role === "user" ? "You" : m.role === "handoff" ? "Context Handoff" : esc(m.harness || "Assistant")}</span>
                <span>${esc(m.status)}</span>
              </div>
              <div class="msg-body">${esc(m.content)}</div>
            </div>
          `).join("")}
          ${snap.tool_calls.slice(-8).map(tc => `
            <div class="tool-chip">
              <span class="badge">${esc(tc.status)}</span>
              <span>${esc(tc.title)}</span>
            </div>
          `).join("")}
          ${snap.pending_inputs.map(p => `
            <div class="tool-chip" style="justify-content:space-between">
              <span>[${esc(p.kind)} · ${esc(p.status)}] ${esc(p.text)}</span>
              <button class="ghost sm" data-cancel-pending="${esc(p.id)}">×</button>
            </div>
          `).join("")}
        `;
      }
    } else if (state.tab === "diff") {
      if (!thread) {
        bodyHtml = `<div class="muted" style="text-align:center;padding:32px">Select a thread first.</div>`;
      } else {
        const combined = [state.diff?.staged_patch || "", state.diff?.patch || ""].filter(Boolean).join("\n");
        const parsed = parsePatch(combined);
        bodyHtml = `
          <div class="card">
            <div class="row" style="margin-bottom:8px">
              <button class="sm ${state.diffScope === "latest" ? "active" : ""}" data-scope="latest">Latest Turn</button>
              <button class="sm ${state.diffScope === "uncommitted" ? "active" : ""}" data-scope="uncommitted">Uncommitted</button>
              <button class="sm ${state.diffScope === "base" ? "active" : ""}" data-scope="base">vs Base</button>
            </div>
            <div class="row" style="justify-content:space-between;margin-bottom:8px">
              <div class="row">
                <button id="m-stage-all" class="sm">Stage All</button>
                <button id="m-unstage-all" class="sm">Unstage All</button>
                <button id="m-diff-refresh" class="sm">↻</button>
              </div>
              ${state.pr
                ? `<a href="${esc(state.pr.url)}" target="_blank" class="badge ${state.pr.checks.failed ? "fail" : state.pr.checks.pending ? "warn" : "pass"}" style="text-decoration:none">PR #${state.pr.number} · ✓${state.pr.checks.passed}/${state.pr.checks.total}</a>`
                : `<button id="m-create-pr" class="sm primary">Create PR</button>`}
            </div>
            <div class="row">
              <input id="m-commit-msg" style="flex:1" placeholder="Commit message..." value="${esc(state.commitMsg)}" />
              <button id="m-commit" class="primary sm">Commit</button>
            </div>
          </div>
          ${state.reviewBatch.length > 0 ? `
            <div class="card" style="border-color:var(--accent)">
              <div class="row" style="justify-content:space-between;margin-bottom:6px">
                <b>Queued Review Comments (${state.reviewBatch.length})</b>
                <button id="m-send-review" class="primary sm">Send Batch</button>
              </div>
              ${state.reviewBatch.map((c, i) => `
                <div class="row" style="justify-content:space-between;margin-top:4px;font-size:12px">
                  <span><code>${esc(c.path)}:${c.line_number}</code> ${esc(c.comment)}</span>
                  <button class="ghost sm" data-rm-review="${i}">×</button>
                </div>
              `).join("")}
            </div>
          ` : ""}
          ${parsed.length === 0 ? `<div class="muted" style="text-align:center;padding:24px">No diff lines in this scope.</div>` : ""}
          ${parsed.map((f, fi) => `
            <div class="diff-file">
              <div class="diff-file-hdr"><span>${esc(f.path)}</span><span class="muted">tap line to review</span></div>
              ${f.lines.map((l, li) => {
                const ln = l.new_line ?? l.old_line ?? "";
                const isTarget = state.reviewDraftTarget && state.reviewDraftTarget.fi === fi && state.reviewDraftTarget.li === li;
                return `
                  <div class="diff-line ${l.kind}" data-diff-fi="${fi}" data-diff-li="${li}">
                    <span class="ln">${ln}</span>
                    <span>${l.kind === "add" ? "+" : l.kind === "del" ? "-" : " "}${esc(l.text)}</span>
                  </div>
                  ${isTarget ? `
                    <div class="inline-box">
                      <div class="muted">Comment on <code>${esc(f.path)}:${ln || 1}</code></div>
                      <input id="inline-comment-in" placeholder="Write inline review comment..." value="${esc(state.reviewDraftText)}" />
                      <div class="row">
                        <button id="inline-add" class="primary sm">Add to Batch</button>
                        <button id="inline-cancel" class="sm">Cancel</button>
                      </div>
                    </div>
                  ` : ""}
                `;
              }).join("")}
            </div>
          `).join("")}
        `;
        state._parsedDiff = parsed;
      }
    } else if (state.tab === "asides") {
      const asides = snap ? snap.asides : [];
      bodyHtml = `
        <div class="card">
          <div class="muted" style="margin-bottom:6px">Read-only side questions run concurrently without interrupting active turns.</div>
          <div class="row">
            <input id="aside-in" style="flex:1" placeholder="Ask a read-only btw question..." value="${esc(state.asideQ)}" />
            <button id="aside-go" class="primary sm">Ask</button>
          </div>
        </div>
        ${asides.map(a => `
          <div class="card">
            <div style="color:#f0c674;font-weight:600;margin-bottom:4px">Q (${esc(a.harness)}) · ${esc(a.question)}</div>
            <div class="msg-body">${a.status === "running" ? "Thinking..." : a.status === "error" ? "Error: " + esc(a.error) : esc(a.answer)}</div>
          </div>
        `).join("")}
      `;
    }

    root.innerHTML = `
      <header>
        <div class="brand">
          <span class="dot ${state.connected ? "live" : "err"}"></span>
          <span>Trimarun</span>
        </div>
        <div class="row">
          ${pendingApprovals.length ? `<span class="badge warn">${pendingApprovals.length} Approval</span>` : ""}
          <button id="btn-refresh" class="sm ghost">↻</button>
          <button id="btn-logout" class="sm ghost">Lock</button>
        </div>
      </header>
      ${state.error ? `<div class="err-banner">${esc(state.error)}</div>` : ""}
      ${thread ? `
        <div class="subbar">
          <div class="row" style="flex-wrap:nowrap">
            ${["claude", "codex", "agy"].map(h => `
              <button class="sm ${thread.harness === h ? "active" : ""}" data-switch="${h}">${h === "claude" ? "Claude" : h === "codex" ? "Codex" : "Agy"}</button>
            `).join("")}
          </div>
          <span class="badge">${esc(thread.branch || "folder")} · ${esc(thread.model)}</span>
        </div>
      ` : ""}
      <div class="tabs">
        <button class="${state.tab === "threads" ? "active" : ""}" data-tab="threads">Threads (${state.threads.length})</button>
        <button class="${state.tab === "chat" ? "active" : ""}" data-tab="chat">Chat${pendingApprovals.length ? " !" : ""}</button>
        <button class="${state.tab === "diff" ? "active" : ""}" data-tab="diff">Diff (${changedCount})</button>
        <button class="${state.tab === "asides" ? "active" : ""}" data-tab="asides">Btw (${snap ? snap.asides.length : 0})</button>
      </div>
      <main id="main-pane">${bodyHtml}</main>
      ${state.tab === "chat" && thread ? `
        <div class="composer">
          <textarea id="composer-in" placeholder="Prompt ${esc(thread.harness)} · steer live or prefix 'btw '...">${esc(state.composer)}</textarea>
          <div class="row" style="justify-content:space-between">
            <div class="row">
              ${isRunning ? `<button id="act-stop" class="danger sm">Stop</button><button id="act-steer" class="sm">Steer</button>` : ""}
              <button id="act-btw" class="sm">Btw</button>
            </div>
            <button id="act-send" class="primary sm">${isRunning ? "Queue" : "Send"}</button>
          </div>
        </div>
      ` : ""}
    `;

    bindHandlers(isRunning);
  }

  function bindHandlers(isRunning) {
    document.getElementById("btn-refresh").onclick = () => bootstrap();
    document.getElementById("btn-logout").onclick = () => {
      localStorage.removeItem(TOKEN_KEY);
      if (state.es) state.es.close();
      state.token = "";
      state.connected = false;
      render();
    };
    document.querySelectorAll("[data-tab]").forEach(b => b.onclick = () => {
      state.tab = b.dataset.tab;
      if (state.tab === "diff" && state.selectedId) refreshWorkspace(state.selectedId);
      render();
    });
    document.querySelectorAll("[data-scope]").forEach(b => b.onclick = () => {
      state.diffScope = b.dataset.scope;
      if (state.selectedId) refreshWorkspace(state.selectedId);
    });
    document.querySelectorAll("[data-thread]").forEach(el => el.onclick = () => selectThread(el.dataset.thread, true));
    document.querySelectorAll("[data-switch]").forEach(b => b.onclick = async () => {
      if (!state.selectedId) return;
      try {
        await rpc("switch_harness", { thread_id: state.selectedId, harness: b.dataset.switch, model: null, effort: null });
        await selectThread(state.selectedId, false);
      } catch (e) { state.error = e.message; render(); }
    });
    document.querySelectorAll("[data-approve]").forEach(b => b.onclick = async () => {
      await rpc("resolve_approval", { thread_id: state.selectedId, approval_id: b.dataset.approve, allow: true });
    });
    document.querySelectorAll("[data-deny]").forEach(b => b.onclick = async () => {
      await rpc("resolve_approval", { thread_id: state.selectedId, approval_id: b.dataset.deny, allow: false });
    });
    document.querySelectorAll("[data-cancel-pending]").forEach(b => b.onclick = async () => {
      await rpc("cancel_pending", { thread_id: state.selectedId, pending_id: b.dataset.cancelPending });
    });

    const createBtn = document.getElementById("create-thread");
    if (createBtn) createBtn.onclick = async () => {
      const root_path = document.getElementById("new-path").value.trim() || ".";
      const branch = document.getElementById("new-branch").value.trim();
      const harness = document.getElementById("new-harness").value;
      state.newPath = root_path; state.newBranch = branch; state.newHarness = harness;
      try {
        const t = await rpc("create_thread", {
          root_path, title: null, harness, model: null, effort: null, mode: null,
          create_worktree: Boolean(branch), branch_name: branch || null,
        });
        state.threads.unshift(t);
        await selectThread(t.id, true);
      } catch (e) { state.error = e.message; render(); }
    };

    const compIn = document.getElementById("composer-in");
    if (compIn) compIn.oninput = (e) => { state.composer = e.target.value; };
    const dispatch = async (action, forceAside) => {
      const text = (state.composer || "").trim();
      if (!text || !state.selectedId) return;
      state.composer = "";
      if (forceAside || /^btw[\s,]/i.test(text)) {
        const q = forceAside ? text : text.replace(/^btw[\s,]+/i, "").trim();
        state.tab = "asides";
        render();
        await rpc("ask_aside", { thread_id: state.selectedId, question: q, harness: null, model: null });
      } else {
        render();
        await rpc("send_message", { thread_id: state.selectedId, text, action });
      }
    };
    const sendBtn = document.getElementById("act-send");
    if (sendBtn) sendBtn.onclick = () => dispatch(isRunning ? "queue" : "send", false);
    const steerBtn = document.getElementById("act-steer");
    if (steerBtn) steerBtn.onclick = () => dispatch("steer", false);
    const btwBtn = document.getElementById("act-btw");
    if (btwBtn) btwBtn.onclick = () => dispatch("send", true);
    const stopBtn = document.getElementById("act-stop");
    if (stopBtn) stopBtn.onclick = () => rpc("stop_turn", { thread_id: state.selectedId });

    const asideIn = document.getElementById("aside-in");
    if (asideIn) asideIn.oninput = (e) => { state.asideQ = e.target.value; };
    const asideGo = document.getElementById("aside-go");
    if (asideGo) asideGo.onclick = async () => {
      const q = state.asideQ.trim();
      if (!q || !state.selectedId) return;
      state.asideQ = ""; render();
      await rpc("ask_aside", { thread_id: state.selectedId, question: q, harness: null, model: null });
    };

    const stAll = document.getElementById("m-stage-all");
    if (stAll) stAll.onclick = async () => { await rpc("git_stage", { thread_id: state.selectedId, paths: null, patch: null }); await refreshWorkspace(state.selectedId); };
    const unAll = document.getElementById("m-unstage-all");
    if (unAll) unAll.onclick = async () => { await rpc("git_unstage", { thread_id: state.selectedId, paths: null, patch: null }); await refreshWorkspace(state.selectedId); };
    const dRef = document.getElementById("m-diff-refresh");
    if (dRef) dRef.onclick = () => refreshWorkspace(state.selectedId);
    const cIn = document.getElementById("m-commit-msg");
    if (cIn) cIn.oninput = (e) => { state.commitMsg = e.target.value; };
    const cBtn = document.getElementById("m-commit");
    if (cBtn) cBtn.onclick = async () => {
      if (!state.commitMsg.trim()) return;
      try {
        await rpc("git_commit", { thread_id: state.selectedId, message: state.commitMsg.trim(), paths: null, attribution: true });
        state.commitMsg = "";
        await refreshWorkspace(state.selectedId);
      } catch (e) { state.error = e.message; render(); }
    };
    const prBtn = document.getElementById("m-create-pr");
    if (prBtn) prBtn.onclick = async () => {
      try {
        state.pr = await rpc("git_create_pr", { thread_id: state.selectedId, title: null, body: null, draft: false });
        render();
      } catch (e) { state.error = e.message; render(); }
    };

    document.querySelectorAll("[data-diff-fi]").forEach(el => el.onclick = () => {
      const fi = parseInt(el.dataset.diffFi, 10);
      const li = parseInt(el.dataset.diffLi, 10);
      const f = state._parsedDiff?.[fi];
      const l = f?.lines?.[li];
      if (!f || !l || l.kind === "hunk") return;
      state.reviewDraftTarget = {
        fi, li, path: f.path,
        line_number: l.new_line ?? l.old_line ?? 1,
        side: l.kind === "del" ? "old" : l.kind === "add" ? "new" : "context",
        hunk_header: l.hunkHeader || "",
        line_text: l.text || "",
      };
      state.reviewDraftText = "";
      render();
    });
    const ilIn = document.getElementById("inline-comment-in");
    if (ilIn) ilIn.oninput = (e) => { state.reviewDraftText = e.target.value; };
    const ilAdd = document.getElementById("inline-add");
    if (ilAdd) ilAdd.onclick = () => {
      const txt = state.reviewDraftText.trim();
      if (!txt || !state.reviewDraftTarget) return;
      const t = state.reviewDraftTarget;
      state.reviewBatch.push({
        id: String(Date.now()) + "-" + state.reviewBatch.length,
        path: t.path, line_number: t.line_number, side: t.side,
        hunk_header: t.hunk_header, line_text: t.line_text, comment: txt,
      });
      state.reviewDraftTarget = null;
      state.reviewDraftText = "";
      render();
    };
    const ilCancel = document.getElementById("inline-cancel");
    if (ilCancel) ilCancel.onclick = () => { state.reviewDraftTarget = null; render(); };
    document.querySelectorAll("[data-rm-review]").forEach(b => b.onclick = () => {
      state.reviewBatch.splice(parseInt(b.dataset.rmReview, 10), 1);
      render();
    });
    const sendRev = document.getElementById("m-send-review");
    if (sendRev) sendRev.onclick = async () => {
      if (!state.selectedId || state.reviewBatch.length === 0) return;
      const batch = state.reviewBatch.slice();
      state.reviewBatch = [];
      state.tab = "chat";
      render();
      await rpc("dispatch_review_comments", {
        thread_id: state.selectedId, comments: batch, note: null,
        action: isRunning ? "queue" : "send",
      });
    };
  }

  bootstrap();
})();
