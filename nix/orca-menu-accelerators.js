// Patches the AppImage's app.asar (and the one unpacked menu chunk) with the
// app menu's accelerators moved to the macOS menu's chords, Cmd spelled Super,
// so Super is the only modifier Orca itself listens on -- the same scheme as
// the renderer's keybinding table (nix/orca-mac-keybindings.js, merged into
// ~/.orca/keybindings.json).
//
// Upstream's Linux menu is both too greedy and too thin. Its registered
// accelerators fire in the main process before the page sees the key -- off
// macOS, Electron runs them ahead of the page, not after it -- so they took
// Ctrl chords from the terminal: quit on CommandOrControl+Q, paste on
// CmdOrCtrl+V, the cut role (Ctrl+X), devtools (Ctrl+Shift+I) -- and F11 for
// the togglefullscreen role. And Copy and Select All get no accelerator off
// macOS at all, so in a text field outside the terminal (Settings, search
// boxes) nothing handled Super+C/A -- Chromium's own field chords are
// Ctrl-only, and the keybinding table's clipboard actions are terminal.* only.
// tests/orca-menu-accelerators.sh presses each.
//
// Every item's chord is the Mac one, Cmd spelled Super: undo/redo
// Super+Z/Shift+Z, cut/copy/paste/select-all Super+X/C/V/A, quit Super+Q,
// devtools Super+Alt+I, full screen Super+Ctrl+F. Window > Minimize (Mac
// Cmd+M) stays unbound: Super+M is Hyprland's. Window > Zoom has no Mac
// chord. None is registered -- the dispatch appended below unregisters every
// item of the app menu as it is set, and takes the chords itself, page first.
// Click handlers are untouched.
//
//   node orca-menu-accelerators.js <app.asar> <out.asar> [<settings.json>]
//
// Patches <app.asar> into <out.asar> and updates the unpacked quit-item chunk
// beside <app.asar> (<app.asar>.unpacked) in place. Rewriting the asar binary
// directly (instead of `asar extract` + `asar pack`) is required as of 1.4.284:
// upstream's afterPack hook (`prunePackagedUnusedSharedFiles`) deletes ~3,285
// unused out/shared/*.js files from app.asar.unpacked after packing app.asar,
// leaving dangling `unpacked: true` header entries that make `asar extract`
// fail with ENOENT. Direct patching also preserves every stock header entry
// without maintaining a mirror of upstream's unpack globs.
//
// Fails the build on any miss: a bundle that drifted needs the patterns
// re-checked, not a half-patched menu.
const crypto = require('crypto');
const fs = require('fs');
const os = require('os');
const path = require('path');
const { execFileSync } = require('child_process');

const [src, dest, settingsFile] = process.argv.slice(2);
if (!src || !dest) {
  console.error('usage: orca-menu-accelerators.js <app.asar> <out.asar> [<settings.json>]');
  process.exit(2);
}

const unpackedDir = `${src}.unpacked`;
const raw = fs.readFileSync(src);
const headerPickleSize = raw.readUInt32LE(4);
const headerJsonLen = raw.readUInt32LE(12);
const dataBase = 8 + headerPickleSize;
const header = JSON.parse(raw.subarray(16, 16 + headerJsonLen).toString('utf8'));

const lookup = (relPath) => {
  let node = header;
  for (const part of relPath.split('/')) {
    node = node?.files?.[part];
  }
  return node;
};

const readPacked = (relPath) => {
  const entry = lookup(relPath);
  if (!entry || entry.files || entry.unpacked) {
    console.error(`orca: expected packed file ${relPath} in ${src}`);
    process.exit(1);
  }
  const off = dataBase + Number(entry.offset);
  return raw.subarray(off, off + entry.size).toString('utf8');
};

const integrityFor = (buf, blockSize = 4 * 1024 * 1024) => {
  const hash = crypto.createHash('sha256').update(buf).digest('hex');
  const blocks = [];
  for (let off = 0; off < buf.length; off += blockSize) {
    blocks.push(
      crypto.createHash('sha256').update(buf.subarray(off, Math.min(off + blockSize, buf.length))).digest('hex'),
    );
  }
  if (blocks.length === 0) blocks.push(hash);
  return { algorithm: 'SHA256', hash, blockSize, blocks };
};

const work = fs.mkdtempSync(path.join(os.tmpdir(), 'orca-accel-'));
const syntaxCheck = (name, code) => {
  const tmp = path.join(work, path.basename(name));
  fs.writeFileSync(tmp, code);
  execFileSync(process.execPath, ['--check', tmp], { stdio: 'inherit' });
};

const applyPatches = (content, patches, fileLabel) => {
  let out = content;
  for (const [needle, replacement, why] of patches) {
    const n = out.split(needle).length - 1;
    if (n !== 1) {
      console.error(`orca: menu accelerator patch "${why}" in ${fileLabel}: ${n} matches for ${JSON.stringify(needle)}, want 1`);
      process.exit(1);
    }
    out = out.replace(needle, replacement);
  }
  return out;
};

// As of 1.4.302 (15f0e7bd295), upstream split the main bundle chunks:
//   - out/main/chunks/main-startup-*.js: loaded synchronously at startup; holds
//     File > Quit (`menu.quit` / bare `quit` role) and the macOS tray helper.
//     Our runtime `Menu.setApplicationMenu` wrapper + Super-chord dispatch is
//     appended here so it installs before any window or menu is created.
//   - out/main/chunks/main-lazy-backend-ready-*.js: holds the rest of the app
//     menu (Edit/View items + `Menu.setApplicationMenu`).
//   - out/main/chunks/packed-backend-*.js: holds `loadInternal` /
//     `carryChatUiChoices`, where declarative profile settings are wired in.
const mainChunks = lookup('out/main/chunks');
const findSinglePackedChunk = (pattern, label) => {
  const matches = Object.entries(mainChunks?.files || {})
    .filter(([name, entry]) => pattern.test(name) && !entry.files && !entry.unpacked)
    .map(([name]) => name);
  if (matches.length !== 1) {
    console.error(`orca: expected 1 packed ${label} chunk in out/main/chunks, found ${JSON.stringify(matches)}`);
    process.exit(1);
  }
  return `out/main/chunks/${matches[0]}`;
};

const startupRel = findSinglePackedChunk(/^main-startup-[^/]+\.js$/, 'main-startup');
let startup = readPacked(startupRel);

const lazyReadyRel = findSinglePackedChunk(/^main-lazy-backend-ready-[^/]+\.js$/, 'main-lazy-backend-ready');
let lazyReady = readPacked(lazyReadyRel);

// Each entry: [needle, replacement, why]. All must match exactly once.
const STARTUP_PATCHES = [
  // File > Quit: with an onQuit handler, CmdOrCtrl+Q on every platform but
  // win32, spread from a platform ternary; without one, the bare quit role,
  // which Electron gives its own CommandOrControl+Q.
  ['...process.platform===`win32`?{}:{accelerator:`CmdOrCtrl+Q`}', '...process.platform===`win32`?{}:{accelerator:`Super+Q`}', 'quit accelerator'],
  ['{role:`quit`,label:n}', '{role:`quit`,label:n,accelerator:`Super+Q`}', 'quit role'],
];
startup = applyPatches(startup, STARTUP_PATCHES, startupRel);

const LAZY_READY_PATCHES = [
  // Edit > Copy / Select All / Undo / Redo: as of 1.4.322 (c5ec58c36a9),
  // upstream maps all four through `a0` + `o0`, giving macOS `Command+*` and
  // Linux no accelerator on copy/select-all plus non-registered `Ctrl+Z` /
  // `Ctrl+Shift+Z` overrides in `s0`. Rewrite `a0` to `Super+*`, apply it
  // unconditionally in `o0`, and drop `s0`'s Ctrl overrides so every Edit
  // chord is on Super.
  [
    'var a0={copy:`Command+C`,"select-all":`Command+A`,undo:`Command+Z`,redo:`Shift+Command+Z`}',
    'var a0={copy:`Super+C`,"select-all":`Super+A`,undo:`Super+Z`,redo:`Super+Shift+Z`}',
    'selection and undo/redo accelerator map',
  ],
  ['...n?{accelerator:a0[e]}:{}', '...{accelerator:a0[e]}', 'apply selection and undo/redo accelerators on Linux'],
  [
    'function s0(e){let t=t=>e?{}:{accelerator:t,registerAccelerator:!1};return[{...o0({action:`undo`,label:s.Ro(`menu.undo`,`Undo`),isMac:e}),...t(`Ctrl+Z`)},{...o0({action:`redo`,label:s.Ro(`menu.redo`,`Redo`),isMac:e}),...t(process.platform===`win32`?`Ctrl+Y`:`Ctrl+Shift+Z`)}]}',
    'function s0(e){return[o0({action:`undo`,label:s.Ro(`menu.undo`,`Undo`),isMac:e}),o0({action:`redo`,label:s.Ro(`menu.redo`,`Redo`),isMac:e})]}',
    'drop Linux Ctrl undo/redo overrides',
  ],
  // Edit > Cut role: Electron registers Ctrl+X for it, which took C-x from
  // the terminal (emacs C-x C-s, etc). Built by minified helper
  // `function J(e,t,n){return{role:e,label:s.Ro(t,n)}}`, so the call is
  // replaced with the same object plus the accelerator.
  ['J(`cut`,`menu.cut`,`Cut`)', '{role:`cut`,label:s.Ro(`menu.cut`,`Cut`),accelerator:`Super+X`}', 'cut role'],
  // Edit > Paste: CmdOrCtrl+V. The click handler stays.
  ['accelerator:`CmdOrCtrl+V`', 'accelerator:`Super+V`', 'paste accelerator'],
  // View > Toggle Full Screen role: F11 off macOS, which a terminal F11
  // (less, etc) should get; the Mac chord is Ctrl+Cmd+F.
  ['J(`togglefullscreen`,`menu.toggleFullScreen`,`Toggle Full Screen`)', '{role:`togglefullscreen`,label:s.Ro(`menu.toggleFullScreen`,`Toggle Full Screen`),accelerator:`Super+Ctrl+F`}', 'fullscreen role'],
  // View > Toggle Developer Tools: the role MenuItem's accelerator is passed
  // through -- Ctrl+Shift+I here, Alt+Cmd+I on macOS.
  ['accelerator:t.accelerator??void 0', 'accelerator:`Super+Alt+I`', 'devtools accelerator'],
];
lazyReady = applyPatches(lazyReady, LAZY_READY_PATCHES, lazyReadyRel);

let backendRel = null;
let backend = null;
if (settingsFile) {
  const backendCandidates = Object.entries(mainChunks?.files || {})
    .filter(([name, entry]) => /^packed-backend-[^/]+\.js$/.test(name) && !entry.files && !entry.unpacked)
    .map(([name]) => `out/main/chunks/${name}`)
    .filter((rel) => readPacked(rel).includes('this.cohorts.carryChatUiChoices('));
  if (backendCandidates.length !== 1) {
    console.error(
      `orca: expected 1 packed-backend chunk containing carryChatUiChoices, found ${JSON.stringify(backendCandidates)}`,
    );
    process.exit(1);
  }
  backendRel = backendCandidates[0];
  backend = readPacked(backendRel);
}

// The dispatch appended below unregisters every app-menu item by wrapping
// Menu.setApplicationMenu, so that must stay the only way a menu is set,
// anywhere in the app's JS: a window menu (setMenu), or another call site,
// would bring back Electron's default role chords (Ctrl+Q, Ctrl+X...) unseen.
//
// Walk both every packed JS file under out/ and every existing unpacked JS
// file under app.asar.unpacked/out/.
const jsFiles = [];
const walkPacked = (dir, pfx) => {
  for (const [name, entry] of Object.entries(dir.files || {})) {
    const rel = pfx ? `${pfx}/${name}` : name;
    if (entry.files) walkPacked(entry, rel);
    else if (!entry.unpacked && rel.startsWith('out/') && /\.(c|m)?js$/.test(name)) {
      jsFiles.push({
        rel,
        read: () => (
          rel === startupRel ? startup
            : rel === lazyReadyRel ? lazyReady
              : rel === backendRel ? backend
                : raw.subarray(dataBase + Number(entry.offset), dataBase + Number(entry.offset) + entry.size).toString('utf8')
        ),
      });
    }
  }
};
walkPacked(header, '');
const walkUnpacked = (dir, pfx) => {
  for (const e of fs.readdirSync(dir, { withFileTypes: true })) {
    const full = path.join(dir, e.name);
    const rel = `${pfx}/${e.name}`;
    if (e.isDirectory()) walkUnpacked(full, rel);
    else if (/\.(c|m)?js$/.test(e.name)) {
      jsFiles.push({
        rel,
        read: () => fs.readFileSync(full, 'utf8'),
      });
    }
  }
};
walkUnpacked(path.join(unpackedDir, 'out'), 'out');

let setters = 0;
const windowMenus = [];
const foreign = [];
for (const { rel, read } of jsFiles) {
  const t = read();
  setters += t.split('setApplicationMenu(').length - 1;
  // As of 1.4.290, main-startup-*.js calls `.setMenu(` on Orca's macOS-only
  // out-of-process menu-bar tray helper class (not BrowserWindow.setMenu).
  const stripped = rel === startupRel
    ? t.replace(/\binstanceof \w+\?\w+\.setMenu\(/g, '')
    : t;
  if (stripped.includes('.setMenu(')) windowMenus.push(rel);
  if (rel.startsWith('out/main/')) {
    for (const m of t.matchAll(/[{,]accelerator:(`[^`]*`|"[^"]*"|'[^']*')/g)) {
      const v = m[1].slice(1, -1);
      if (v !== '' && !v.startsWith('Super+')) foreign.push(`${rel}: ${v}`);
    }
  }
}
if (setters !== 1 || windowMenus.length) {
  console.error(`orca: ${setters} setApplicationMenu( call sites in out/ (want 1), setMenu( in ${JSON.stringify(windowMenus)}; the runtime unregistering would miss a menu`);
  process.exit(1);
}
if (foreign.length) {
  console.error(`orca: menu accelerators not on Super: ${JSON.stringify(foreign)}`);
  process.exit(1);
}

// The dispatch appended below is CommonJS; a bundle that went ESM would
// throw on its require at every start, with every needle still matching.
if (!startup.includes('require("electron")')) {
  console.error(`orca: ${startupRel} no longer require()s electron; the appended dispatch would not load`);
  process.exit(1);
}

// Registered, the accelerators would run ahead of the page (above), so a page
// binding of the same chord could never win -- and Chromium would still type
// the letter of a Super chord, Super being no text modifier to it (Super+V
// pasted *and* typed a "v"). So the macOS flow is rebuilt by hand:
//
//   * No app-menu item registers its chord. Menu.setApplicationMenu is
//     wrapped to set registerAccelerator false on every item, which Electron
//     reads at registration time -- so a role Electron gives a default chord
//     (Ctrl+Q quit, Ctrl+W close, Ctrl+R reload...) grabs nothing either,
//     whatever upstream adds or the minifier renames. That is how a Ctrl+Q
//     outlived 5d8a807a: the bare quit role carried no accelerator in the
//     source for a needle to find.
//   * The page gets every key before the menu does (Orca's own main-process
//     shortcut handlers still come first). Each page's top frame carries, in
//     an isolated world the page cannot reach, a capture listener that
//     cancels a Super chord's keypress for a printable key -- the text it
//     would insert, and nothing else (Super+Enter still submits) -- and a
//     bubbling listener that, once the keydown has been dispatched,
//     reports it if nothing in the page took it (preventDefault, or stopped
//     it before it reached window): a page binding of the same chord (the terminal's
//     Super+C/V/A, the file explorer's Super+Z, the shortcut recorder) wins,
//     as on macOS.
//   * The main process clicks the menu item for an unclaimed chord -- the
//     click Orca's renderer already routes to the terminal or the focused
//     field (ui:appMenuPaste, ui:appMenuSelectionAction). Only for a key that
//     webContents received, and only where it was typed: the report must
//     carry the token main gave the document's isolated world at injection
//     -- out of reach of the page's own script and of its frames, whose
//     console messages Electron attributes to the top frame -- and name a
//     Super keydown that before-input-event saw on that webContents within
//     the last second, which no main-process handler took, with the
//     webContents focused both when the key came and when the report does.
//     So a page -- a browser-pane site, a sandboxed plugin frame -- can
//     neither click menu items by forging the report, nor hold a real one
//     back until the focus has moved to a terminal. (The token is in the
//     report's console line, which DevTools at the verbose level and Orca's
//     own console listeners on a browser pane see; the page cannot.)
//     A key event sent into the webContents -- sendInputEvent, as Orca's
//     agent browser automation does -- counts as received: an agent driving
//     a focused browser pane can press Super+V or Super+Q there like a user.
//
// The one place the menu's action is the wrong one is Orca's Monaco editor:
// undo and select-all there are Monaco's own commands, bound to Ctrl+Z,
// Ctrl+Shift+Z and Ctrl+A on Linux (Cmd on macOS), and the menu's native
// undo/select-all reach only its hidden textarea. So inside a .monaco-editor
// the page script turns exactly Super+Z, Super+Shift+Z and Super+A into
// their Ctrl twins for Monaco, ahead of every listener below window. Copy, cut and paste need no
// such help: the menu's native clipboard actions fire the events Monaco
// handles.
//
// So every chord, Quit's included, now needs the page alive: in a hung or
// crashed window, or before its first dom-ready, no Super chord does
// anything, and the compositor is what closes it.
//
// Not in iframes: a field inside one (an Orca plugin frame, a site's
// embedded editor) still types the letter of a Super chord and gets no menu
// action, as before this patch -- its reports could not be told from a
// sandboxed frame's forgeries.
startup += `
/* orca: the app menu's Super chords, page first (nix/orca-menu-accelerators.js) */
;(() => {
  const { app, BrowserWindow, Menu, webContents } = require("electron")
  const { randomUUID } = require("crypto")
  const MARK = "orca-unclaimed-super-chord "
  const MODS = ["Meta", "Shift", "Control", "Alt"]
  const WORLD = 1086
  const unregister = (items) => {
    for (const it of items) {
      it.registerAccelerator = false
      if (it.submenu) unregister(it.submenu.items)
    }
  }
  const setApplicationMenu = Menu.setApplicationMenu
  Menu.setApplicationMenu = function (menu) {
    if (menu) unregister(menu.items)
    return setApplicationMenu.call(this, menu)
  }
  const page = (token) => \`(() => {
    addEventListener("keypress", (e) => { if (e.metaKey && e.key.length === 1) e.preventDefault() }, true)
    addEventListener("keydown", (e) => {
      // Exactly Super+Z, Super+Shift+Z, Super+A, by the layout's letter --
      // not Super+Shift+A, which is Orca's own editor.addReviewNote.
      const k = e.key.toLowerCase()
      if (!e.isTrusted || e.defaultPrevented || e.isComposing || !e.metaKey || e.ctrlKey || e.altKey
        || !(k === "z" || (k === "a" && !e.shiftKey))) return
      const t = e.target
      if (!(t instanceof Element) || !t.closest(".monaco-editor")) return
      e.preventDefault()
      e.stopImmediatePropagation()
      t.dispatchEvent(new KeyboardEvent("keydown", { key: e.key, code: e.code, keyCode: e.keyCode, which: e.which,
        ctrlKey: true, shiftKey: e.shiftKey, bubbles: true, cancelable: true, composed: true }))
    }, true)
    addEventListener("keydown", (e) => {
      if (e.isTrusted && e.metaKey && !\${JSON.stringify(MODS)}.includes(e.key))
        setTimeout(() => e.defaultPrevented || console.debug(
          \${JSON.stringify(MARK + token + " ")} + [e.code, e.key, +e.ctrlKey, +e.altKey, +e.shiftKey].join(" ")))
    })
  })()\`
  const norm = (a) => {
    const p = a.split("+"), k = p.pop()
    return [...p.map((m) => m.toLowerCase()).sort(), k.toUpperCase()].join("+")
  }
  const find = (items, want) => {
    for (const it of items) {
      if (!it.visible || !it.enabled) continue
      const hit = it.submenu ? find(it.submenu.items, want)
        : it.accelerator && norm(it.accelerator) === want && it
      if (hit) return hit
    }
    return null
  }
  app.on("web-contents-created", (_, wc) => {
    // Chords typed and not yet reported, oldest first: a busy renderer can
    // report one after the next has come in.
    let pending = []
    // The current document's: a report without it is a forgery.
    let token = null
    const focused = () => webContents.getFocusedWebContents() === wc
    wc.on("dom-ready", () => {
      token = randomUUID()
      wc.executeJavaScriptInIsolatedWorld(WORLD, [{ code: page(token) }])
        .catch((err) => console.error("orca: menu chord script not injected:", err))
    })
    // Nothing typed carries over to another page, nor to another focus.
    wc.on("blur", () => { pending = [] })
    wc.on("did-start-navigation", (e, _url, isInPlace, isMainFrame) => {
      if ((e.isMainFrame ?? isMainFrame) && !(e.isSameDocument ?? isInPlace)) pending = []
    })
    wc.on("before-input-event", (event, input) => { try {
      if (input.type !== "keyDown" || !input.meta || MODS.includes(input.key)) return
      // The layout's letter where the key yields one -- so on a non-Latin
      // layout (Super+C typing "с") no Latin chord matches.
      const key = input.key.length === 1 ? input.key : /^Key[A-Z]$/.test(input.code) ? input.code.slice(3) : input.key
      const want = norm(["Super", input.control && "Ctrl", input.alt && "Alt", input.shift && "Shift", key].filter(Boolean).join("+"))
      const menu = Menu.getApplicationMenu()
      const item = menu && find(menu.items, want)
      if (!item || !focused()) return
      const report = [input.code, input.key, +input.control, +input.alt, +input.shift].join(" ")
      // After every listener has run: a key one of Orca's own main-process
      // handlers took is theirs.
      queueMicrotask(() => {
        if (event.defaultPrevented) return
        const now = Date.now()
        pending = pending.filter((p) => now - p.at <= 1000)
        pending.push({ item, report, at: now })
      })
    } catch (err) {
      console.error("orca: menu chord:", err)
    } })
    wc.on("console-message", (e) => {
      try {
        const m = e.message
        if (!pending.length || !token || typeof m !== "string" || !m.startsWith(MARK + token + " ")) return
        const now = Date.now()
        pending = pending.filter((p) => now - p.at <= 1000)
        const i = pending.findIndex((p) => MARK + token + " " + p.report === m)
        if (i < 0) return
        const { item } = pending[i]
        pending = pending.slice(i + 1)
        if (!focused()) return
        item.click({ triggeredByAccelerator: true, metaKey: true }, BrowserWindow.getFocusedWindow() ?? undefined, wc)
      } catch (err) {
        console.error("orca: menu chord:", err)
      }
    })
  })
})();
`;

// Declarative profile settings applied inside loadInternal right after Orca's
// own load migrations (including carryChatUiChoices), setting loadNeedsSave
// only when a value actually changes so Orca persists it through its own
// SQLite authority.
if (settingsFile) {
  const desiredSettings = JSON.parse(fs.readFileSync(settingsFile, 'utf8'));
  if (!desiredSettings || typeof desiredSettings !== 'object' || Array.isArray(desiredSettings)) {
    console.error(`orca: ${settingsFile}: expected a JSON object`);
    process.exit(1);
  }
  const loadStateNeedle =
    'y={...this.cohorts.carryChatUiChoices(this.cohorts.seedDeleteOrcaChatsWithWorkspace(w7i(this.cohorts.keepMobileButtonForExistingProfiles(this.cohorts.keepAppRailAndActivityCenterOffForExistingProfiles(this.cohorts.seedWorktreeCardStyle(this.cohorts.keepResumeOnRestartOffForExistingProfiles(this.cohorts.migrateTelemetry(g,i,n),o),c),c),c),c,this.runtime),c),o,v),chatUiLaunchTipAudience:v}';
  const loadStateMatches = backend.split(loadStateNeedle).length - 1;
  if (loadStateMatches !== 1) {
    console.error(
      `orca: declarative settings patch: ${loadStateMatches} matches in ${backendRel}, want 1`,
    );
    process.exit(1);
  }
  const loadStateReplacement =
    'y=__applyNixOrcaSettings({...this.cohorts.carryChatUiChoices(this.cohorts.seedDeleteOrcaChatsWithWorkspace(w7i(this.cohorts.keepMobileButtonForExistingProfiles(this.cohorts.keepAppRailAndActivityCenterOffForExistingProfiles(this.cohorts.seedWorktreeCardStyle(this.cohorts.keepResumeOnRestartOffForExistingProfiles(this.cohorts.migrateTelemetry(g,i,n),o),c),c),c),c,this.runtime),c),o,v),chatUiLaunchTipAudience:v},this.runtime)';
  backend = backend.replace(loadStateNeedle, loadStateReplacement);
  backend += `
/* orca: declarative profile settings (nix/orca-menu-accelerators.js) */
function __applyNixOrcaSettings(state, runtime) {
  const desired = ${JSON.stringify(desiredSettings)};
  let settings = state.settings;
  let changed = false;
  for (const [key, value] of Object.entries(desired)) {
    if (JSON.stringify(settings?.[key]) !== JSON.stringify(value)) {
      if (!changed) settings = { ...settings };
      settings[key] = value;
      changed = true;
    }
  }
  if (!changed) return state;
  runtime.loadNeedsSave = true;
  return { ...state, settings };
}
`;
}

syntaxCheck(startupRel, startup);
syntaxCheck(lazyReadyRel, lazyReady);
if (backendRel) syntaxCheck(backendRel, backend);

// Rebuild the packed payload section in header order, substituting only the
// patched packed chunks and leaving every unpacked entry verbatim.
const replacements = new Map([
  [startupRel, Buffer.from(startup, 'utf8')],
  [lazyReadyRel, Buffer.from(lazyReady, 'utf8')],
]);
if (backendRel) replacements.set(backendRel, Buffer.from(backend, 'utf8'));
const chunks = [];
let nextOffset = 0;
const rewritePacked = (dir, pfx) => {
  for (const [name, entry] of Object.entries(dir.files || {})) {
    const rel = pfx ? `${pfx}/${name}` : name;
    if (entry.files) {
      rewritePacked(entry, rel);
    } else if (!entry.unpacked) {
      let buf;
      if (replacements.has(rel)) {
        buf = replacements.get(rel);
        entry.size = buf.length;
        if (entry.integrity) entry.integrity = integrityFor(buf, entry.integrity.blockSize);
      } else {
        const off = dataBase + Number(entry.offset);
        buf = raw.subarray(off, off + entry.size);
      }
      entry.offset = String(nextOffset);
      chunks.push(buf);
      nextOffset += buf.length;
    }
  }
};
rewritePacked(header, '');

// Chromium Pickle header layout:
//   uint32(4), uint32(headerPickleSize), uint32(headerPickleSize - 4),
//   uint32(jsonBuf.length), jsonBuf, 0..3 zero pad bytes to 4-byte alignment.
const jsonBuf = Buffer.from(JSON.stringify(header), 'utf8');
const padLen = (4 - (jsonBuf.length % 4)) % 4;
const innerPicklePayload = 4 + jsonBuf.length + padLen;
const outerPickleSize = 4 + innerPicklePayload;
const prefix = Buffer.alloc(16);
prefix.writeUInt32LE(4, 0);
prefix.writeUInt32LE(outerPickleSize, 4);
prefix.writeUInt32LE(innerPicklePayload, 8);
prefix.writeUInt32LE(jsonBuf.length, 12);

const outFd = fs.openSync(dest, 'w');
try {
  fs.writeSync(outFd, prefix);
  fs.writeSync(outFd, jsonBuf);
  if (padLen) fs.writeSync(outFd, Buffer.alloc(padLen));
  for (const c of chunks) fs.writeSync(outFd, c);
} finally {
  fs.closeSync(outFd);
}
fs.rmSync(work, { recursive: true, force: true });
