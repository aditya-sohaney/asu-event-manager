import { writeFileSync } from "node:fs";

const debugPort = process.env.CHROME_DEBUG_PORT || "9223";
const appUrl = process.env.APP_URL || "http://127.0.0.1:7879/";
const tabs = [
  ["Events", "#mod_events-btn_new_event"],
  ["Students", "#mod_students-btn_add_student"],
  ["Check-in", "#mod_scanner-scanner1_input"],
  ["Teams", "#mod_teams-teams_content"],
  ["Badge Designer", "#mod_id_designer-print_stock"],
  ["Reports", "#mod_reports-export_backup"]
];

const sleep = (milliseconds) => new Promise((resolve) => setTimeout(resolve, milliseconds));

async function pageTarget() {
  for (let attempt = 0; attempt < 40; attempt += 1) {
    try {
      const targets = await fetch(`http://127.0.0.1:${debugPort}/json/list`).then((r) => r.json());
      const page = targets.find((target) => target.type === "page");
      if (page) return page;
    } catch (_) {
      // Chrome may still be opening its debugging endpoint.
    }
    await sleep(250);
  }
  throw new Error("Chrome DevTools endpoint did not become ready.");
}

const target = await pageTarget();
const socket = new WebSocket(target.webSocketDebuggerUrl);
await new Promise((resolve, reject) => {
  socket.addEventListener("open", resolve, { once: true });
  socket.addEventListener("error", reject, { once: true });
});

let nextId = 1;
const pending = new Map();
socket.addEventListener("message", (event) => {
  const message = JSON.parse(event.data);
  if (!message.id || !pending.has(message.id)) return;
  const { resolve, reject } = pending.get(message.id);
  pending.delete(message.id);
  if (message.error) reject(new Error(message.error.message));
  else resolve(message.result);
});

function command(method, params = {}) {
  const id = nextId;
  nextId += 1;
  socket.send(JSON.stringify({ id, method, params }));
  return new Promise((resolve, reject) => pending.set(id, { resolve, reject }));
}

async function evaluate(expression) {
  const result = await command("Runtime.evaluate", {
    expression,
    awaitPromise: true,
    returnByValue: true
  });
  if (result.exceptionDetails) {
    throw new Error(result.exceptionDetails.exception?.description || "Browser evaluation failed.");
  }
  return result.result.value;
}

await command("Page.enable");
await command("Runtime.enable");
await command("Page.navigate", { url: appUrl });
await sleep(7000);

const title = await evaluate("document.title");
if (title !== "ASU Event Manager") throw new Error(`Unexpected title: ${title}`);

const results = [];
for (const [tabName, expectedSelector] of tabs) {
  const clicked = await evaluate(`(() => {
    const link = Array.from(document.querySelectorAll("a.nav-link"))
      .find((node) => node.textContent.trim() === ${JSON.stringify(tabName)});
    if (!link) return false;
    link.click();
    return true;
  })()`);
  if (!clicked) throw new Error(`Navigation tab was not found: ${tabName}`);
  // Google Sheets reads are network-bound; allow the selected module to finish
  // its first data fetch before checking rendered errors and taking a snapshot.
  await sleep(4500);

  const state = await evaluate(`(() => ({
    expected: Boolean(document.querySelector(${JSON.stringify(expectedSelector)})),
    errors: Array.from(document.querySelectorAll(".shiny-output-error"))
      .filter((node) => getComputedStyle(node).display !== "none")
      .map((node) => node.textContent.trim())
      .filter(Boolean)
  }))()`);
  if (!state.expected) throw new Error(`${tabName} is missing ${expectedSelector}`);
  if (state.errors.length) throw new Error(`${tabName} rendered errors: ${state.errors.join(" | ")}`);

  const screenshot = await command("Page.captureScreenshot", {
    format: "png",
    captureBeyondViewport: false
  });
  const safeName = tabName.toLowerCase().replace(/[^a-z0-9]+/g, "-");
  writeFileSync(`/tmp/asu-${safeName}.png`, Buffer.from(screenshot.data, "base64"));
  results.push(`${tabName}: OK`);
}

console.log(results.join("\n"));
socket.close();
