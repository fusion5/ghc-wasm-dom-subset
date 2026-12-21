import http from "node:http";
import fs from "node:fs/promises";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { createRequire } from "node:module";

const [wasmFile, jsffiFile] = process.argv.slice(2);
if (!wasmFile || !jsffiFile) {
  console.error("Usage: node run.mjs <wasm-file> <jsffi-file>");
  process.exit(2);
}

const harnessDir = path.dirname(fileURLToPath(import.meta.url));
const require = createRequire(import.meta.url);
const playwrightCorePath = process.env.PLAYWRIGHT_CORE_PATH || "playwright-core";
const { chromium } = require(playwrightCorePath);

const routes = {
  "/": { file: path.join(harnessDir, "index.html"), type: "text/html; charset=utf-8" },
  "/index.html": { file: path.join(harnessDir, "index.html"), type: "text/html; charset=utf-8" },
  "/wasi-shim.mjs": { file: path.join(harnessDir, "wasi-shim.mjs"), type: "application/javascript; charset=utf-8" },
  "/test.wasm": { file: path.resolve(wasmFile), type: "application/wasm" },
  "/ghc_wasm_jsffi.js": { file: path.resolve(jsffiFile), type: "application/javascript; charset=utf-8" },
};

const server = http.createServer(async (req, res) => {
  const reqPath = (req.url || "/").split("?")[0];

  if (reqPath === "/api/text") {
    res.writeHead(200, {
      "Content-Type": "text/plain; charset=utf-8",
      "X-Test-Header": "hello-header",
    });
    res.end("hello from server");
    return;
  }

  if (reqPath === "/api/echo") {
    const chunks = [];
    for await (const chunk of req) {
      chunks.push(chunk);
    }
    const body = Buffer.concat(chunks);
    res.writeHead(200, {
      "Content-Type": "application/octet-stream",
      "X-Echo-Method": req.method || "",
      "X-Echo-Header": String(req.headers["x-custom"] || ""),
    });
    res.end(body);
    return;
  }

  if (reqPath === "/api/json") {
    res.writeHead(200, { "Content-Type": "application/json; charset=utf-8" });
    res.end(
      JSON.stringify({
        tpInt: 42,
        tpBool: true,
        tpText: "fetched",
        tpList: [1, null, 3],
      })
    );
    return;
  }

  if (reqPath === "/api/status/404") {
    res.writeHead(404, "Not Found", { "Content-Type": "text/plain; charset=utf-8" });
    res.end("missing resource body");
    return;
  }

  if (reqPath === "/api/stream") {
    res.writeHead(200, { "Content-Type": "application/octet-stream" });
    res.write("part-1-");
    res.write("part-2-");
    res.end("part-3");
    return;
  }

  const entry = routes[reqPath];
  if (!entry) {
    res.writeHead(404);
    res.end("Not found");
    return;
  }
  try {
    const data = await fs.readFile(entry.file);
    res.writeHead(200, { "Content-Type": entry.type });
    res.end(data);
  } catch (err) {
    res.writeHead(500);
    res.end(String(err));
  }
});

await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
const { port } = server.address();
const url = `http://127.0.0.1:${port}/`;

let browser;
let exitCode = 1;

try {
  browser = await chromium.launch({ headless: true });
  const page = await browser.newPage();

  page.on("console", (msg) => {
    const text = msg.text();
    if (msg.type() === "error") {
      console.error(text);
    } else {
      console.log(text);
    }
  });

  page.on("pageerror", (err) => {
    console.error("Page error:", err);
  });

  await page.goto(url, { waitUntil: "domcontentloaded" });
  await page.waitForFunction(() => window.__wasmReady === true, { timeout: 30_000 });

  const initError = await page.evaluate(() => window.__wasmInitError || null);
  if (initError) {
    console.error("WASM initialization failed:\n" + initError);
    exitCode = 1;
  } else {
    const passed = await page.evaluate(() => window.__runTests());
    exitCode = passed ? 0 : 1;
  }
} finally {
  if (browser) await browser.close();
  server.close();
}

process.exit(exitCode);
