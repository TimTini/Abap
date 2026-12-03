"use strict";

const fs = require("fs");
const path = require("path");
const { execFileSync } = require("child_process");
const { fileURLToPath, pathToFileURL } = require("url");
const { JSDOM, ResourceLoader } = require("jsdom");

const repoRoot = path.resolve(__dirname, "..", "..");
const viewerIndexPath = path.resolve(repoRoot, "viewer", "index.html");

function isRemoteUrl(url) {
  return /^(?:https?:)?\/\//i.test(String(url || "").trim());
}

function isSafeDataUrl(url) {
  return /^(?:data:font\/woff2|data:image\/(?:gif|jpeg|png|webp));base64,[A-Za-z0-9+/=\s]+$/i.test(String(url || "").trim());
}

function isPathInsideRoot(rootPath, candidatePath) {
  const relativePath = path.relative(rootPath, candidatePath);
  return relativePath === "" || (relativePath !== ".." && !relativePath.startsWith(`..${path.sep}`) && !path.isAbsolute(relativePath));
}

function collectDisallowedCssUrls(html) {
  const disallowed = [];
  const cssUrlPattern = /\burl\(\s*(["']?)([^"')]+)\1\s*\)/gi;
  let match = cssUrlPattern.exec(html);
  while (match) {
    const url = String(match[2] || "").trim();
    if (!url) {
      match = cssUrlPattern.exec(html);
      continue;
    }
    if (/^#/i.test(url) || isSafeDataUrl(url)) {
      match = cssUrlPattern.exec(html);
      continue;
    }
    disallowed.push(url);
    match = cssUrlPattern.exec(html);
  }
  return disallowed;
}

function assertSelfContainedInlineHtml(html) {
  if (/<script\b[^>]*\bsrc=/i.test(html)) {
    throw new Error("Inline viewer must not retain <script src=...> tags.");
  }
  if (/<link\b[^>]*rel=["']stylesheet["'][^>]*href=/i.test(html)) {
    throw new Error("Inline viewer must not retain stylesheet link tags.");
  }
  const disallowedCssUrls = collectDisallowedCssUrls(html);
  if (disallowedCssUrls.length) {
    throw new Error(`Inline viewer must not retain CSS url() assets: ${disallowedCssUrls.join(", ")}`);
  }
  const remoteRefs = [];
  const assetPattern = /\b(?:src|href)\s*=\s*["']([^"']+)["']/gi;
  let assetMatch = assetPattern.exec(html);
  while (assetMatch) {
    const url = String(assetMatch[1] || "").trim();
    if (isRemoteUrl(url)) {
      remoteRefs.push(url);
    }
    assetMatch = assetPattern.exec(html);
  }
  if (remoteRefs.length) {
    throw new Error(`Inline viewer must stay offline-only. Remote refs: ${remoteRefs.join(", ")}`);
  }
}

function checkInlineViewerFreshness() {
  const args = ["run", "python", "scripts/build-inline-viewer.py", "--check"];
  try {
    execFileSync("uv", args, { cwd: repoRoot, stdio: "pipe" });
  } catch (error) {
    if (error && error.code !== "ENOENT") {
      throw error;
    }
    execFileSync("python", args.slice(2), { cwd: repoRoot, stdio: "pipe" });
  }
}

function createMatchMediaStub() {
  return function matchMedia(query) {
    return {
      matches: false,
      media: String(query || ""),
      onchange: null,
      addListener() {},
      removeListener() {},
      addEventListener() {},
      removeEventListener() {},
      dispatchEvent() { return false; }
    };
  };
}

function setStableElementMetrics(element, metrics) {
  for (const [key, value] of Object.entries(metrics)) {
    Object.defineProperty(element, key, {
      configurable: true,
      get() {
        return value;
      }
    });
  }
}

function installStorageStubs(window) {
  const createBackingStore = () => new Map();

  function StorageStub(backingStore) {
    Object.defineProperty(this, "__store", {
      configurable: false,
      enumerable: false,
      value: backingStore
    });
  }

  StorageStub.prototype.getItem = function getItem(key) {
    const normalizedKey = String(key || "");
    return this.__store.has(normalizedKey) ? this.__store.get(normalizedKey) : null;
  };
  StorageStub.prototype.setItem = function setItem(key, value) {
    this.__store.set(String(key || ""), String(value || ""));
  };
  StorageStub.prototype.removeItem = function removeItem(key) {
    this.__store.delete(String(key || ""));
  };
  StorageStub.prototype.clear = function clear() {
    this.__store.clear();
  };
  StorageStub.prototype.key = function key(index) {
    const keys = Array.from(this.__store.keys());
    return Number.isInteger(index) && index >= 0 && index < keys.length ? keys[index] : null;
  };
  Object.defineProperty(StorageStub.prototype, "length", {
    configurable: true,
    enumerable: false,
    get() {
      return this.__store.size;
    }
  });

  Object.defineProperty(window, "Storage", {
    configurable: true,
    value: StorageStub
  });

  Object.defineProperty(window, "localStorage", {
    configurable: true,
    value: new StorageStub(createBackingStore())
  });
  Object.defineProperty(window, "sessionStorage", {
    configurable: true,
    value: new StorageStub(createBackingStore())
  });
}

class LocalOnlyResourceLoader extends ResourceLoader {
  fetch(urlString, options) {
    try {
      const url = new URL(urlString);
      if (url.protocol !== "file:" || url.hostname) {
        throw new Error(`Viewer resource must be a local file: ${url}`);
      }
      const requestedPath = fileURLToPath(url);
      if (!isPathInsideRoot(repoRoot, requestedPath)) {
        throw new Error(`Viewer resource is outside the repository: ${url}`);
      }
      const realPath = fs.realpathSync(requestedPath);
      if (!isPathInsideRoot(fs.realpathSync(repoRoot), realPath)) {
        throw new Error(`Viewer resource is outside the repository: ${url}`);
      }
      return super.fetch(pathToFileURL(realPath).href, options);
    } catch (error) {
      return Promise.reject(error);
    }
  }
}

async function waitForDomLoad(dom) {
  const { document } = dom.window;
  if (document.readyState === "complete") {
    return;
  }
  await new Promise((resolve) => {
    dom.window.addEventListener("load", resolve, { once: true });
  });
}

async function loadViewerDom(restoreStorage) {
  const dom = await JSDOM.fromFile(viewerIndexPath, {
    resources: new LocalOnlyResourceLoader(),
    runScripts: "dangerously",
    pretendToBeVisual: true,
    beforeParse(window) {
      window.matchMedia = createMatchMediaStub();
      window.HTMLCanvasElement.prototype.getContext = () => null;
      window.requestAnimationFrame = (cb) => window.setTimeout(() => cb(Date.now()), 0);
      window.cancelAnimationFrame = (id) => window.clearTimeout(id);
      window.scrollTo = () => {};
      window.alert = () => {};
      window.confirm = () => true;
      window.prompt = () => "";
      window.URL.createObjectURL = () => "blob:local";
      window.URL.revokeObjectURL = () => {};
      installStorageStubs(window);
      if (restoreStorage) restoreStorage(window);
      window.__clipboardWrites = [];
      window.navigator.clipboard = {
        writeText: async (text) => {
          window.__clipboardWrites.push({ type: "text", text: String(text || "") });
        },
        write: async (items) => {
          window.__clipboardWrites.push({ type: "items", items });
        }
      };
      if (window.HTMLElement && window.HTMLElement.prototype) {
        window.HTMLElement.prototype.scrollIntoView = function scrollIntoView() {};
      }
    }
  });

  await waitForDomLoad(dom);

  const runtime = dom.window.AbapViewerRuntime || {};
  const els = runtime.els || {};
  if (!runtime.services || !runtime.services.bootstrap) {
    throw new Error("Viewer service registry did not initialize.");
  }
  if (!els.inputText || !els.templatePreviewOutput || !els.declDescPanel) {
    throw new Error("Viewer runtime did not initialize expected DOM references.");
  }

  setStableElementMetrics(els.inputText, { clientHeight: 540, scrollHeight: 1800 });
  setStableElementMetrics(els.templatePreviewOutput, { clientHeight: 800, scrollHeight: 2400 });

  return dom;
}

async function renderFixture(abapSource) {
  const dom = await loadViewerDom();
  const { window } = dom;
  const runtime = window.AbapViewerRuntime || {};
  const els = runtime.els || {};

  els.inputText.value = String(abapSource || "");
  els.inputText.dispatchEvent(new window.Event("input", { bubbles: true }));
  els.parseBtn.click();

  await new Promise((resolve) => window.setTimeout(resolve, 0));

  return dom;
}

module.exports = {
  assertSelfContainedInlineHtml,
  checkInlineViewerFreshness,
  collectDisallowedCssUrls,
  loadViewerDom,
  renderFixture
};
