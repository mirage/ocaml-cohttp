#!/usr/bin/env node

const assert = require("assert");

// A chunk ends inside of the leaf.
const text = "a".repeat(128 * 1024 - 1) + "🌿 café";
const replies = {
  "/binary": { status: 200, response: new TextEncoder().encode(text).buffer },
  "/text": { status: 200, headers: "content-length: 3\r\n", responseText: text },
  "/failed": { status: 0, response: null },
};

// Stands in for the XMLHttpRequest of a browser.
global.XMLHttpRequest = class {
  responseType = "";
  open(_method, uri) {
    this.path = new URL(uri).pathname;
  }
  send() {
    Object.assign(this, replies[this.path], { readyState: 4 });
    setTimeout(() => this.onreadystatechange?.());
  }
  getAllResponseHeaders() {
    return this.headers ?? "";
  }
};

const tests = require("./cohttp_lwt_jsoo_test.bc.js");

async function main() {
  assert(tests.chunkSizeRejected(0));
  assert(tests.chunkSizeRejected(-1));
  assert(!tests.chunkSizeRejected(1));
  for (const sync of [false, true]) {
    const request = path => tests.request(sync, "http://localhost" + path);
    assert.deepStrictEqual(await request("/binary"), [200, text, "\r\n"]);
    assert.deepStrictEqual(await request("/text"), [200, text, "content-length: 3\r\n\r\n"]);
    await assert.rejects(request("/failed"), /XMLHttpRequest failed/);
  }
}

main();
