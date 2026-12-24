"use strict"

// Use Connect-Web with the original descriptor, independently of generated bindings.
import assert from "node:assert/strict"
import { ConnectError, createClient } from "@connectrpc/connect"
import { createConnectTransport } from "@connectrpc/connect-web"

export function path(method) {
  return "/" + method.parent.typeName + "/" + method.name
}

export async function checkUnary(baseUrl, method, input, headers, expected = 200) {
  const client = createClient(method.parent, createConnectTransport({
    baseUrl, useBinaryFormat: true,
    async fetch(url, options) {
      const res = await fetch(url, options)
      assert.equal(res.status, expected, method.name + " " + res.status)
      assert.match(res.headers.get("cache-control") ?? "", /no-store/)
      assert.equal(res.headers.get("content-type")?.split(";")[0], expected === 200 ? "application/proto" : "application/json")
      return res
    },
  }))
  try {
    return await client[method.localName](input ?? {}, { headers, timeoutMs: 10000 })
  } catch (error) {
    if (expected === 200 || !(error instanceof ConnectError) || !error.isWireError) throw error
    return error
  }
}

// Exercise malformed input directly. Generated clients omit unknown fields.
export async function checkRejected(baseUrl, method, body, expected, headers) {
  const res = await fetch(baseUrl + path(method), {
    method: "POST", headers: { "Connect-Protocol-Version": "1", "Content-Type": "application/proto", ...headers }, body,
  })
  assert.equal(res.status, expected)
  const codes = { 400: "invalid_argument", 415: "unimplemented", 501: "unimplemented", 504: "deadline_exceeded" }
  assert.equal((await res.json()).code, codes[expected])
}
