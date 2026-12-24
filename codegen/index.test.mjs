"use strict"

import assert from "node:assert/strict"
import test from "node:test"
import { connect, methodsOf } from "./index.mjs"

const method = {
  parent: { typeName: "example.Search" },
  name: "Query", localName: "query", methodKind: "unary",
  input: { name: "Request" }, output: { name: "Reply" },
}

function generate(...methods) {
  const schema = { services: methods.map(m => ({ methods: [m] })) }
  assert.deepEqual(methodsOf(schema), methods)
  const imports = []
  const lines = []
  connect(schema, { use: (...args) => imports.push(args), name: m => "Search" + m.name, lines })
  return { imports, lines }
}

test("uses the schema's message names and the fully qualified unary path", () => {
  assert.deepEqual(generate(method), {
    imports: [["Connect", "Method"]],
    lines: [
      "query :: Method SearchRequest SearchReply",
      'query = { path: "/example.Search/Query", input: msgSearchRequest, output: msgSearchReply }',
      "",
    ],
  })
  assert.deepEqual(generate(), { imports: [], lines: [] })
})

test("rejects streaming and conflicting method bindings", () => {
  assert.throws(() => generate({ ...method, methodKind: "server_streaming" }), /Expected unary RPC/)
  assert.throws(() => generate(method, { ...method, parent: { typeName: "example.Other" } }), /Duplicate method/)
})
