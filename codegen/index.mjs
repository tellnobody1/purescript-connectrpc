"use strict"

export function methodsOf(schema) {
  return schema.services.flatMap(service => service.methods)
}

// Pass as the service option to the purescript-protobuf generator.
export function connect(schema, { use, name, lines }) {
  const seen = new Set()
  for (const rpc of methodsOf(schema)) {
    if (rpc.methodKind !== "unary") throw new Error("Expected unary RPC: " + rpc.name)
    if (seen.has(rpc.localName)) throw new Error("Duplicate method name: " + rpc.localName)
    seen.add(rpc.localName)
    use("Connect", "Method")
    const input = name(rpc.input)
    const output = name(rpc.output)
    lines.push(rpc.localName + " :: Method " + input + " " + output,
      rpc.localName + ' = { path: "/' + rpc.parent.typeName + "/" + rpc.name +
      '", input: msg' + input + ", output: msg" + output + " }", "")
  }
}
