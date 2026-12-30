"use strict"

export function methodsOf(schema) {
  return schema.services.flatMap(service => service.methods)
}

// Pass as the service option to the purescript-protobuf generator.
export function connect(schema, { use, name, lines }) {
  const seen = new Set()
  for (const rpc of methodsOf(schema)) {
    const streaming = rpc.methodKind === "server_streaming"
    if (!streaming && rpc.methodKind !== "unary") throw new Error("Unsupported RPC kind: " + rpc.methodKind)
    if (seen.has(rpc.localName)) throw new Error("Duplicate method name: " + rpc.localName)
    seen.add(rpc.localName)
    const type = streaming ? "ServerStreamMethod" : "Method"
    use("Connect", streaming ? "ServerStreamMethod(..)" : "Method")
    const input = name(rpc.input)
    const output = name(rpc.output)
    lines.push(rpc.localName + " :: " + type + " " + input + " " + output,
      rpc.localName + " = " + (streaming ? "ServerStreamMethod " : "") + '{ path: "/' + rpc.parent.typeName + "/" + rpc.name +
      '", input: msg' + input + ", output: msg" + output + " }", "")
  }
}
