"use strict"

export const getFetch = () => globalThis.fetch
export const setFetch = fetch => () => { globalThis.fetch = fetch }
export const newRequest = url => init => () => new Request(url, init)
export const bodyUsed = request => () => request.bodyUsed
export const hostResponse = status => () => new Response("host", { status })
export const setResponseHeader = response => key => value => () => response.headers.set(key, value)
export const streamResponse = start => () => new Response(
  new ReadableStream({ start: controller => start(controller)() }),
  { headers: { "Content-Type": "application/connect+proto" } }
)
export const enqueue = controller => bytes => () => controller.enqueue(bytes)
export const close = controller => () => controller.close()
export const bytes = request => () => request.bytes()
export const aborted = request => () => request.signal.aborted
export const locked = response => () => response.body.locked
