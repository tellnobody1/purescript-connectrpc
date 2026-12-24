"use strict"

export const getFetch = () => globalThis.fetch
export const setFetch = fetch => () => { globalThis.fetch = fetch }
export const newRequest = url => init => () => new Request(url, init)
export const bodyUsed = request => () => request.bodyUsed
export const hostResponse = status => () => new Response("host", { status })
export const setResponseHeader = response => key => value => () => response.headers.set(key, value)
