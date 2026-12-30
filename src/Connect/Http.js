"use strict"

export const readHeader = request => name => () => request.headers.get(name)
export const fetchImpl = url => options => () => fetch(url, options)
export const status = response => () => response.status
export const textImpl = response => () => response.text()
export const contentType = response => () => response.headers.get("content-type")
export const anySignal = signals => () => AbortSignal.any(signals)
