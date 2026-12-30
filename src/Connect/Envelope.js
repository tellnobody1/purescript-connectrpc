"use strict"

export const getReader = response => () => response.body.getReader()
export const read = reader => () => reader.read()
export const cancel = reader => () => reader.cancel()
export const release = reader => () => reader.releaseLock()
export const allocate = size => () => new Uint8Array(size)
export const copy = target => offset => source => () => target.set(source, offset)
