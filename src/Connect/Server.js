"use strict"

export const arrayBuffer = request => () => request.arrayBuffer()
export const binaryResponse = bytes => options => () => new Response(bytes, options)
export const errorResponse = value => options => () => Response.json(value, options)
