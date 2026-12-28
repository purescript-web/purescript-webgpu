export const mapRead = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.MAP_READ : 0x0000;
export const mapWrite = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.MAP_WRITE : 0x0000;
export const copySrc = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.COPY_SRC : 0x0000;
export const copyDst = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.COPY_DST : 0x0000;
export const index = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.INDEX : 0x0000;
export const vertex = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.VERTEX : 0x0000;
export const uniform = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.UNIFORM : 0x0000;
export const storage = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.STORAGE : 0x0000;
export const indirect = globalThis.GPUBufferUsage ? globalThis.GPUBufferUsage.INDIRECT : 0x0000;
export const queryResolve = globalThis.GPUBufferUsage
  ? globalThis.GPUBufferUsage.QUERY_RESOLVE
  : 0x0000;
