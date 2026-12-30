export const copySrc = globalThis.GPUTextureUsage ? globalThis.GPUTextureUsage.COPY_SRC : 0x0000;
export const copyDst = globalThis.GPUTextureUsage ? globalThis.GPUTextureUsage.COPY_DST : 0x0000;
export const textureBinding = globalThis.GPUTextureUsage
  ? globalThis.GPUTextureUsage.TEXTURE_BINDING
  : 0x0000;
export const storageBinding = globalThis.GPUTextureUsage
  ? globalThis.GPUTextureUsage.STORAGE_BINDING
  : 0x0000;
export const renderAttachment = globalThis.GPUTextureUsage
  ? globalThis.GPUTextureUsage.RENDER_ATTACHMENT
  : 0x0000;
