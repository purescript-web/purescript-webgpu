module Web.GPU.GPUPipelineLayout
  ( GPUPipelineLayout
  , auto
  ) where

data GPUPipelineLayout

-- | Infer the pipeline layout from the shader stages in a render or compute
-- | pipeline descriptor. Use `getBindGroupLayout` on the resulting pipeline.
foreign import auto :: GPUPipelineLayout
