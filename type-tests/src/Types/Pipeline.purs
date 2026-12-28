module Test.Types.Pipeline where

import Prelude

import Effect (Effect)
import Web.GPU.GPUDevice (GPUDevice, createRenderPipelineAsync)
import Web.GPU.GPUPipelineLayout (GPUPipelineLayout, auto)
import Web.GPU.GPUShaderModule (GPUShaderModule)
import Web.GPU.Internal.RequiredAndOptional (r)

test :: GPUDevice -> GPUShaderModule -> GPUPipelineLayout -> Effect Unit
test device shader explicitLayout = do
  let
    pipeline layout = createRenderPipelineAsync device
      (r { layout, vertex: r { module: shader, entryPoint: "main" } })
  _ <- pipeline explicitLayout
  void $ pipeline auto
