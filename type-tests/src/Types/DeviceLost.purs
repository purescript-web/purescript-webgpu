module Test.Types.DeviceLost where

import Effect (Effect)
import Promise (Promise)
import Web.GPU.GPUDevice (GPUDevice, GPUDeviceLostInfo, GPUDeviceLostReason(..), lossMessage, lossReason, lost)

test :: GPUDevice -> Effect (Promise GPUDeviceLostInfo)
test = lost

reason :: GPUDeviceLostInfo -> GPUDeviceLostReason
reason = lossReason

message :: GPUDeviceLostInfo -> String
message = lossMessage

wasDestroyed :: GPUDeviceLostReason -> Boolean
wasDestroyed = case _ of
  Destroyed -> true
  Unknown -> false
