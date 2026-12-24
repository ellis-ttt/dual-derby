module Main

import Offler.Camera
import Offler.Color
import Offler.Light
import Offler.Material
import Offler.Math
import Offler.Mesh
import Offler.Native.App
import Offler.Transform

%default covering

camera : Camera
camera = withClearColor (srgb 0.08 0.12 0.18)
           (orthographicCamera 2.0 (at (v3 0.0 0.0 4.0)))

renderFrame : Renderer r f =>
              r -> MeshHandle Triangles -> Handle StandardMaterial -> Double -> L IO ()
renderFrame renderer mesh material time = do
  Just frame <- beginFrame renderer camera defaultLights time
    | Nothing => pure ()
  let rotation = axisAngle (v3 0.0 0.0 1.0) time
  frame <- draw renderer frame mesh material (matOfQuat rotation)
  endFrame renderer frame

runScene : Renderer r f => Platform p => r -> p -> Status -> IO ()
runScene renderer platform _ = do
  vertices <- uploadMesh (rectangle 2.0 1.2)
  mesh <- createMesh renderer vertices.handle
  materialType <- registerMaterial {m = StandardMaterial} renderer
  material <- addMaterial renderer materialType (unlit (srgb 1.0 0.65 0.2))
  runLoop platform $ \time => do
    _ <- pollEvents platform
    LIO.run (renderFrame renderer mesh material time)

main : IO ()
main = launch (MkApp "Hello, World!" (soundless runScene))
