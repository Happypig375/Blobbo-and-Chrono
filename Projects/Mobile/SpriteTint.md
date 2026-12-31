# Optional precision hints for sprite batches

Keep the default pipeline unless every sampled channel and tint, including
alpha and any additive emission, stays in [0, 1]. The driver may ignore the
hints. Texture coordinates retain full precision.

To try this in Mobile, copy the following files before building. The Gameplay
package in `AssetGraph.nuag` includes both shader extensions.

- Copy `Assets/Default/SpriteBatch.vert` to `Assets/Gameplay/SpriteTint.vert`.
- Copy `Assets/Examples/SpriteTint.frag` to `Assets/Gameplay/SpriteTint.frag`.

Add this override inside `MobilePlugin`. If the plugin already defines the
property, add the descriptor to its existing map.

```fsharp
    override this.UserDefinedPipeline2dDescriptors =

        // register the optional sprite batch alongside the inherited pipelines
        let descriptor : UserDefinedPipeline2dDescriptor =
            { Pipeline2dType = SpriteBatchPipeline
              PipelineName = "Sprite Tint"
              ShaderPath = "Assets/Gameplay/SpriteTint"
              UserDefinedImageNames = [||]
              UserDefinedSettingNames = [||] }
        Map.add descriptor.PipelineName descriptor base.UserDefinedPipeline2dDescriptors
```

Set `SpriteDescriptor.PipelineName` to `"Sprite Tint"` for compatible batches.
Use `Constants.Render.PipelineNameDefault` for high dynamic range colors or
to revert. Verify both stages load and reload before comparing results.
A missing pipeline name can silently select the default.

After warmup, alternate stock and trial runs with the same sprite order,
textures, camera and blend modes. Include gradients, translucent edges and
thin glyphs drawn as atlas sprites. Ordinary text uses a separate pipeline.
Include batch switches in the cost. Keep the default if coverage changes,
an eight-bit channel differs by more than one step or the GPU time saved
falls within repeated stock run variation.
