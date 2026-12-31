"""Check the deferred reflection example against Nu's stock shader with Python 3."""

from math import isclose
from pathlib import Path
from unittest import TestCase, main


class ResolvedReflections(TestCase):
    def test_example(self):
        # check the descriptors written by the coloring pass
        nu = Path(__file__).resolve().parents[2]
        renderer = (nu / "Nu/Vulkan/VulkanPhysicallyBased.fs").read_text(encoding="utf-8")
        draw = renderer.split("let drawPhysicallyBasedDeferredColoringSurface", 1)[1].split("\n    let ", 1)[0]
        textures, samplers = draw.split("Pipeline.specifyDescriptorSet 1 ", 1)
        self.assertIn("Pipeline.specifyDescriptorSet 0 ", textures)
        self.assertIn("Pipeline.writeDescriptorSampledTexture 15 0 ssrlTexture vkSet", textures)
        self.assertIn("Pipeline.writeDescriptorSampler 0 0 unfilteredSampler vkSet", samplers)

        # check both ends of the reflection texture
        assets = nu / "Nu.Template.ImSim.Empty/Assets/Default"
        trace = (assets / "PhysicallyBasedDeferredSsrl.frag").read_text(encoding="utf-8")
        shader = (assets / "PhysicallyBasedDeferredColoring.frag").read_text(encoding="utf-8")
        self.assertIn("specularScreen = (lightAccum + diffuse + emission) * lighting.ssrlIntensity + lighting.ssrlBoost;", trace)
        self.assertIn("vec3 specularEnvironment = environmentFilter * ambientLight;", shader)
        self.assertIn("ssrlOut = vec4(specularScreen * specularScreenWeight, specularScreenWeight);", trace)
        self.assertIn("layout(set = 0, binding = 15) uniform texture2D ssrlTexture;", shader)
        self.assertIn("layout(set = 1, binding = 0) uniform sampler unfilteredSampler;", shader)

        # match the documented sample and blend to the shader, allowing line wrapping
        readme = (nu.parent / "ReadMe.md").read_text(encoding="utf-8")
        section = readme.split("Resolved reflections in custom deferred coloring", 1)[1]
        example = section.split("```glsl", 1)[1].split("```", 1)[0]
        sample = "vec4 ssrl = lighting.ssrlEnabled == 1 ? texture(sampler2D(ssrlTexture, unfilteredSampler), texCoords)"
        blend = "vec3 specular = ((1.0 - ssrl.a) * specularEnvironment + ssrl.rgb) * scatterSingle;"
        self.assertEqual(" ".join(example.split()), sample + " : vec4(0.0); " + blend)
        self.assertIn(" ".join(example.split()), " ".join(shader.split()))

        # keep the wider multiple-scattering contribution after the reflection blend
        multiple = "specular += scatterMultiple * (irradiance * ambientLight + ssgi * material.b);"
        self.assertIn(multiple, shader.split(blend, 1)[1].split("// write color", 1)[0])
        self.assertIn("Keep the separate multiple-scattering addition", section)

    def test_weights(self):
        # check one color channel with an environment value of 0.8
        for enabled, rgb, alpha, expected in (
            (False, 0.6, 1.0, 0.8),
            (True, 0.0, 0.0, 0.8),
            (True, 0.1, 0.25, 0.7),
            (True, 0.6, 1.0, 0.6),
        ):
            actual = (1.0 - alpha) * 0.8 + rgb if enabled else 0.8
            self.assertTrue(isclose(actual * 0.4, expected * 0.4))

        # reject a second application of the partial weight
        self.assertFalse(isclose(0.75 * 0.8 + 0.25 * 0.1, 0.7))


if __name__ == "__main__":
    main()
