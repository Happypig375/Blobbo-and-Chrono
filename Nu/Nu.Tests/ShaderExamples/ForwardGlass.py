"""Link a custom pane with the stock vertex shader and test its sampling logic."""
from pathlib import Path
from subprocess import run
from tempfile import TemporaryDirectory

# check the two inputs in the forward pass
example = Path(__file__).resolve().with_suffix(".glsl")
nu = example.parents[2]
shader = nu / "Nu.Template.ImSim.Empty/Assets/Default/PhysicallyBasedForwardStatic.frag"
source = shader.read_text()
renderer = (nu / "Nu/Vulkan/VulkanPhysicallyBased.fs").read_text()
forward = renderer.split("let beginPhysicallyBasedForwardSurfaces")[1]
forward = forward.split("let drawPhysicallyBasedForwardSurfaces")[0]
for binding, name in ((2, "depthTexture"), (3, "colorTexture")):
    if (f"Pipeline.writeDescriptorSampledTexture {binding} 0 {name} vkSet" not in forward or
            f"layout(set = 0, binding = {binding}) uniform texture2D {name};" not in source):
        raise RuntimeError(f"Check forward binding {binding} for {name}.")

# call the example after calculating the linear depth of the pane
output = "compositionOut = vec4(color, alpha);"
if source.count(output) != 1 or "depthOut = -(eye.view * position).z;" not in source.split(output)[0]:
    raise RuntimeError("Check the template's depth and color outputs.")
source = source.replace("void main()", example.read_text() + "\nvoid main()")
call = "forwardGlass(color, depthOut, vec2(1.5, -0.5), 0.25, 0.5)"
source = source.replace(output, f"compositionOut = vec4({call}, alpha);")

# link the shader pair and validate both modules
with TemporaryDirectory() as directory:
    fragment = Path(directory) / "Glass.frag"
    fragment.write_text(source)
    run(["glslangValidator", "-V", "-l", shader.with_suffix(".vert"), fragment], check=True, cwd=directory)
    for module in ("vert.spv", "frag.spv"):
        run(["spirv-val", module], check=True, cwd=directory)

    # exercise the same function with checked texture reads
    test = Path(directory) / "GlassTest"
    run(["c++", "-std=c++17", example.with_suffix(".cpp"), "-o", test], check=True, cwd=directory)
    run([test], check=True, cwd=directory)
print("Validated both shader stages and passed the glass sampling checks.")
