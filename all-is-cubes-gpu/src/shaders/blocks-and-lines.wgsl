// --- Interface declarations --------------------------------------------------

// TODO: These override declarations have initial values because naga-rust-embed does not yet
// support not having them. They are never actually used and should be removed when possible.

/// Light rendering style to use; a copy of [`GraphicsOptions::lighting_display`].
override light_option: i32 = 0;
/// 0 or 1 indicating whether to apply antialiasing to block texture texel edges.
override antialiasing_option: i32 = 0;
/// Whether to read and render the [`WgpuInstanceData::debug_text`] field.
override instance_debug_text: bool = true;

/// Information corresponding to `all_is_cubes::render::Camera`. Also includes some miscellaneous
/// data for rendering [`Space`], which hasn't yet demonstrated enough distinction
/// to be worth putting in a separate buffer.
struct ShaderSpaceCamera {
    world_to_clip_matrix: mat4x4<f32>,
    clip_to_eye_matrix: mat4x4<f32>,
    world_to_eye_matrix: mat4x4<f32>,
    // --- 16-byte aligned point ---
    /// Eye position in world coordinates. Used for computing distance in volumetric rendering.
    view_position: vec3<f32>,
    /// Scale factor for scene brightness.
    exposure: f32,
    // --- 16-byte aligned point ---
    /// How far out should be fully fogged?
    fog_distance: f32,
    /// Fog equation blending: 0 is realistic fog and 1 is distant more abrupt fog.
    fog_mode_blend: f32,
    _padding1: i32,
    _padding2: i32,
}

/// Mirrors `struct BPosition` + `struct BColor` on the Rust side.
/// This is a vertex attribute struct, so its layout does not need to match exactly.
struct WgpuBlockVertex {
    @location(0) cube_packed: u32,
    @location(1) position_in_cube_and_normal_and_resolution_packed: u32,
    @location(2) color_or_texture_packed: vec2<u32>,
    @location(3) relative_clamp_box: vec2<u32>,
}

/// Mirrors `struct WgpuInstanceData` on the Rust side.
struct WgpuInstanceData {
    @location(6) translation: vec3<f32>,
    @location(7) debug_text: vec4<u32>,
}

/// Mirrors `struct WgpuLinesVertex` on the Rust side.
struct WgpuLinesVertex {
    @location(0) position: vec3<f32>,
    @location(1) color: vec4<f32>,
}

/// This group is named camera_bind_group_layout in the code.
@group(0) @binding(0) var<uniform> camera: ShaderSpaceCamera;

// This group is named space_texture_bind_group_layout in the code.
@group(1) @binding(0) var light_texture: texture_3d<f32>;
@group(1) @binding(1) var block_g0_reflectance: texture_3d<f32>;
@group(1) @binding(2) var block_g1_reflectance: texture_3d<f32>;
@group(1) @binding(3) var block_g1_emission: texture_3d<f32>;
@group(1) @binding(4) var skybox_texture: texture_cube<f32>;
@group(1) @binding(5) var skybox_sampler: sampler;
@group(1) @binding(6) var light_nearest_sampler: sampler;

// This group is named blocks_static_bind_group in the code.
@group(2) @binding(0) var debug_font_texture: texture_2d<f32>;
// This sampler is linear but not for linear interpolation of block textures;
// rather, its input coordinates are distorted to create antialiased edges.
@group(2) @binding(1) var block_linear_sampler: sampler;

// --- Block vertex shader -------------------------------------------------------------------------

const VERTEX_COLOR_ATLAS_ID: u32 = 0xFFFFFF;

/// Vertex-to-fragment data for blocks
struct BlockFragmentInput {
    @builtin(position) clip_position: vec4<f32>,
    
    /// Cube position in world coordinates, used for space data lookups and to derive the
    /// fragment position in world coordinates.
    @interpolate(flat, either)
    @location(0) world_cube: vec3<f32>,

    /// Position of the fragment relative to the cube it belongs to.
    /// Range of 0.0 to 1.0 inclusive.
    @location(1) position_in_cube: vec3<f32>,

    /// Texture atlas ID in the lowest 24 bits; remaining bits same as in
    /// `position_in_cube_and_normal_and_resolution_packed`.
    /// Vertex color is denoted as an atlas ID of VERTEX_COLOR_ATLAS_ID.
    @interpolate(flat, either)
    @location(2) atlas_id_and_normal_and_resolution_packed: u32,
    
    /// Same as vertex attribute `color_or_texture`.
    @interpolate(perspective, centroid)
    @location(3) color_or_texture: vec4<f32>,

    /// Same as vertex attribute `clamp_min_max`.
    @interpolate(flat, either)
    @location(4) clamp_min_max: vec3<u32>,
    
    @location(5) fog_mix: f32,

    /// Same as instance attribute `debug_text`.
    @interpolate(flat, either)
    @location(6) debug_text: vec4<u32>,
}

@vertex
fn block_vertex_main(
    input: WgpuBlockVertex,
    instance_input: WgpuInstanceData,
) -> BlockFragmentInput {
    // Note: This would be much simpler with the built-in function unpack4xU8(), but that fails on
    // the WebGL2 backend: <https://github.com/gfx-rs/wgpu/issues/4525>. We can make this change if
    // we drop WebGL2 support.
    //
    // let cube = unpack4xU8(input.cube_packed).xyz;
    // let pnr_semi_unpacked = unpack4xU8(input.position_in_cube_and_normal_and_resolution_packed);
    // ...

    // Unpack cube (three u8s represented as one u32).
    let cube = vec3<u32>(
        input.cube_packed & 0xFFu,
        (input.cube_packed >> 8u) & 0xFFu,
        (input.cube_packed >> 16u) & 0xFFu
    );

    // Unpack position_in_cube (three u8s represented as one u32).
    let position_in_cube_fixed = vec3<u32>(
        input.position_in_cube_and_normal_and_resolution_packed & 0xFFu,
        (input.position_in_cube_and_normal_and_resolution_packed >> 8u) & 0xFFu,
        (input.position_in_cube_and_normal_and_resolution_packed >> 16u) & 0xFFu
    );
    // Undo fixed-point scale.
    let position_in_cube = vec3<f32>(position_in_cube_fixed) / 128.0;

    // Unpack color_or_texture f16s.
    let color_or_texture = vec4f(
        unpack2x16float(input.color_or_texture_packed.x),
        unpack2x16float(input.color_or_texture_packed.y),
    );

    // Unpack texture atlas ID and clamp box.
    var atlas_id: u32;
    var abs_clamp_box_packed: vec3u;
    if color_or_texture[3] < -0.5 {
        atlas_id = u32(round(-color_or_texture[3] - 1.0));
        abs_clamp_box_packed = absolutize_clamp_box(
            color_or_texture.xyz,
            input.relative_clamp_box,
        );
    } else {
        atlas_id = VERTEX_COLOR_ATLAS_ID;
        abs_clamp_box_packed = vec3u(0);
    }

    // Repack atlas ID to replace position_in_cube.
    // The new layout is `atlas_id << 0 | normal << 24 | resolution << 28`.
    let atlas_id_and_normal_and_resolution_packed =
        (u32(atlas_id) & 0xFFFFFFu) 
        | (input.position_in_cube_and_normal_and_resolution_packed & ~0xFFFFFFu);

    let world_cube = vec3<f32>(cube) + instance_input.translation;
    // TODO: eventually this should become a camera-relative position, not a world position,
    // to avoid precision issues.
    let world_position = world_cube + position_in_cube;

    return BlockFragmentInput(
        camera.world_to_clip_matrix * vec4f(world_position, 1.0), // clip_position
        world_cube,
        position_in_cube,
        atlas_id_and_normal_and_resolution_packed,
        color_or_texture,
        abs_clamp_box_packed,
        compute_fog(world_position),
        // select() makes data obviously constant if not needed
        select(vec4u(0), instance_input.debug_text, instance_debug_text),
    );
}

// --- Entry points for block fragment shading -----------------------------------------------------

fn block_fragment_common_initialization(in: BlockFragmentInput) -> BlockFragmentContext {
    let world_position = in.world_cube + in.position_in_cube;
    return BlockFragmentContext(
        in,
        world_position,
        /* camera_ray_direction: */ world_position - camera.view_position,
    );
}

/// Entry point for opaque geometry.
///
/// Always returns alpha = 1.
@fragment
fn block_fragment_opaque(in: BlockFragmentInput) -> @location(0) vec4<f32> {
    let ctx = block_fragment_common_initialization(in);
    let material = get_material_antialiased_opaque(ctx);
    let light_from_lit_surface: vec3f = material.reflectance.rgb * lighting(ctx) + material.emission;
    
    // material alpha is ignored -- it should always be 1.0 anyway
    return finalize(light_from_lit_surface, 1.0, ctx);
}

// Entry point for transparency under TransparencyOption::Surface.
//
// Returns premultiplied alpha.
@fragment
fn block_fragment_transparent_surface(in: BlockFragmentInput) -> @location(0) vec4<f32> {
    let ctx = block_fragment_common_initialization(in);
    let material = get_material(ctx);
    let light_from_lit_surface: vec3f =
        material.reflectance.rgb * lighting(ctx) * material.reflectance.a + material.emission;
    return finalize(light_from_lit_surface, material.reflectance.a, ctx);
}

/// Entry point for transparency under TransparencyOption::Volumetric.
///
/// Returns premultiplied alpha.
@fragment
fn block_fragment_transparent_volumetric(in: BlockFragmentInput) -> @location(0) vec4<f32> {
    let ctx = block_fragment_common_initialization(in);
    let resolution = unpack_resolution(in.atlas_id_and_normal_and_resolution_packed);
    
    var light_from_lit_surface_and_alpha: vec4f;
    // If the resolution is 1, use the closed-form formulas; if it is not, use raymarching.
    if (resolution == 1.0) {
        light_from_lit_surface_and_alpha = shade_uniform_volumetric(ctx);
    } else {
        light_from_lit_surface_and_alpha = raymarch_volumetric(ctx, resolution);
    }
    return finalize(light_from_lit_surface_and_alpha.rgb, light_from_lit_surface_and_alpha.a, ctx);
}

@fragment
fn block_fragment_visualize_overdraw(in: BlockFragmentInput) -> @location(0) vec4<f32> {
    let ctx = block_fragment_common_initialization(in);
    // Note that we are not doing the mathematically-simple thing of emitting 1.0 and rescaling
    // later, because that would not work if we only have Rgba8UnormSrgb render target support.
    return finalize(vec3f(1.0/32.0), 1.0, ctx);
}

// --- High-level components of block fragment shader ----------------------------------------------

/// Builds on `BlockFragmentInput` to include derived values which we compute in the
/// fragment shader, rather than passing them from the vertex shader and paying for
/// that data flow and interpolation.
struct BlockFragmentContext {
    in: BlockFragmentInput,
    
    /// Position of the fragment in world coordinates.
    world_position: vec3<f32>,

    /// Direction vector, in the world coordinate system, which points
    /// from the camera position to this fragment. Not normalized.
    /// 
    /// Requires that `world_position` is initialized.
    camera_ray_direction: vec3<f32>,
}


/// Apply the effects of distance fog and camera exposure to `lit_color`.
///
/// `lit_color` is an input RGB color which will be `mix()`ed with the fog.
/// `fog_alpha` scales the fog color, which may be used for premultiplied-alpha output.
fn apply_fog_and_exposure(
    lit_color: vec3<f32>,
    fog_mix: f32,
    fog_alpha: f32,
    view_direction: vec3<f32>,
) -> vec3<f32> {
    // Fog (= blending towards skybox)
    var fogged_color: vec3<f32>;
    if fog_mix > 0.001 { // only do skybox texture fetch if it will be used
        let fog_color = textureSampleLevel(skybox_texture, skybox_sampler, view_direction, 0).rgb;
        fogged_color = mix(lit_color, fog_color * fog_alpha, fog_mix);
    } else {
        fogged_color = lit_color;
    }

    // Exposure/eye adaptation
    let exposed_color = fogged_color.rgb * camera.exposure;

    return exposed_color;
}


/// Perform final processing steps common to all entry points.
///
/// `light` is the light from the scene hitting the camera.
/// `alpha` is alpha for the output image.
/// (`light` and `alpha` considered together should be interpreted as premultiplied.)
fn finalize(light: vec3f, alpha: f32, ctx: BlockFragmentContext) -> vec4f {
    let fragment_without_debug_text = vec4<f32>(
        apply_fog_and_exposure(light, ctx.in.fog_mix, alpha, ctx.camera_ray_direction),
        alpha,
    );

    if instance_debug_text {
        let debug_text_fragment: vec4f = render_debug_text(ctx);

        // Note: this is not a blend, but a branchless test. debug_text_fragment.a is always 0 or 1.
        return mix(
            fragment_without_debug_text,
            debug_text_fragment,
            debug_text_fragment.a
        );
    } else {
        return fragment_without_debug_text;
    }

}

// --- Lines shader --------------------------------------------------------------------------------
//
// This is in the same shader source file as the block shader so that it can share
// the camera struct and uniform.

/// Vertex-to-fragment data for lines
struct LinesFragmentInput {
    @builtin(position) clip_position: vec4<f32>,
    @location(0) color: vec4<f32>,
    @location(1) fog_mix: f32,
}

@vertex
fn lines_vertex(
    input: WgpuLinesVertex,
) -> LinesFragmentInput {
    return LinesFragmentInput(
        camera.world_to_clip_matrix * vec4<f32>(input.position, 1.0),
        input.color,
        compute_fog(input.position),
    );
}

@fragment
fn lines_fragment(input: LinesFragmentInput) -> @location(0) vec4<f32> {
    // TODO: refactor so that the skybox data is available when drawing lines,
    // then implement fogging. (Or maybe the skybox should be moved entirely to the
    // postprocessing pass?)
    return input.color;
}

// --- Skybox shader -------------------------------------------------------------------------------

/// Vertex-to-fragment data for skybox
struct SkyboxFragmentInput {
    @builtin(position) clip_position: vec4<f32>,
    @location(0) camera_ray_direction: vec3<f32>,
}

fn fullscreen_vertex_position(vertex_index: u32) -> vec4<f32> {
    return vec4<f32>(
        mix(-1.0, 3.0, f32(vertex_index == 1u)),
        mix(-1.0, 3.0, f32(vertex_index == 2u)),
        1.0, // make this a cube corner point
        1.0
    );
}

@vertex
fn skybox_vertex(
    @builtin(vertex_index) vertex_index: u32,
) -> SkyboxFragmentInput {
    // Construct the transpose (inverse) view rotation
    // to find the ray direction starting from our NDC-space triangle points.
    let inverse_view = transpose(mat3x3<f32>(
        camera.world_to_eye_matrix[0].xyz,
        camera.world_to_eye_matrix[1].xyz,
        camera.world_to_eye_matrix[2].xyz));

    let position = fullscreen_vertex_position(vertex_index);

    return SkyboxFragmentInput(
        position,
        inverse_view * (camera.clip_to_eye_matrix * position).xyz,
    );
}


@fragment
fn skybox_fragment(in: SkyboxFragmentInput) -> @location(0) vec4<f32> {
    return vec4<f32>(apply_fog_and_exposure(vec3(0.0), 1.0, 1.0, in.camera_ray_direction), 1.0);
}

// --- Volumetric rendering / raymarching ----------------------------------------------------------

/// Computes the thickness of material passed through.
///
/// Simplified calculation for when the block resolution is 1;
/// `raymarch_volumetric()` handles the general case.
fn volumetric_thickness(ctx: BlockFragmentContext) -> f32 {
    // Run a minimal version of the same raycasting algorithm we use on the CPU side.
    let t_delta = vec3<f32>(
        scale_to_integer_step_never_zero(ctx.in.position_in_cube.x, ctx.camera_ray_direction.x),
        scale_to_integer_step_never_zero(ctx.in.position_in_cube.y, ctx.camera_ray_direction.y),
        scale_to_integer_step_never_zero(ctx.in.position_in_cube.z, ctx.camera_ray_direction.z)
    );
    // t_delta now represents the distance, in units of
    // length(camera_ray_direction), to the next cube face. Normalize this
    // to obtain a length through the volume.
    let exit_t = min(t_delta.x, min(t_delta.y, t_delta.z));
    return exit_t * length(ctx.camera_ray_direction);
}

/// Render a cube of uniform transparent material.
fn shade_uniform_volumetric(ctx: BlockFragmentContext) -> vec4<f32> {
    var material = get_material(ctx);

    let thickness = volumetric_thickness(ctx);

    if material.reflectance.a < 1.0 {
        // Apply volumetric opacity adjusgment.
        // Convert alpha to transmittance (light transmitted / light received).
        let unit_transmittance = 1.0 - material.reflectance.a;
        // Adjust transmittance for the thickness relative to an assumed 1.0 thickness.
        let depth_transmittance = pow(unit_transmittance, thickness);
        // Convert back to alpha.
        material.reflectance.a = 1.0 - depth_transmittance;

        // Compute how the emission should be scaled to account for internal absorption and thickness.
        // Since voxel emission is defined as “emitted from the surface of a unit-thickness layer”,
        // the emission per length must be *greater* the more opaque the material is,
        // and yet also it is reduced the deeper we go.
        // This formula is the integral of that process.
        if unit_transmittance == 1.0 {
            // This is the integral
            //     ∫{0..thickness} unit_transmittance^x dx
            //   = ∫{0..thickness} 1 dx
            material.emission *= thickness;
        } else {
            // This is the integral
            //     ∫{0..thickness} unit_transmittance^x dx
            // in the case where `unit_transmittance` is not equal to 1.
            material.emission *= (depth_transmittance - 1.0) / (unit_transmittance - 1.0);
        }
    }

    let light_from_lit_surface: vec3f =
        material.reflectance.rgb * lighting(ctx) * material.reflectance.a + material.emission;
    return vec4f(light_from_lit_surface, material.reflectance.a);
}

/// Perform ray-marching along the path through this transparent block.
fn raymarch_volumetric(ctx: BlockFragmentContext, resolution: f32) -> vec4<f32> {
    // Fudge direction away from axis-alignedness to avoid dealing with infinities (in t_delta)
    //
    // and NaNs (in t_max). We don’t do this in our CPU raycaster, but GPU floating-point is
    // less well-behaved and we’re using a different inner loop.
    //
    // This fudge should be small enough to be visually unnoticeable.
    var camera_ray_direction = ctx.camera_ray_direction;
    camera_ray_direction = select(
        camera_ray_direction,
        vec3f(1e-12),
        abs(camera_ray_direction) < vec3f(1e-12),
    );

    let atlas_id = get_atlas_id(ctx);
    let clamp_box = unpack_clamp_box(ctx.in.clamp_min_max);
    // TODO(volumetric): light should be obtained from the actual raymarch position, but that is
    // slow. Fix this by computing the local lighting environment in the vertex shader, then
    // interpolating across that data.
    //
    // Or, as a cheap improvement, we could sample the lighting at the *first hit* rather than the
    // cube surface. (Note that doing this must incorporate the surface normal to look good.)
    let static_lighting = lighting(ctx);

    // Accumulated light along the ray's path.
    var accum_light = vec3f(0.0);
    // How much *future* light accumulation should be reduced due to absorption.
    // When this decays to zero, we have hit opacity and can stop.
    var accum_transmittance = 1.0;
    // Point we start the ray from. Start it just slightly under the surface so we don't trip
    // bounds checks.
    var initial_march_position_in_texture =
        ctx.in.color_or_texture.xyz + camera_ray_direction / 1024.0;
    // Safety step counter to avoid bugs turning into hangs.
    var step_count: u32 = 0;

    // Raycasting state.
    // This is a much more densely expressed version of the Amanatides & Woo algorithm
    // also implemented at all-is-cubes-base/src/raycast.rs
    var t_max: vec3f = vec3f(
        scale_to_integer_step(initial_march_position_in_texture.x, camera_ray_direction.x),
        scale_to_integer_step(initial_march_position_in_texture.y, camera_ray_direction.y),
        scale_to_integer_step(initial_march_position_in_texture.z, camera_ray_direction.z),
    );
    // t_delta is, for each axis, the change in t_max which occurs as a result of moving to a new
    // adjacent voxel in that direction.
    // TODO: review div/0 considerations
    let t_delta: vec3f = 1.0 / abs(camera_ray_direction);
    // Scale factor converting “t” values to world space length values.
    let scale_from_t_to_world_space = length(camera_ray_direction) / resolution;
    // Current voxel within the texture.
    // TODO: could be integer; should it be?
    var current_voxel: vec3f = floor(initial_march_position_in_texture);
    // For each axis, change to apply to `current_voxel` when we step in that axis.
    let step_directions: vec3f = sign(camera_ray_direction);
    // “t” distance along the ray as of the previous step.
    // Used to compute how much of the material the ray trafeled through.
    var previous_t_distance: f32 = 0.0;

    while accum_transmittance > 1e-4 && all(
        (current_voxel >= clamp_box.min) & (current_voxel < clamp_box.max)
    ) {
        step_count += 1;
        if step_count > 100 {
            // oops, not making progress; abort
            return vec4f(1.0, 0.0, 0.0, 1.0);
        }

        // Fetch the material from the current voxel, which is the material we are passing through.
        var material = get_material_from_texture_unfiltered(vec3i(current_voxel), atlas_id);
        if material.reflectance.a == 1.0 {
            // This is an opaque voxel, which will already have been drawn.
            // Don’t draw it again, to avoid any inconsistency with non-raymarching
            // and to be a little more efficient.
            break;
        }

        // Find which axis has the next surface the ray crosses.
        var step_axis = vec3<bool>(false, false, false);
        if t_max.x < t_max.y {
            if t_max.x < t_max.z {
                step_axis.x = true;
            } else {
                step_axis.z = true;
            }
        } else {
            if t_max.y < t_max.z {
                step_axis.y = true;
            } else {
                step_axis.z = true;
            }            
        }

        // Move in chosen direction
        current_voxel += step_directions * vec3f(step_axis);
        let new_t_distance: f32 = dot(t_max, vec3f(step_axis));
        t_max += t_delta * vec3f(step_axis);

        // Compute what thickness of the material we just passed through.
        let step_length: f32 = (new_t_distance - previous_t_distance) * scale_from_t_to_world_space;
        previous_t_distance = new_t_distance;

        // Done updating the raycast state, now compute what to draw.

        // Apply effect of material to accumulation.
        // TODO(volumetric): Deduplicate this code with shade_uniform_volumetric().
        let mat_unit_transmittance = 1.0 - material.reflectance.a;
        let mat_depth_transmittance = pow(mat_unit_transmittance, step_length);
        let mat_depth_alpha = 1.0 - mat_depth_transmittance;

        // Compute how the emission should be scaled to account for internal absorption and thickness.
        if mat_unit_transmittance == 1.0 {
            material.emission *= step_length;
        } else {
            material.emission *= (mat_depth_transmittance - 1.0) / (mat_unit_transmittance - 1.0);
        }

        accum_light += accum_transmittance * (
            material.reflectance.rgb 
                * static_lighting 
                * mat_depth_alpha  // material colors are non-premultiplied
            + material.emission
        );
        accum_transmittance *= mat_depth_transmittance;

    }

    let alpha = 1.0 - accum_transmittance;
    return vec4f(accum_light, alpha);
}

// --- Voxel material loading ----------------------------------------------------------------------

struct Material {
    reflectance: vec4<f32>,
    emission: vec3<f32>,
}

// Get the material details from vertex color or texture lookup.
// Does not apply texel edge antialiasing.
fn get_material(ctx: BlockFragmentContext) -> Material {
    let atlas_id = get_atlas_id(ctx);
    if atlas_id != VERTEX_COLOR_ATLAS_ID {
        // Texture coordinates.
        let atlas_id = get_atlas_id(ctx);

        let clamp_box = unpack_clamp_box(ctx.in.clamp_min_max);
        let clamped: vec3f = clamp(ctx.in.color_or_texture.xyz, clamp_box.min, clamp_box.max);
        // Note that coordinate rounding towards zero (truncation) is effectively floor(),
        // since the input is nonnegative.
        return get_material_from_texture_unfiltered(vec3i(clamped), atlas_id);
    } else {
        // Solid color.
        return Material(ctx.in.color_or_texture, vec3<f32>(0.0));
    }
}

/// Get the material details from vertex color or texture lookup.
/// Performs interpolation between neighboring voxels to create antialiased edges.
///
/// This function only produces correct results when the texels belonging to the surface
/// have alpha = 1 and all other texels nearby have alpha ≠ 1.
fn get_material_antialiased_opaque(ctx: BlockFragmentContext) -> Material {
    let atlas_id = get_atlas_id(ctx);
    if atlas_id != VERTEX_COLOR_ATLAS_ID {
        // Texture coordinates.
        let clamp_box = unpack_clamp_box(ctx.in.clamp_min_max);

        if antialiasing_option != 0 {
            let warped: vec3f = antialias_texel_coordinates(ctx.in.color_or_texture.xyz);
            let clamped_and_warped: vec3f = clamp(warped, clamp_box.min, clamp_box.max);
            let interpolated_material =
                get_material_from_texture_linear(clamped_and_warped, atlas_id);
            if interpolated_material.reflectance.a == 1.0 {
                // If interpolated alpha is 1, then all the inputs are 1 (ignoring rounding error).
                // This tells us that none of our our four lookups were out-of-bounds of the opaque
                // mesh, and the result is valid.
                return interpolated_material;
            } else {
                // Fall through to the non-antialiasing lookup to handle the edge of the surface.
                // GPU MSAA will antialias that edge.
                // (This strategy works for everything but the *corner* where an interior texel
                // edge meets a MSAA polygon edge; that corner will not have texture antialiasing.)
            }
        }
        
        // Non-antialiasing lookup
        {
            let clamped: vec3f = clamp(ctx.in.color_or_texture.xyz, clamp_box.min, clamp_box.max);
            // Note that coordinate rounding towards zero (truncation) is effectively floor(),
            // since the input is nonnegative.
            return get_material_from_texture_unfiltered(vec3i(clamped), atlas_id);
        }
    } else {
        // Solid color.
        return Material(ctx.in.color_or_texture, vec3<f32>(0.0));
    }
}

/// Get the texture atlas ID that `get_material_from_texture` uses, or
/// `VERTEX_COLOR_ATLAS_ID` if using vertex color.
fn get_atlas_id(ctx: BlockFragmentContext) -> u32 {
    return ctx.in.atlas_id_and_normal_and_resolution_packed & 0xFFFFFFu;
}

/// Read material details from textures, without filtering.
/// The input coordinates are in units of texels, not 0-1.
fn get_material_from_texture_unfiltered(texcoord: vec3<i32>, atlas_id: u32) -> Material {    
    // Read texture; using textureLoad because our coordinates are in units of texels
    // and we don't want any filtering or wrapping, so using a sampler gives no benefit.
    if atlas_id == 1u {
        return Material(
            textureLoad(block_g1_reflectance, texcoord, 0),
            textureLoad(block_g1_emission, texcoord, 0).rgb,
        );
    } else if atlas_id == 0u {
        return Material(
            textureLoad(block_g0_reflectance, texcoord, 0),
            vec3<f32>(0.0),
        );
    } else {
        // Error — incorrect atlas ID.
        return Material(
            vec4<f32>(1.0, f32(atlas_id), 0.0, 1.0),
            vec3<f32>(0.0),
        );
    }
}

/// Read material details from textures, with linear filtering.
/// The input coordinates are in units of texels, not 0-1.
fn get_material_from_texture_linear(texcoord_t: vec3<f32>, atlas_id: u32) -> Material {
    if atlas_id == 1 {
        let d = vec3f(textureDimensions(block_g1_reflectance));
        let texcoord_s = texcoord_t / d;
        return Material(
            textureSampleLevel(block_g1_reflectance, block_linear_sampler, texcoord_s, 0),
            textureSampleLevel(block_g1_emission, block_linear_sampler, texcoord_s, 0).rgb,
        );
    } else if atlas_id == 0 {
        let d = vec3f(textureDimensions(block_g0_reflectance));
        return Material(
            textureSampleLevel(block_g0_reflectance, block_linear_sampler, texcoord_t / d, 0),
            vec3<f32>(0.0),
        );
    } else {
        // Error — incorrect atlas ID.
        return Material(
            vec4<f32>(1.0, f32(atlas_id), 0.0, 1.0),
            vec3<f32>(0.0),
        );
    }
}

/// Given 3D texture coordinates in units of whole texels,
/// transform them nonlinearly so that when given to a linear texture sampler,
/// the output acts like a nearest sampler except with antialiased edges between texels.
@diagnostic(off,derivative_uniformity)
// @diagnostic allows us to use `fwidth()` despite branching on the `atlas_id` value
// (which is always uniform but might not be allowed as such).
fn antialias_texel_coordinates(texel_coordinates: vec3<f32>) -> vec3<f32> {
    // Antialiasing technique by Inigo Quilez
    // see https://www.shadertoy.com/view/MllBWf (user comments)
    // via https://jorenjoestar.github.io/post/pixel_art_filtering/
    let which_texel = floor(texel_coordinates + 0.5);
    let scale = fwidth(texel_coordinates);
    return which_texel + clamp((texel_coordinates - which_texel) / scale, vec3f(-0.5), vec3f(0.5));
}

// --- Lighting ------------------------------------------------------------------------------------

/// Given integer cube coordinates, fetch and unpack a light_texture RGB value.
/// The alpha component corresponds to the `LightStatus` enum on the Rust side,
/// but indirectly in a way that is useful for blending:
///
/// * `LightStatus::Uninitialized` = -1
/// * `LightStatus::Opaque` = 0
/// * `LightStatus::NoRays` = -1
/// * `LightStatus::Visible` = 1
/// 
/// This encoding allows use of the 0-1 range for interpolated light's blending
/// excluding opaque blocks, while the -1 value indicates values that should be
/// truly ignored.
fn light_texture_fetch(fragment_position: vec3<f32>) -> vec4<f32> {
    // TODO: Compare the efficiency of passing in the dimensions (or, scale factor) as uniforms.
    let lookup_position =
        (floor(fragment_position) + 0.5) / vec3f(textureDimensions(light_texture, 0));
    let texel: vec4f =
        textureSampleLevel(light_texture, light_nearest_sampler, lookup_position, 0);

    // Decode logarithmic representation.
    // Exception: A texel value of exactly 0 is taken as 0, not the lowest power of 2.
    let not_zero: vec3<bool> = texel.rgb > vec3f(0);
    // These constants must match those in `all_is_cubes::space::light::data`
    // (except for the scaling by 255).
    const log_offset: f32 = 144.0 / 255.0;
    const log_scale_inverse: f32 = 255.0 / 10.0;
    let unpacked_light: vec3<f32> = exp2(
        (texel.rgb - log_offset) * log_scale_inverse
    ) * vec3<f32>(not_zero);

    // See all_is_cubes::space::LightStatus for the value this is interpreting.
    // The enum values are grouped into approximately {0, 128, 255}, so multiplying by 2 and
    // rounding produces -1, 0, and 1 without any conditionals.
    let status: f32 = round(texel.a * 2.0 - 1.0);

    // TODO: Return a struct instead of an unexplained vec4

    // If the light value is non-zero, it is probably meaningful regardless of what the status
    // shows.
    if any(not_zero) {
        return vec4<f32>(unpacked_light, 1.0);
    } else {
        return vec4<f32>(unpacked_light, status);
    }
}

fn valid_light(light: vec4<f32>) -> bool {
    return light.a > 0.5;
}

/// Tweak a light value for ambient occlusion -- and convert the light status 
/// value returned from light_texture_fetch to an interpolation coefficient.
fn ao_fudge(light_value: vec4<f32>) -> vec4<f32> {
    // TODO: Make this a (uniform) graphics option
    let fudge = 0.25;
    let status = light_value.a;
    // Fudge applies only to opaque cubes, not to no-rays cubes.
    // This multiplication provides a branchless calculation:
    // If status is -1 (no-rays or uninitialized), return 0.
    // If status is 0 (opaque), return fudge value.
    // If status is 1 (normal light value), return that.
    return vec4<f32>(light_value.rgb, f32(status > -0.5) * max(status, fudge));
}

/// Compute the interpolated light for the surface from light_texture.
/// This implementation is duplicated in Rust at all-is-cubes/src/raytracer.rs
fn interpolated_space_light(ctx: BlockFragmentContext) -> vec3<f32> {
    // About half the size of the smallest permissible voxel.
    let above_surface_epsilon = 0.5 / 256.0;

    // The position we should start with for texture lookup and interpolation.
    let origin = ctx.world_position;

    let tbn = tbn(ctx.in.atlas_id_and_normal_and_resolution_packed);

    // Find linear interpolation coefficients, on the tangent plane, based on where we are relative
    // to a half-cube-offset grid.
    var mix_1: f32 = modulo(dot(origin, tbn[0]) - 0.5, 1.0);
    var mix_2: f32 = modulo(dot(origin, tbn[1]) - 0.5, 1.0);

    // Ensure that mix <= 0.5, i.e. the 'near' side below is the side we are on.
    var dir_1: vec3<f32> = tbn[0];
    var dir_2: vec3<f32> = tbn[1];
    if mix_1 > 0.5 {
        dir_1 = dir_1 * -1.0;
        mix_1 = 1.0 - mix_1;
    }
    if mix_2 > 0.5 {
        dir_2 = dir_2 * -1.0;
        mix_2 = 1.0 - mix_2;
    }

    switch light_option {
        // LightingOption::Smoothstep
        case 3: {
            mix_1 = smoothstep(0.0, 1.0, mix_1);
            mix_2 = smoothstep(0.0, 1.0, mix_2);
        }

        // LightingOption::Coarse
        case 4: {
            mix_1 = coarsestep(mix_1);
            mix_2 = coarsestep(mix_2);
        }

        // LightingOption::Linear or erroneous
        default: {
            // do nothing
        }
    }

    // Choose texels, again using the half-cube-offset grid (this way we won't have edge artifacts).
    let lin_lo = -0.5;
    let lin_hi = 0.5;
    let sample_offset_near12 = lin_lo * dir_1 + lin_lo * dir_2;
    let sample_offset_near1_far2 = lin_lo * dir_1 + lin_hi * dir_2;
    let sample_offset_near2_far1 = lin_hi * dir_1 + lin_lo * dir_2;
    let sample_offset_far12 = lin_hi * dir_1 + lin_hi * dir_2;

    // Up until now, we have been computing the parameters for interpolation in the tangent plane,
    // parallel to the surface normal. Now, we compute the parameters for interpolation
    // in the axis of the surface normal, and actually fetch the 8 texels involved.

    let cube_center = ctx.in.world_cube + vec3<f32>(0.5);

    // position of the surface where 0.0 is the deepest possible and 1.0 is at the face of the cube
    // TODO: this calculation can be done in the vertex shader
    let height_in_cube = dot(ctx.world_position, tbn[2]) - dot(cube_center, tbn[2]) + 0.5;

    let light_in_cube_in_front = fetch_and_interpolate_light_2d(
        origin + tbn[2] * (1.0 - above_surface_epsilon),
        mix_1, mix_2, sample_offset_near12, sample_offset_near1_far2, sample_offset_near2_far1,
        sample_offset_far12);

    var final_mix = light_in_cube_in_front;
    if height_in_cube > 1.0 - above_surface_epsilon {
        // No 3D interpolation needed
    } else {
        // 3D interpolation needed
        let light_in_same_cube = fetch_and_interpolate_light_2d(
            origin + tbn[2] * above_surface_epsilon,
            mix_1, mix_2, sample_offset_near12, sample_offset_near1_far2, sample_offset_near2_far1,
            sample_offset_far12);
        final_mix = mix(light_in_same_cube, light_in_cube_in_front, height_in_cube);
    }

    // Scale result by sum of valid texels.
    // Because final_mix.a went through the mix, it scales with the proportion of valid texels
    // that were used, so it is always a smooth blend without block edge effects.
    // However, we don't want divide-by-a-small-number effects near the perimeter of valid data,
    // so we cap the divisor.
    return final_mix.rgb / max(0.1, final_mix.a);
}

/// Helper for `interpolated_space_light`. Does texel fetches and 2D-only interpolation.
fn fetch_and_interpolate_light_2d(
    origin: vec3f,
    mix_1: f32,
    mix_2: f32,
    sample_offset_near12: vec3f,
    sample_offset_near1_far2: vec3f,
    sample_offset_near2_far1: vec3f,
    sample_offset_far12: vec3f,
) -> vec4f {
    var near12 = light_texture_fetch(origin + sample_offset_near12);
    var near1far2 = light_texture_fetch(origin + sample_offset_near1_far2);
    var near2far1 = light_texture_fetch(origin + sample_offset_near2_far1);
    var far12 = light_texture_fetch(origin + sample_offset_far12);

    if !valid_light(near1far2) && !valid_light(near2far1) {
        // The far corner is on the other side of a diagonal wall, so should be
        // ignored to prevent light leaks.
        far12 = near12;
    }

    // Apply ambient occlusion.
    near12 = ao_fudge(near12);
    near1far2 = ao_fudge(near1far2);
    near2far1 = ao_fudge(near2far1);
    far12 = ao_fudge(far12);

    // Perform bilinear interpolation.
    return mix(
        mix(near12, near1far2, mix_2),
        mix(near2far1, far12, mix_2),
        mix_1
    );
}

// Compute light intensity applying to the fragment, respecting the camera configuration.
fn lighting(ctx: BlockFragmentContext) -> vec3<f32> {
    switch light_option {
        // LightingOption::None or fallback: no lighting
        default: {
            return vec3<f32>(1.0);
        }
        
        // LightingOption::Flat
        case 1 {
            let origin =
                ctx.in.world_cube
                + unpack_normal(ctx.in.atlas_id_and_normal_and_resolution_packed)
                + vec3<f32>(0.5);
            return light_texture_fetch(origin).rgb;
        }

        // LightingOption::Linear | LightingOption::Smoothstep | LightingOption::Coarse
        case 2, 3, 4 {
            return interpolated_space_light(ctx);
        }
    }
}

// --- Fog computation -----------------------------------------------------------------------------

/// Physically realistic fog, but doesn't ever reach 1 (fully opaque).
fn fog_exponential(distance: f32) -> f32 {
    let fog_density = 1.6;
    return 1.0 - exp(-fog_density * distance);
}

/// Fog that goes all the way from fully transparent to fully opaque.
/// The correction is smaller the denser the fog.
fn fog_exp_fudged(distance: f32) -> f32 {
    return fog_exponential(distance) / fog_exponential(1.0);
}

fn fog_combo(distance: f32) -> f32 {
    // Combination of realistic exponential (constant density) fog,
    // and slower-starting fog so nearby stuff is clearer.
    return mix(fog_exp_fudged(distance), pow(distance, 4.0), camera.fog_mode_blend);
}

/// Returns the opacity (0 to 1) of the fog.
///
/// Note: This function is run in the vertex shader, to reduce the cost of the
/// computation. This is an approximation that works on the assumption that fog
/// is locally close-to-linear on the scale of the largest triangles we draw.
/// This assumption will need to be revisited if we start using triangles larger
/// than a block.
fn compute_fog(world_position: vec3<f32>) -> f32 {
    let distance_from_eye: f32 = length(world_position - camera.view_position);

    // Distance in range 0 (camera position) to 1 (opaque fog position/far clip position).
    let normalized_distance: f32 = distance_from_eye / camera.fog_distance;
    let fog_mix = clamp(fog_combo(normalized_distance), 0.0, 1.0);

    return fog_mix;
}

// --- Debug text rendering ------------------------------------------------------------------------

const dt_font_cell_size: vec2i = vec2i(3, 5);
const dt_font_atlas_stride: vec2i = dt_font_cell_size + 1;
const dt_character_spacing: i32 = 4;
const dt_max_text_length: i32 = 16; // vec4u = 128 bits = 16 bytes

fn get_debug_text_character(in: BlockFragmentInput, index: i32) -> i32 {
    let vec_element: i32 = clamp(index / 4, 0, 4);
    let vec_bitshift: u32 = u32((index % 4) * 8);
    return i32((in.debug_text[vec_element] >> vec_bitshift) & 0xFF);
}

fn pick_text_uv(in: BlockFragmentInput) -> vec2f {
    let tbn = tbn(in.atlas_id_and_normal_and_resolution_packed);
    var text_uv_source: vec2f;
    if in.color_or_texture[3] < -0.5 {
        // We have texture coordinates.
        let scale = (128.0 / unpack_resolution(in.atlas_id_and_normal_and_resolution_packed));
        let local_coord = in.color_or_texture.xyz - floor(unpack_clamp_box(in.clamp_min_max).min);
        // Recover 2D from 3D and flip Y
        text_uv_source = vec2f(
            dot(tbn[0], local_coord),
            -dot(tbn[1], local_coord),
        ) * scale + vec2f(0.0, f32(dt_font_cell_size.y));
    } else {
        // We don’t have texture coordinates, so use screen coordinates.
        text_uv_source = in.clip_position.xy / 4.0 % 128.0;
    }
    return text_uv_source;
}

fn render_debug_text(ctx: BlockFragmentContext) -> vec4f {
    if all(ctx.in.debug_text == vec4u(0)) {
        // String is empty (all NULs)
        return vec4f(0.0);
    }

    let text_uv = pick_text_uv(ctx.in);
    let text_uv_int = vec2i(floor(text_uv));
    if (text_uv_int.y < 0) | (text_uv_int.y >= dt_font_cell_size.y) | (text_uv_int.x >= (dt_max_text_length * dt_character_spacing)) {
        // bounds check of the text
        return vec4f(0.0);
    }

    let string_index = i32(floor(text_uv.x) / f32(dt_character_spacing)); // avoid integer division
    let character_code: i32 = get_debug_text_character(ctx.in, string_index);
    let font_atlas_cell = vec2i(character_code % 16, character_code / 16);
    let position_in_font_atlas = text_uv_int % dt_font_atlas_stride + vec2i(1, 1);
    let font_atlas_uv = font_atlas_cell * dt_font_atlas_stride + position_in_font_atlas;

    let texel = textureLoad(debug_font_texture, font_atlas_uv, 0);
    if character_code == 0 {
        // Nulls denote end-of-string, which should be transparent
        return vec4f(0.0);
    }
    if (texel.r == texel.g) & (texel.g != 0.0) {
        // Foreground
        return texel;
    } else {
        // Background
        return vec4f(0.0, 0.0, 0.0, 1.0);
    }
}

// --- Data unpacking -----------------------------------------------------------------

/// Unpack the value that [`RelTc::pack()`] produces on the Rust side,
/// producing `RelTc` fixed-point values.
fn unpack_3_rel_tc_fix(packed: u32) -> vec3<u32> {
    let shifted = vec3u(packed, packed >> 9, packed >> 18);
    return shifted & vec3u(0x1ff);
}

struct AbsoluteClampBox {
    min: vec3<f32>,
    max: vec3<f32>,
}
fn absolutize_clamp_box(unpacked_tc: vec3<f32>, packed_relative_box: vec2<u32>) -> vec3<u32> {
    let tc_fix = vec3u(unpacked_tc * 2.0);
    let abs_min_fix = tc_fix - unpack_3_rel_tc_fix(packed_relative_box.x) + vec3u(1);
    let abs_max_fix = tc_fix + unpack_3_rel_tc_fix(packed_relative_box.y) - vec3u(1);
    return (abs_min_fix & vec3u(0x0000FFFFu)) | (abs_max_fix << vec3u(16));
}
fn unpack_clamp_box(clamp_min_max: vec3<u32>) -> AbsoluteClampBox {
    let clamp_min_fixpoint = clamp_min_max & vec3<u32>(0x0000FFFFu);
    let clamp_max_fixpoint = (clamp_min_max & vec3<u32>(0xFFFF0000u)) >> vec3<u32>(16u);
    let clamp_min = vec3<f32>(clamp_min_fixpoint) / 2.0;
    let clamp_max = vec3<f32>(clamp_max_fixpoint) / 2.0;
    return AbsoluteClampBox(clamp_min, clamp_max);
}

fn unpack_normal(atlas_id_and_normal_and_resolution_packed: u32) -> vec3<f32> {
    switch ((atlas_id_and_normal_and_resolution_packed >> 24u) & 0xFu) {
        case 1u { return vec3<f32>(-1.0, 0.0, 0.0); }
        case 2u { return vec3<f32>(0.0, -1.0, 0.0); }
        case 3u { return vec3<f32>(0.0, 0.0, -1.0); }
        case 4u { return vec3<f32>(1.0, 0.0, 0.0); }
        case 5u { return vec3<f32>(0.0, 1.0, 0.0); }
        case 6u { return vec3<f32>(0.0, 0.0, 1.0); }
        default: {
            // should be unreachable
            return vec3<f32>(1.0);
        }
    }
}

/// Unpacks the vertex normal, then generates arbitrary tangents (always with positive components,
/// except for the provided normal) forming a "TBN matrix".
fn tbn(atlas_id_and_normal_and_resolution_packed: u32) -> mat3x3<f32> {
    let normal = unpack_normal(atlas_id_and_normal_and_resolution_packed);

    // TODO: Is the always-positive rule actually needed?
    var tangent = vec3<f32>(0.0, 1.0, 0.0);
    var bitangent = vec3<f32>(0.0, 0.0, 1.0);
    if normal.x == 0.0 {
        tangent = vec3<f32>(1.0, 0.0, 0.0);
        bitangent = abs(cross(tangent, normal));
    }
    return mat3x3<f32>(tangent, bitangent, normal);
}

fn unpack_resolution(atlas_id_and_normal_and_resolution_packed: u32) -> f32 {
    return exp2(f32((atlas_id_and_normal_and_resolution_packed >> 28u) & 0xFu));
}

// --- Miscellaneous math --------------------------------------------------------------------------

/// Modulo, not remainder (matches GLSL builtin mod())
fn modulo(a: f32, b: f32) -> f32 {
    return ((a % b) + b) % b;
}

/// Take continuous 0..1 input, divide it into 4 equal buckets, and return the midpoint
/// of the bucket (one of: 0.125, 0.375, 0.625, 0.875)
fn coarsestep(x: f32) -> f32 {
    return (floor(x * 4.0) + 0.5) / 4.0;
}

/// GPU version of `all_is_cubes::raycast::scale_to_integer_step()`.
/// See that function’s documentation for details.
fn scale_to_integer_step(s_in: f32, ds_in: f32) -> f32 {
    var s = s_in;
    var ds = ds_in;
    if fract(s) == 0.0 && ds < 0.0 {
        return 0.0;
    }
    if sign(ds) < 0.0 {
        s = 1.0 - s;
        ds = -ds;
        // Note: This will not act on a negative zero.
        // That must be handled separately.
    }
    s = modulo(s, 1.0);
    // problem is now s + t * ds = 1
    var result = (1.0 - s) / ds;

    // Fix sign error in case of negative zero.
    if s < 0.0 {
        result *= -1.0;
    }

    return result;
}

/// Find the smallest positive `t` such that `s + t * ds` is an integer and `t` is nonzero.
fn scale_to_integer_step_never_zero(s_in: f32, ds_in: f32) -> f32 {
    var s = s_in;
    var ds = ds_in;
    if sign(ds) < 0.0 {
        s = 1.0 - s;
        ds = -ds;
        // Note: This will not act on a negative zero.
        // That must be handled separately.
    }
    s = modulo(s, 1.0);
    // problem is now s + t * ds = 1
    var result = (1.0 - s) / ds;

    // Fix sign error in case of negative zero.
    if s < 0.0 {
        result *= -1.0;
    }

    return result;
}
