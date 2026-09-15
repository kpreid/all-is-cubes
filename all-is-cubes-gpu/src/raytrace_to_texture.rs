//! Runs the software raytracer and writes the results into a texture.

#![expect(clippy::unwrap_used, reason = "TODO")]

use alloc::sync::Arc;
// TODO: if not using threads, don't even use a Mutex as it's entirely wasted
use alloc::boxed::Box;
#[cfg(feature = "auto-threads")]
use alloc::vec::Vec;
#[cfg(feature = "auto-threads")]
use std::sync::Condvar;
use std::sync::Mutex;

use half::f16;
use itertools::Itertools;
#[cfg(feature = "auto-threads")]
use rayon::iter::{IntoParallelIterator as _, ParallelIterator as _};
use web_time::{Duration, Instant};

use all_is_cubes::character::Cursor;
use all_is_cubes::euclid::{Box2D, point2, point3, vec2, vec3};
use all_is_cubes::listen;
use all_is_cubes::math::{self, OpacityCategory, VectorOps as _, range_len};
use all_is_cubes::time;
use all_is_cubes::universe::ReadTicket;
use all_is_cubes::util::{ConciseDebug, Refmt};
use all_is_cubes_render::camera::{
    Camera, ImagePixel, ImageSize, Layers, StandardCameras, Viewport,
};
use all_is_cubes_render::raytracer::{self, RtRenderer};
use all_is_cubes_render::{Flaws, RenderError};

use crate::frame_texture::DrawableTexture;
use crate::glue::size2d_to_extent;
use crate::mip_ping;
use crate::pipelines::Pipelines;
use crate::queries::{Queries, Query};
use crate::shaders::Shaders;
use crate::{Identified, Memo};

// -------------------------------------------------------------------------------------------------

// TODO: this type definition makes more sense in `draw_to_texture.rs` once we are not partly using embedded_graphics
type Point = all_is_cubes::euclid::Point2D<u32, ImagePixel>;

#[derive(Debug)]
pub(crate) struct RaytraceToTexture {
    /// State of the actual raytracer.
    /// Shared with a background thread, if possible.
    worker: WorkerOwner,

    reprojection_uniform_buffer: wgpu::Buffer,
    draw_direct_bind_group:
        Memo<(crate::Id<wgpu::TextureView>, crate::Id<wgpu::TextureView>), wgpu::BindGroup>,
    draw_reprojected_bind_group: Memo<
        (
            crate::Id<mip_ping::Texture<1>>,
            crate::Id<wgpu::TextureView>,
        ),
        wgpu::BindGroup,
    >,

    /// Whether it is allowed for an `update()` to actually change camera and the scene data.
    /// This only has an effect when `update_strategy` is `Consistent`.
    may_start_next_frame: bool,

    /// If `Some` if we should render with reprojection.
    ///
    /// The `Viewport` is that which was used for the previously rendered image,
    /// providing the inputs for the reprojection draw command,
    /// in case that size might be different from the current size.
    should_reproject: Option<Viewport>,

    /// Camera that was used for the frame currently stored in `State::color_render_target`.
    camera_used: Camera,

    /// Used to initialize `gap_fill_texture`.
    /// [`None`] if reprojection is not in use.
    gap_fill_pipelines: Option<Arc<mip_ping::Pipelines>>,

    /// Used to produce an image which has no black gaps between the reprojected points.
    /// [`None`] if reprojection is not in use or the viewport hasn't been set yet.
    gap_fill_texture: Option<Identified<mip_ping::Texture<1>>>,

    /// Textures used as the output of the reprojection stage, before gap filling is applied.
    ///
    /// TODO: Get rid of these and use the first stage of the `gap_fill_texture` as these render
    /// targets instead.
    post_reprojection_color_and_depth_textures:
        Memo<ImageSize, (Identified<wgpu::TextureView>, Identified<wgpu::TextureView>)>,

    #[cfg(feature = "auto-threads")]
    background_thread: Option<std::thread::JoinHandle<()>>,
}

/// Shuts down the background thread, if any, when dropped.
#[derive(Debug)]
struct WorkerOwner(Arc<Worker>);

/// Shared state between the renderer and the background thread, if any.
#[derive(Debug)]
struct Worker {
    mutex: Mutex<Option<State>>,
    /// The condition for this condvar is `dirty_pixels != 0 || state.is_none()`,
    /// meaning that either there is work to do or the background thread should exit.
    #[cfg(feature = "auto-threads")]
    condvar: Condvar,
}

/// State for the possibly-asynchronous tracing job.
#[derive(Debug)]
struct State {
    rtr: RtRenderer<InLayer>,
    update_strategy: UpdateStrategy,
    dirty_pixels: usize,
    rays_per_frame: usize,

    // Textures the CPU side writes to.
    color_render_target: DrawableTexture<[f16; 4]>,
    depth_render_target: DrawableTexture<f32>,
}

/// Schedule with which a [`RaytraceToTexture`] re-traces its pixels.
///
/// Also always knows the rendering (reduced resolution) viewport.
#[derive(Debug)]
enum UpdateStrategy {
    /// Allow frames to be “torn” (allow camera and scene data to change midway through rendering),
    /// to provide lower average latency. The central area of the image will be traced more often.
    Incremental(PixelPicker),

    /// Don't update mid-render; produce wholly consistent frames only.
    /// This does less work than waiting for the same frames to appear in incremental mode,
    /// but has higher latency.
    /// It can also be used with reprojection.
    Consistent {
        render_viewport: Viewport,

        /// Index of the next pixel to render in the batch.
        next: usize,

        /// Whether to reproject old scenes into the latest camera projection.
        /// This results in visual artifacts while moving but allows smooth camera movement
        /// between traced frames.
        want_reprojection: bool,
    },
}

// -------------------------------------------------------------------------------------------------

impl RaytraceToTexture {
    pub fn new(device: &wgpu::Device, shaders: &Shaders, cameras: StandardCameras) -> Self {
        let initial_viewport = Viewport::with_scale(1.0, vec2(1, 1));
        let camera_used = cameras.cameras().world.clone();

        // TODO: allow configuration of incremental and reprojection options.
        let update_strategy = if true {
            UpdateStrategy::Incremental(PixelPicker::new(initial_viewport))
        } else {
            UpdateStrategy::Consistent {
                render_viewport: initial_viewport,
                next: 0,
                want_reprojection: true,
            }
        };

        let gap_fill_pipelines = update_strategy.want_reprojection().then(|| {
            let sampler = device.create_sampler(&wgpu::SamplerDescriptor {
                label: Some("RaytraceToTexture gap_fill sampler"),
                // TODO: evaluate which address mode produces the best appearance
                address_mode_u: wgpu::AddressMode::MirrorRepeat,
                address_mode_v: wgpu::AddressMode::MirrorRepeat,
                address_mode_w: wgpu::AddressMode::MirrorRepeat,
                mag_filter: wgpu::FilterMode::Nearest,
                min_filter: wgpu::FilterMode::Nearest,
                mipmap_filter: wgpu::MipmapFilterMode::Nearest,
                ..Default::default()
            });
            mip_ping::Pipelines::new(
                device,
                "RaytraceToTexture gap_fill".into(),
                [wgpu::TextureFormat::Rgba16Float],
                shaders.resampling.get(),
                "full_image_vertex",
                "gap_fill_downsample",
                "gap_fill_upsample",
                sampler,
            )
        });

        let worker = WorkerOwner(Arc::new(Worker {
            #[cfg(feature = "auto-threads")]
            condvar: Condvar::new(),
            mutex: Mutex::new(Some(State {
                rays_per_frame: 5000
                    * match cameras.graphics_options().lighting_display {
                        all_is_cubes_render::camera::LightingOption::Bounce { .. } => 1,
                        _ => 10,
                    },
                rtr: RtRenderer::new(
                    cameras,
                    Box::new(raytracer_size_policy),
                    listen::constant(Layers {
                        world: Arc::new(InLayer::World),
                        ui: Arc::new(InLayer::Ui),
                    }),
                ),
                dirty_pixels: update_strategy.cycle_length(),
                update_strategy,
                color_render_target: DrawableTexture::new(wgpu::TextureFormat::Rgba16Float),
                // Not using a depth texture format because float depth textures cannot be copied to.
                depth_render_target: DrawableTexture::new(wgpu::TextureFormat::R32Float),
            })),
        }));

        #[cfg(feature = "auto-threads")]
        let background_thread = {
            // This thread will sleep on the condvar when not working, and terminate when
            // the `Option` is cleared as `impl Drop for RaytraceToTexture` does.
            let worker = Arc::clone(&worker.0);
            match std::thread::Builder::new()
                .name("RaytraceToTexture".into())
                .spawn(move || background_tracing_task(worker))
            {
                Ok(handle) => Some(handle),
                Err(e) => {
                    log::error!(
                        "RaytraceToTexture failed to create background tracing thread: {e}. \
                            Tracing will proceed synchronously."
                    );
                    None
                }
            }
        };

        Self {
            draw_direct_bind_group: Memo::new(),
            draw_reprojected_bind_group: Memo::new(),
            reprojection_uniform_buffer: device.create_buffer(&wgpu::BufferDescriptor {
                label: Some("RaytraceToTexture::reprojection_uniform_buffer"),
                size: size_of::<ReprojectionUniforms>().try_into().unwrap(),
                usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::UNIFORM,
                mapped_at_creation: false,
            }),
            worker,
            may_start_next_frame: true,
            should_reproject: None,
            camera_used,
            gap_fill_pipelines,
            gap_fill_texture: None,
            post_reprojection_color_and_depth_textures: Memo::new(),

            #[cfg(feature = "auto-threads")]
            background_thread,
        }
    }

    /// Copy [`Space`] data from the camera spaces, and camera state from the [`StandardCameras`].
    pub fn update(
        &mut self,
        read_tickets: Layers<ReadTicket<'_>>,
        time_offset: time::RenderOffset,
        cursor: Option<&Cursor>,
    ) -> Result<(), RenderError> {
        let state_option = &mut *self.worker.0.mutex.lock().expect("worker not poisoned");
        let worker_state: &mut State = Option::as_mut(state_option).expect("worker not cleared");
        if worker_state.update_strategy.incremental() || self.may_start_next_frame {
            self.may_start_next_frame = false;
            self.worker.update_inputs(worker_state, read_tickets, time_offset, cursor)?;
        }
        Ok(())
    }

    /// Trace a frame's worth of rays (which may be less than the scene) and update the texture
    /// so that we are ready to [`Self::draw()`] into a render pass.
    pub fn prepare_frame(
        &mut self,
        device: &wgpu::Device,
        queue: &wgpu::Queue,
        pipelines: &Pipelines,
        camera: &Camera,
        queries: Option<&Queries>,
    ) {
        // First, do steps we can do without taking the `State` lock.

        let render_viewport = raytracer_size_policy(camera.viewport());

        let (post_reprojection_color, post_reprojection_depth) = self
            .post_reprojection_color_and_depth_textures
            .get_or_insert(render_viewport.framebuffer_size, || {
                let color_texture = device
                    .create_texture(&wgpu::TextureDescriptor {
                        label: Some("post_reprojection_color"),
                        size: size2d_to_extent(render_viewport.framebuffer_size),
                        mip_level_count: 1,
                        sample_count: 1,
                        dimension: wgpu::TextureDimension::D2,
                        texture_binding_view_dimension: Some(wgpu::TextureViewDimension::D2),
                        format: wgpu::TextureFormat::Rgba16Float,
                        usage: wgpu::TextureUsages::RENDER_ATTACHMENT
                            | wgpu::TextureUsages::TEXTURE_BINDING,
                        view_formats: &[],
                    })
                    .create_view(&Default::default());
                let depth_texture = device
                    .create_texture(&wgpu::TextureDescriptor {
                        label: Some("post_reprojection_depth"),
                        size: size2d_to_extent(render_viewport.framebuffer_size),
                        mip_level_count: 1,
                        sample_count: 1,
                        dimension: wgpu::TextureDimension::D2,
                        texture_binding_view_dimension: Some(wgpu::TextureViewDimension::D2),
                        format: wgpu::TextureFormat::Depth32Float,
                        usage: wgpu::TextureUsages::RENDER_ATTACHMENT
                            | wgpu::TextureUsages::TEXTURE_BINDING,
                        view_formats: &[],
                    })
                    .create_view(&Default::default());
                (
                    Identified::new(color_texture),
                    Identified::new(depth_texture),
                )
            });

        // Take the lock.
        let start_time = Instant::now();
        let state_option = &mut *self.worker.0.mutex.lock().expect("worker not poisoned");
        let state: &mut State = Option::as_mut(state_option).expect("worker not cleared");
        let got_lock_time = Instant::now();
        log::trace!(
            "waiting for raytracer lock lock for {}",
            got_lock_time.saturating_duration_since(start_time).refmt(&ConciseDebug)
        );

        // Resize textures if needed.
        if state.update_strategy.render_viewport() != render_viewport {
            state.color_render_target.resize(
                device,
                Some("RaytraceToTexture::color_render_target"),
                render_viewport.framebuffer_size,
            );
            state.depth_render_target.resize(
                device,
                Some("RaytraceToTexture::depth_render_target"),
                render_viewport.framebuffer_size,
            );
            state.update_strategy.resize(render_viewport);

            if state.update_strategy.want_reprojection() {
                self.gap_fill_texture = Some(Identified::new(mip_ping::Texture::new(
                    device,
                    self.gap_fill_pipelines.as_deref().unwrap(),
                    size2d_to_extent(render_viewport.framebuffer_size),
                    [&**post_reprojection_color],
                    12,
                    1,
                    Query::BeginGapFill,
                    Query::EndGapFill,
                )));
            }

            self.worker.dirty(state);
        }

        // Update bind group if needed
        let color_view: &Identified<wgpu::TextureView> = state.color_render_target.view().unwrap();
        let depth_view: &Identified<wgpu::TextureView> = state.depth_render_target.view().unwrap();
        let draw_direct_bind_group = self.draw_direct_bind_group.get_or_insert(
            (color_view.global_id(), depth_view.global_id()),
            || {
                device.create_bind_group(&wgpu::BindGroupDescriptor {
                    label: Some("rt to scene copy"),
                    layout: &pipelines.rt_frame_copy_layout,
                    entries: &[
                        wgpu::BindGroupEntry {
                            binding: 0,
                            resource: wgpu::BindingResource::TextureView(color_view),
                        },
                        wgpu::BindGroupEntry {
                            binding: 1,
                            resource: wgpu::BindingResource::TextureView(depth_view),
                        },
                        wgpu::BindGroupEntry {
                            binding: 2,
                            resource: wgpu::BindingResource::Sampler(&pipelines.linear_sampler),
                        },
                        wgpu::BindGroupEntry {
                            binding: 3,
                            resource: self.reprojection_uniform_buffer.as_entire_binding(),
                        },
                    ],
                })
            },
        );

        // not used here but needs to be initialized
        if let Some(gap_fill_texture) = self.gap_fill_texture.as_ref() {
            self.draw_reprojected_bind_group.get_or_insert(
                (
                    gap_fill_texture.global_id(),
                    post_reprojection_depth.global_id(),
                ),
                || {
                    device.create_bind_group(&wgpu::BindGroupDescriptor {
                        label: Some("rt to scene copy"),
                        layout: &pipelines.rt_frame_copy_layout,
                        entries: &[
                            wgpu::BindGroupEntry {
                                binding: 0,
                                resource: wgpu::BindingResource::TextureView(
                                    &gap_fill_texture.output_texture_views[0],
                                ),
                            },
                            wgpu::BindGroupEntry {
                                binding: 1,
                                resource: wgpu::BindingResource::TextureView(
                                    post_reprojection_depth,
                                ),
                            },
                            wgpu::BindGroupEntry {
                                binding: 2,
                                resource: wgpu::BindingResource::Sampler(&pipelines.linear_sampler),
                            },
                            wgpu::BindGroupEntry {
                                binding: 3,
                                resource: self.reprojection_uniform_buffer.as_entire_binding(),
                            },
                        ],
                    })
                },
            );
        }

        // If we don’t currently have a background tracing thread (either because it is not enabled
        // or because it died), do some tracing right now while we have the lock held.
        cfg_select! {
            feature = "auto-threads" => {
                let is_background =
                    self.background_thread.as_ref().is_some_and(|h| !h.is_finished());
            }
            _ => {
                let is_background = false;
            }
        };
        if !is_background {
            let _ = state.do_some_tracing();
        }

        // Copy to GPU texture if we are in incremental mode or the frame is finished.
        if state.update_strategy.incremental() || state.dirty_pixels == 0 {
            state.color_render_target.upload(queue);
            state.depth_render_target.upload(queue);
            self.camera_used = state.rtr.cameras().cameras().world.clone();
            self.may_start_next_frame = true;
        }

        // If needed, compute reprojection matrix from the traced image's view to the current view.
        self.should_reproject = None;
        if state.update_strategy.want_reprojection()
            // TODO: Compare transforms with some epsilon rather than exact equality.
            && self.camera_used.view_transform() != camera.view_transform()
        {
            // Prepare reprojection matrix.
            // Note that our reprojection is “forward” rather than “backward”: rather than
            // reprojecting the current frame back to the image position in a previous frame,
            // we are reprojecting positions in the most recently traced frame to the latest
            // camera which hasn’t got any tracing done yet.
            // Therefore, this matrix is inverted from what it might be otherwise.

            let reprojection_matrix = self
                .camera_used
                .view_matrix()
                .then(&self.camera_used.projection_matrix())
                .inverse()
                .unwrap()
                .then(&camera.view_matrix())
                .then(&camera.projection_matrix());

            queue.write_buffer(
                &self.reprojection_uniform_buffer,
                0,
                bytemuck::bytes_of(&ReprojectionUniforms {
                    reprojection_matrix: super::camera::convert_matrix(reprojection_matrix),
                    inverse_projection: super::camera::convert_matrix(
                        camera
                            .projection_matrix()
                            .inverse()
                            .unwrap_or(all_is_cubes::euclid::Transform3D::identity()),
                    ),
                    output_pixel_scale: camera
                        .viewport()
                        .framebuffer_size
                        .to_f32()
                        .to_vector()
                        .component_div(render_viewport.framebuffer_size.to_f32().to_vector())
                        .to_array()
                        .into(),
                    _padding: Default::default(),
                }),
            );
            // TODO: with gap_fill this field may be obsolete
            self.should_reproject = Some(render_viewport);

            // TODO: accept external encoder
            let mut encoder =
                device.create_command_encoder(&wgpu::CommandEncoderDescriptor::default());

            // Perform reprojecting draw
            //
            // Note that our reprojection is “forward” rather than “backward”: rather than
            // reprojecting the current frame back to the image position in a previous frame,
            // we are reprojecting positions in the most recently traced frame to the latest
            // camera which hasn’t got any tracing done yet.
            // Therefore, we are not simply computing texture coordinates, but drawing a new point
            // (triangle) for every single old pixel.
            //
            // TODO: Improve performance and quality by drawing single points instead of
            // triangles, then figuring out some way to have gap filling reject distant pixels
            // in favor of nearby ones.
            {
                let mut render_pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                    label: Some("rt reprojection"),
                    color_attachments: &[Some(wgpu::RenderPassColorAttachment {
                        view: post_reprojection_color,
                        ops: wgpu::Operations {
                            load: wgpu::LoadOp::Clear(REPROJECTION_CLEAR_COLOR),
                            store: wgpu::StoreOp::Store,
                        },
                        depth_slice: None,
                        resolve_target: None,
                    })],
                    depth_stencil_attachment: Some(wgpu::RenderPassDepthStencilAttachment {
                        view: post_reprojection_depth,
                        depth_ops: Some(wgpu::Operations {
                            load: wgpu::LoadOp::Clear(1.0),
                            store: wgpu::StoreOp::Store,
                        }),
                        stencil_ops: None,
                    }),
                    timestamp_writes: queries.map(|queries| wgpu::RenderPassTimestampWrites {
                        query_set: &queries.query_set,
                        beginning_of_pass_write_index: Some(
                            Query::BeginReprojectRenderPass.index(),
                        ),
                        end_of_pass_write_index: Some(Query::EndReprojectRenderPass.index()),
                    }),
                    occlusion_query_set: None,
                    multiview_mask: None,
                });
                render_pass.set_bind_group(0, &*draw_direct_bind_group, &[]);
                let vertex_count = render_viewport
                    .framebuffer_size
                    .width
                    .saturating_mul(render_viewport.framebuffer_size.height)
                    .saturating_mul(3);
                render_pass.set_pipeline(&pipelines.rt_reproject_pipeline);
                render_pass.draw((0..vertex_count).into(), (0..1).into());
            }

            // Run gap-filling operation on output of draw
            self.gap_fill_texture.as_ref().unwrap().run(&mut encoder, queries);

            queue.submit([encoder.finish()]);
        }
    }

    /// Draw a copy of the raytraced scene (as of the last [`Self::prepare_frame()`]).
    ///
    /// The commands encoded on `prior_encoder` must be executed _before_ `render_pass`.
    pub(crate) fn draw(
        &self,
        pipelines: &Pipelines,
        render_pass: &mut wgpu::RenderPass<'_>,
    ) -> Flaws {
        let Some(rt_bind_group) = (if self.should_reproject.is_some() {
            self.draw_reprojected_bind_group.get()
        } else {
            self.draw_direct_bind_group.get()
        }) else {
            // This shouldn't happen, but if it does, don't panic.
            return Flaws::OTHER;
        };

        render_pass.set_bind_group(0, rt_bind_group, &[]);

        // Draw a straightforward upscaling with no reprojection.
        // TODO: If we previously reprojected, grab the gap-fill output
        render_pass.set_pipeline(&pipelines.rt_frame_copy_pipeline);
        render_pass.draw((0..3).into(), (0..1).into());

        Flaws::empty()
    }

    pub(crate) fn is_reprojecting(&self) -> bool {
        self.should_reproject.is_some()
    }
}

impl Drop for WorkerOwner {
    fn drop(&mut self) {
        if let Ok(mut guard) = self.0.mutex.lock() {
            *guard = None;
        }
        #[cfg(feature = "auto-threads")]
        self.0.condvar.notify_all();
    }
}

impl WorkerOwner {
    fn dirty(&self, locked_state: &mut State) {
        locked_state.dirty_pixels = locked_state.update_strategy.cycle_length();
        #[cfg(feature = "auto-threads")]
        self.0.condvar.notify_one();
    }

    fn update_inputs(
        &self,
        locked_state: &mut State,
        read_tickets: Layers<ReadTicket<'_>>,
        time_offset: time::RenderOffset,
        cursor: Option<&Cursor>,
    ) -> Result<(), RenderError> {
        if locked_state.rtr.update(read_tickets, time_offset, cursor)? {
            self.dirty(locked_state);
        }
        Ok(())
    }
}

impl State {
    /// Returns whether any work remains to do.
    fn do_some_tracing(&mut self) -> bool {
        #![expect(clippy::duration_suboptimal_units, reason = "using consistent units")]

        type Trace = (Point, [f16; 4], f32);

        if self.dirty_pixels == 0 {
            // We've traced the entire frame buffer area, and no changes have occurred,
            // so we have no need to trace again.
            return false;
        }

        let render_viewport = self.update_strategy.render_viewport();
        let scene = self.rtr.scene::<Split>();
        let camera = &scene.cameras().world;
        let exposure_world = camera.exposure().into_inner();
        let exposure_ui = scene.cameras().ui.exposure().into_inner();

        // Compute the transformation which maps ray distance back to world-space distance.
        //
        // Note that this depends on the ray lengths that `RtScene`, and thus
        // `Camera::project_ndc_into_world()`, use.
        //
        let depth_scale = -(camera.view_distance() - camera.near_plane_distance());
        let depth_bias = -camera.near_plane_distance();
        let depth_transform = camera
            .projection_matrix()
            .pre_translate(vec3(0., 0., depth_bias))
            .pre_scale(0., 0., depth_scale);

        let start_time = Instant::now();

        // Function to trace one ray, independent of strategy.
        let trace_one = |point: Point| -> Trace {
            let x = math::u32size(point.x);
            let y = math::u32size(point.y);
            let (
                Split {
                    color: color_buf,
                    depth: depth_buf,
                    layer,
                },
                _info,
            ) = scene.trace_patch(Box2D {
                min: point2(
                    render_viewport.normalize_fb_x_edge(x),
                    render_viewport.normalize_fb_y_edge(y),
                ),
                max: point2(
                    render_viewport.normalize_fb_x_edge(x + 1),
                    render_viewport.normalize_fb_y_edge(y + 1),
                ),
            });

            // Note: these are *not* postprocessed colors, because we let the GPU do that.
            // But exposure is not part of postprocessing.
            let color: [f16; 4] = {
                let [r, g, b, a]: [f32; 4] = color_buf.into_premultiplied_rgba();
                // TODO: this is wrong in case of ui transparency, and we should actually
                // be tracing world and ui separately to combine them properly.
                let exposure = match layer {
                    Some(InLayer::Ui) => exposure_ui,
                    Some(InLayer::World) => exposure_world,
                    None => 1.0,
                };
                [
                    f16::from_f32(r * exposure),
                    f16::from_f32(g * exposure),
                    f16::from_f32(b * exposure),
                    f16::from_f32(a),
                ]
            };

            let linear_depth = depth_buf.depth().clamp(0.0, 1.0);
            // Note that this assumes that depth doesn't interact with position in the image.
            // If it did, we'd need to compute the NDC X and Y and pass them in here.
            let projected_depth_homogeneous =
                depth_transform.transform_point3d_homogeneous(point3(0., 0., linear_depth));
            let projected_depth = projected_depth_homogeneous.z / projected_depth_homogeneous.w;

            // Encode which layer — hence, which camera — this pixel belongs to using the
            // sign bit of the depth value.
            let layer_factor = f32::from(layer.unwrap_or(InLayer::Ui) as i8);

            (point, color, projected_depth as f32 * layer_factor)
        };

        // Function to write the trace results to storage.
        let color_target = self.color_render_target.draw_target();
        let depth_target = self.depth_render_target.draw_target();
        let mut store_one = |(point, color, depth): Trace| {
            color_target.set_pixel(point, color);
            depth_target.set_pixel(point, depth);
        };

        match self.update_strategy {
            UpdateStrategy::Incremental(ref mut pixel_picker) => {
                cfg_select! {
                    feature = "auto-threads" => {
                        let this_frame_pixels: Vec<Point> =
                            pixel_picker.take(self.rays_per_frame).collect();
                        // Note: I tried making these steps execute in parallel using a channel
                        // instead of a `Vec`, and it was slower.
                        let traces: Vec<Trace> =
                            this_frame_pixels.into_par_iter().map(trace_one).collect();
                        for trace in traces {
                            store_one(trace);
                        }
                    }
                    _ => {
                        for pixel in pixel_picker.take(self.rays_per_frame) {
                            store_one(trace_one(pixel));
                        }
                    }
                }
            }
            UpdateStrategy::Consistent { ref mut next, .. } => {
                let pixel_iter = (0..self.rays_per_frame)
                    .into_iter()
                    .map(|i| point_from_pixel_index(render_viewport, i + *next));
                cfg_select! {
                    feature = "auto-threads" => {
                        let this_frame_pixels: Vec<Point> =
                            pixel_iter.take(self.rays_per_frame).collect();
                        let traces: Vec<Trace> =
                            this_frame_pixels.into_par_iter().map(trace_one).collect();
                        for trace in traces {
                            store_one(trace);
                        }
                    }
                    _ => {
                        for pixel in pixel_iter {
                            store_one(trace_one(pixel));
                        }
                    }
                }

                *next += self.rays_per_frame;
            }
        }

        // Every strategy updates exactly this many pixels.
        self.dirty_pixels = self.dirty_pixels.saturating_sub(self.rays_per_frame);

        let tracing_duration = Instant::now().duration_since(start_time);

        if tracing_duration > Duration::from_micros(30_000) {
            // Greatly exceeding budget; drop quickly
            self.rays_per_frame = self.rays_per_frame.saturating_div(2);
        } else if tracing_duration > Duration::from_micros(2_000) {
            // Somewhat over budget
            self.rays_per_frame = (self.rays_per_frame.saturating_sub(100)).max(100);
        } else if tracing_duration < Duration::from_micros(1_500) {
            // Under budget; increase, but not above the whole frame
            self.rays_per_frame =
                (self.rays_per_frame + 500).min(self.update_strategy.cycle_length());
        }
        // std::eprintln!(
        //     "{:10} {:10}",
        //     tracing_duration.as_micros(),
        //     self.rays_per_frame
        // );

        self.dirty_pixels != 0
    }
}

const REPROJECTION_CLEAR_COLOR: wgpu::Color = wgpu::Color {
    // We clear the reprojection output texture to this special value with a negative
    // alpha component, and the gap filler looks for it to find gaps to fill.
    r: 0.0,
    g: 0.0,
    b: 0.0,
    a: -1.0,
};

// -------------------------------------------------------------------------------------------------

#[cfg(feature = "auto-threads")]
/// Runs raytracing, periodically releasing the lock to allow updating input and retrieving output.
#[expect(
    clippy::needless_pass_by_value,
    reason = "let thread function own its state"
)]
fn background_tracing_task(worker: Arc<Worker>) {
    let Ok(mut guard) = worker.mutex.lock() else {
        return;
    };
    while let Some(state) = Option::as_mut(&mut *guard) {
        let still_work_to_do = state.do_some_tracing();

        let lock_result = if still_work_to_do {
            // Release the lock temporarily for the renderer to access it.
            drop(guard);
            std::thread::yield_now();
            worker.mutex.lock()
        } else {
            // Release the lock and wait until there is new work to do.
            worker.condvar.wait(guard)
        };

        match lock_result {
            Ok(new_guard) => guard = new_guard,
            Err(_) => return,
        }
    }
}

// -------------------------------------------------------------------------------------------------

impl UpdateStrategy {
    fn render_viewport(&self) -> Viewport {
        match *self {
            UpdateStrategy::Incremental(ref pixel_picker) => pixel_picker.viewport,
            UpdateStrategy::Consistent {
                render_viewport, ..
            } => render_viewport,
        }
    }

    /// After at least this many pixels have been traced according to this strategy,
    /// the entire image has been covered.
    fn cycle_length(&self) -> usize {
        match self {
            UpdateStrategy::Incremental(picker) => picker.cycle_length,
            UpdateStrategy::Consistent {
                render_viewport, ..
            } => render_viewport.pixel_count().unwrap_or(usize::MAX),
        }
    }

    fn incremental(&self) -> bool {
        match self {
            UpdateStrategy::Incremental(_) => true,
            UpdateStrategy::Consistent { .. } => false,
        }
    }

    fn resize(&mut self, new_render_viewport: Viewport) {
        match self {
            UpdateStrategy::Incremental(pixel_picker) => {
                pixel_picker.resize(new_render_viewport);
            }
            UpdateStrategy::Consistent {
                render_viewport, ..
            } => {
                *render_viewport = new_render_viewport;
            }
        }
    }

    fn want_reprojection(&self) -> bool {
        match *self {
            UpdateStrategy::Incremental(_) => false,
            UpdateStrategy::Consistent {
                want_reprojection, ..
            } => want_reprojection,
        }
    }
}

// -------------------------------------------------------------------------------------------------

/// Sorts pixels into an update order that produces more quickly useful results for interactive
/// viewing than a linear top-to-bottom sweep would.
#[derive(Clone, Debug)]
struct PixelPicker {
    viewport: Viewport,

    /// Iterator that generates indices into `sorted_pixels` to tell us what to render next.
    iter: itertools::Interleave<
        core::iter::Cycle<core::range::RangeIter<usize>>,
        core::iter::Cycle<core::range::RangeIter<usize>>,
    >,

    /// Ordering of pixels such that earlier pixels are higher priorities
    /// (currently, this means closer to the center).
    sorted_pixels: Box<[usize]>,

    /// After at least this many pixels have been picked, the entire image has been covered.
    cycle_length: usize,
}

impl PixelPicker {
    fn new(viewport: Viewport) -> Self {
        let pixel_count = viewport.pixel_count().unwrap();
        let width = math::u32size(viewport.framebuffer_size.width);
        // Subtracting 0.5 here means that when we use this later,
        // it'll give us pixel-center coordinates
        let image_center = viewport.framebuffer_size.to_vector().to_f64() / 2.0 - vec2(0.5, 0.5);

        // Precompute an ordering of the pixels based on distance from center with some dithering.
        let mut sorted_pixels: Box<[usize]> = (0..pixel_count).into_iter().collect();
        sorted_pixels.sort_by_key(|index| {
            let image_point = vec2(index % width, index / width);
            let from_center_point = image_point.to_f64() - image_center;
            let blend = ((image_point.x ^ image_point.y).rem_euclid(4) * 2) as f64;
            //let square_radius = from_center_point.length();
            let square_radius = from_center_point.x.abs().max(from_center_point.y.abs());
            (square_radius + blend) as i64
        });

        // We prioritize tracing these pixels, tracing them more often than the rest.
        // One could call this a form of fixed foveated rendering, to be fancy about it.
        let central_pixel_count: usize = 60000.min(pixel_count / 4);

        let inner_range = 0..central_pixel_count;
        let outer_range = central_pixel_count..pixel_count;

        // There are two cyclic iterators interleaved, so the overall cycle length is
        // twice the longest individual cycle length.
        let cycle_length = range_len(inner_range).max(range_len(outer_range)) * 2;

        PixelPicker {
            iter: ((inner_range).into_iter().cycle()).interleave(outer_range.into_iter().cycle()),
            viewport,
            sorted_pixels,
            cycle_length,
        }
    }

    fn resize(&mut self, viewport: Viewport) {
        if self.viewport != viewport {
            *self = Self::new(viewport);
        }
    }
}

impl Iterator for PixelPicker {
    type Item = Point;

    fn next(&mut self) -> Option<Self::Item> {
        let linear_index = self.iter.next().unwrap();
        let index = self.sorted_pixels[linear_index];
        Some(point_from_pixel_index(self.viewport, index))
    }
}

/// Convert an index in the viewport to a pixel position. If out of range, wraps around.
#[inline(always)]
fn point_from_pixel_index(viewport: Viewport, index: usize) -> Point {
    let size = viewport.framebuffer_size.map(math::u32size);
    Point::new(
        index.rem_euclid(size.width) as u32,
        index.div_euclid(size.width).rem_euclid(size.height) as u32,
    )
}

// -------------------------------------------------------------------------------------------------

/// Accumulator that distinguishes world pixels from UI pixels (insofar as this is possible).
#[derive(Clone, Copy, Default)]
struct Split {
    color: raytracer::ColorBuf,
    depth: raytracer::DepthBuf,
    // Which layer the depth value came from.
    layer: Option<InLayer>,
}

#[derive(Clone, Copy, Debug)]
enum InLayer {
    World = 1,
    Ui = -1,
}

// TODO: It should be possible to avoid this — in particular, to pass data from custom options
// to the accumulator without duplicating it to all block data.
impl raytracer::RtBlockData for InLayer {
    type Options = Self;
    fn from_block(
        options: raytracer::RtOptionsRef<'_, Self::Options>,
        _: &all_is_cubes::space::SpaceBlockData,
    ) -> Self {
        *options.custom_options
    }
    fn exception(
        _: raytracer::Exception,
        options: raytracer::RtOptionsRef<'_, Self::Options>,
    ) -> Self {
        *options.custom_options
    }
}

impl raytracer::Accumulate for Split {
    type BlockData = InLayer;

    fn opaque(&self) -> bool {
        self.color.opaque()
    }

    fn add(&mut self, hit: raytracer::Hit<'_, Self::BlockData>) {
        self.color.add(hit.map_block_data(|_| &()));
        self.depth.add(hit.map_block_data(|_| &()));
        if self.color.opacity_category() != OpacityCategory::Invisible {
            self.layer = self.layer.or(Some(*hit.block));
        }
    }

    fn mean<const N: usize>(items: [Self; N]) -> Self {
        Self {
            color: <_>::mean(items.map(|s| s.color)),
            depth: <_>::mean(items.map(|s| s.depth)),
            layer: items.into_iter().find_map(|s| s.layer),
        }
    }
}

// -------------------------------------------------------------------------------------------------

use crate::shaders::rt_copy::ReprojectionUniforms;

// -------------------------------------------------------------------------------------------------

fn raytracer_size_policy(mut viewport: Viewport) -> Viewport {
    // use 2x2 nominal pixels
    viewport.framebuffer_size =
        viewport.nominal_size.map(|c| (c.into_inner() / 2.0).round() as u32).cast_unit();
    viewport
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(feature = "auto-threads")]
    #[test]
    fn background_thread_terminates_when_dropped() {
        use all_is_cubes::universe::Universe;
        use all_is_cubes_render::camera::GraphicsOptions;

        let (device, _) = wgpu::Device::noop(&wgpu::DeviceDescriptor::default());
        let shaders = Shaders::new(&device);
        let cameras = StandardCameras::from_constant_for_test(
            GraphicsOptions::default(),
            Viewport::ARBITRARY,
            &Universe::new(),
        );
        let mut rtt = RaytraceToTexture::new(&device, &shaders, cameras);
        let thread_handle =
            rtt.background_thread.take().expect("background thread should be present");

        drop(rtt);
        // This should not block.
        let () = thread_handle.join().unwrap();
    }

    // TODO: Test PixelPicker since it is independent of the GPU
}
