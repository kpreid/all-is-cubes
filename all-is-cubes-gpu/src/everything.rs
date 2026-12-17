use alloc::sync::Arc;
use alloc::vec;
use alloc::vec::Vec;
use core::fmt;
use core::mem;

use all_is_cubes::character::Cursor;
use all_is_cubes::content::palette;
use all_is_cubes::euclid::{Size2D, Vector2D};
use all_is_cubes::listen;
use all_is_cubes::math::{PositiveSign, Rgba};
use all_is_cubes::time;
use all_is_cubes::universe::ReadTicket;
use all_is_cubes::util::Executor;
use all_is_cubes_render::camera::{Layers, RenderMethod, StandardCameras, Viewport};
use all_is_cubes_render::{Flaws, RenderError};

#[cfg(feature = "rerun")]
use all_is_cubes::rerun_glue as rg;

use crate::block_texture::AtlasAllocator;
use crate::common::{
    DrawInfo, FrameBudget, SpaceDrawInfo, SpaceUpdateInfo, UpdateInfo, gather_debug_lines,
    wireframe_vertices,
};
use crate::frame_texture::{self, FbtFeatures};
use crate::glue::{BeltWritingParts, ResizingBuffer, buffer_size_of, to_wgpu_color};
use crate::pipelines::{PipelineConfig, Pipelines};
use crate::postprocess;
use crate::queries::{Queries, Query};
use crate::raytrace_to_texture::RaytraceToTexture;
use crate::shaders::Shaders;
use crate::vertex::WgpuLinesVertex;
use crate::{DrawableTexture, FramebufferTextures, SpaceRenderer};

#[cfg(feature = "rerun")]
use crate::{RerunFilter, rerun_image};

// -------------------------------------------------------------------------------------------------

pub(super) type InfoTextTexture = DrawableTexture<u8>;

type BackdropUniforms = [f32; 4];

/// All the state, both CPU and GPU-side, that is needed for drawing a complete
/// scene and UI, but not the surface it's drawn on.
///
/// This may be used in tests or headless rendering.
pub(super) struct EverythingRenderer {
    executor: Arc<dyn Executor>,

    device: wgpu::Device,

    staging_belt: wgpu::util::StagingBelt,

    pub(crate) cameras: StandardCameras,

    /// Maximum color channel value to be present in the resulting images.
    ///
    /// The minimum of this value and [`GraphicsOptions::maximum_intensity`] is used.
    maximum_intensity_source: listen::DynSource<PositiveSign<f32>>,

    /// Surface configuration maintained to match the viewport.
    config: wgpu::SurfaceConfiguration,

    fb: FramebufferTextures,

    /// Shaders compiled for this Device
    shaders: Shaders,

    /// Pipelines and layouts for rendering Space content
    pipelines: Pipelines,

    space_renderers: Layers<SpaceRenderer>,

    /// Raytracer for raytracing mode. If not in use, is not updated.
    rt: RaytraceToTexture,

    /// Cursor and debug lines are written to this buffer.
    lines_buffer: ResizingBuffer,
    /// Number of vertices currently in `lines_buffer`.
    lines_vertex_count: u32,

    // TODO: Consider consolidating all our “camera”-ish buffers into a single buffer (will need some refactoring)
    backdrop_uniform_buffer: wgpu::Buffer,
    backdrop_bind_group: wgpu::BindGroup,

    postprocess: postprocess::PostprocessResources,

    /// Time spent on the most recent [`Self::add_info_text_and_postprocess()`].
    previous_postprocess_time: time::Duration,

    /// Fetches GPU-side performance information, if supported.
    queries: Option<Queries>,

    /// Debug overlay text is uploaded via this texture
    info_text_texture: InfoTextTexture,
    info_text_sampler: wgpu::Sampler,
    info_text_coordinate_scale: Vector2D<f32, ()>,

    /// If active, then we read the scene out of `self.fb` and include it in the rerun log.
    #[cfg(feature = "rerun")]
    rerun_image: rerun_image::RerunImageExport,
}

impl fmt::Debug for EverythingRenderer {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // not at all clear how much is useful to print...
        let Self {
            executor,
            device,
            staging_belt,
            cameras,
            maximum_intensity_source: _,
            config,
            fb: _,
            shaders: _,
            pipelines: _,
            space_renderers,
            rt: _,
            lines_buffer: _,
            lines_vertex_count,
            backdrop_uniform_buffer: _,
            backdrop_bind_group: _,
            postprocess: _,
            previous_postprocess_time,
            queries,
            info_text_texture: _,
            info_text_sampler: _,
            info_text_coordinate_scale,
            #[cfg(feature = "rerun")]
                rerun_image: _,
        } = self;
        f.debug_struct("EverythingRenderer")
            .field("executor", &executor)
            .field("device", &device)
            .field("staging_belt", &staging_belt)
            .field("cameras", &cameras)
            .field("config", &config)
            .field("space_renderers", &space_renderers)
            .field("lines_vertex_count", &lines_vertex_count)
            .field("previous_postprocess_time", &previous_postprocess_time)
            .field("queries", &queries)
            .field("info_text_coordinate_scale", &info_text_coordinate_scale)
            .finish_non_exhaustive()
    }
}

impl EverythingRenderer {
    /// A device descriptor suitable for the expectations of [`EverythingRenderer`].
    pub fn device_descriptor(
        label: &str,
        available_limits: wgpu::Limits,
        available_features: wgpu::Features,
    ) -> wgpu::DeviceDescriptor<'_> {
        wgpu::DeviceDescriptor {
            label: Some(label),
            required_features: available_features
                & const {
                    // features we will use if they are present
                    wgpu::Features::TIMESTAMP_QUERY
                        .union(wgpu::Features::TIMESTAMP_QUERY_INSIDE_ENCODERS)
                        .union(wgpu::Features::TIMESTAMP_QUERY_INSIDE_PASSES)
                },
            required_limits: wgpu::Limits {
                max_inter_stage_shader_variables: 13, // number used by blocks-and-lines shader
                ..wgpu::Limits::downlevel_webgl2_defaults().using_resolution(available_limits)
            },
            default_queue: wgpu::QueueDescriptor { label: Some(label) },
            memory_hints: wgpu::MemoryHints::default(), // TODO: consider setting
            trace: wgpu::Trace::Off,
            experimental_features: wgpu::ExperimentalFeatures::default(),
        }
    }

    pub fn new(
        executor: Arc<dyn Executor>,
        device: wgpu::Device,
        queue: &wgpu::Queue,
        cameras: StandardCameras,
        (surface_format, color_space): (wgpu::TextureFormat, wgpu::SurfaceColorSpace),
        maximum_intensity_source: listen::DynSource<PositiveSign<f32>>,
        adapter: &wgpu::Adapter,
    ) -> Self {
        let viewport = cameras.viewport();

        let shaders = Shaders::new(&device);

        let config = wgpu::SurfaceConfiguration {
            usage: wgpu::TextureUsages::RENDER_ATTACHMENT,
            format: surface_format,
            color_space,
            view_formats: vec![surface_view_format(surface_format)],
            // wgpu operations will fail if the size is zero; set a minimum of 1 so we can
            // successfully initialize and get a working renderer later.
            width: viewport.framebuffer_size.width.max(1),
            height: viewport.framebuffer_size.height.max(1),
            present_mode: wgpu::PresentMode::Fifo,
            desired_maximum_frame_latency: 2,
            alpha_mode: wgpu::CompositeAlphaMode::Auto,
        };

        let fb = FramebufferTextures::new(
            &device,
            &shaders,
            frame_texture::FbtConfig::new(
                &config,
                FbtFeatures::new(adapter),
                cameras.graphics_options(),
                false,
            ),
        );

        let pipelines = Pipelines::new(
            &device,
            queue,
            &shaders,
            &fb,
            PipelineConfig::from_graphics_options(cameras.cameras().world.options()),
        );
        let block_texture = AtlasAllocator::new("EverythingRenderer", &device);

        let backdrop_uniform_buffer = device.create_buffer(&wgpu::BufferDescriptor {
            label: Some("EverythingRenderer::backdrop_uniform_buffer"),
            size: const { buffer_size_of::<BackdropUniforms>().get() },
            usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST,
            mapped_at_creation: false,
        });
        let backdrop_bind_group = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: None,
            layout: &pipelines.backdrop_bind_group_layout,
            entries: &[wgpu::BindGroupEntry {
                binding: 0,
                resource: backdrop_uniform_buffer.as_entire_binding(),
            }],
        });

        log::debug!("device features {:?}", device.features());

        let mut new_self = EverythingRenderer {
            staging_belt: wgpu::util::StagingBelt::new(
                device.clone(),
                // Empirically chosen belt chunk size based on tests with
                // UniverseTemplate::DemoCity.
                //
                // StagingBelt docs say that the chunk size should be
                // "1-4 times less than the total amount of data uploaded per submission"
                // but it also needs to be bigger than any *single* write operation, or
                // the belt will allocate buffers exactly that big, and more buffers in
                // total (due to fragmentation effects, I assume).
                16 * 1024 * 1024,
            ),

            fb,

            space_renderers: Layers {
                world: SpaceRenderer::new(
                    "world".into(),
                    &device,
                    &pipelines,
                    block_texture.clone(),
                    true,
                ),
                ui: SpaceRenderer::new("ui".into(), &device, &pipelines, block_texture, true),
            },
            rt: RaytraceToTexture::new(&device, &shaders, cameras.clone_unupdated()),

            lines_buffer: ResizingBuffer::default(),
            lines_vertex_count: 0,

            backdrop_uniform_buffer,
            backdrop_bind_group,

            postprocess: postprocess::PostprocessResources::new(&device),
            previous_postprocess_time: time::Duration::ZERO,

            queries: device.features().contains(wgpu::Features::TIMESTAMP_QUERY).then(|| {
                log::debug!("TIMESTAMP_QUERY available");
                Queries::new(&device, queue.get_timestamp_period())
            }),

            info_text_texture: DrawableTexture::new(wgpu::TextureFormat::R8Uint),
            info_text_sampler: device.create_sampler(&wgpu::SamplerDescriptor {
                label: Some("EverythingRenderer::info_text_sampler"),
                address_mode_u: wgpu::AddressMode::ClampToEdge,
                address_mode_v: wgpu::AddressMode::ClampToEdge,
                address_mode_w: wgpu::AddressMode::ClampToEdge,
                mag_filter: wgpu::FilterMode::Nearest,
                min_filter: wgpu::FilterMode::Nearest,
                mipmap_filter: wgpu::MipmapFilterMode::Nearest,
                ..Default::default()
            }),
            info_text_coordinate_scale: Vector2D::zero(),

            #[cfg(feature = "rerun")]
            rerun_image: rerun_image::RerunImageExport::new(device.clone()),

            executor,
            device,
            config,
            cameras,
            maximum_intensity_source,
            shaders,
            pipelines,
        };

        // Ensure that we *always* have a postprocess pipeline and info text texture ready,
        // rather than needing to deal with absence.
        new_self.update_postprocess_pipeline();
        new_self.update_info_text_size(viewport);

        new_self
    }

    fn update_info_text_size(&mut self, viewport: Viewport) {
        let (texture_size, scale) =
            crate::text::character_texture_size(viewport, &self.pipelines.info_text_font_metrics);
        self.info_text_texture
            .resize(&self.device, Some("info_text_texture"), texture_size);
        self.info_text_coordinate_scale = scale;
    }

    /// Read current scene content, compute meshes, and send updated resources
    /// to the GPU to prepare for actually drawing it.
    ///
    /// # Errors
    ///
    /// Returns an error if `read_tickets` is not valid for reading the state referenced by the
    /// previously provided [`StandardCameras`].
    ///
    /// Future versions may also return errors on reaching resource limits.
    pub fn update(
        &mut self,
        read_tickets: Layers<ReadTicket<'_>>,
        queue: &wgpu::Queue,
        cursor_result: Option<&Cursor>,
        frame_budget: &FrameBudget,
        time_offset: time::RenderOffset,
    ) -> Result<UpdateInfo, RenderError> {
        let start_frame_time = time::Instant::now();

        // This updates camera matrices and graphics options which we are going to consult
        // or copy to the GPU.
        self.cameras.update(read_tickets, time_offset);

        // Recompile shaders if needed.
        // Note this must happen before the viewport update
        // because the viewport update currently includes bloom pipeline building.
        self.shaders.update(&self.device);

        // Update viewport-sized resources from viewport.
        {
            let viewport = self.cameras.viewport();
            let size = viewport.framebuffer_size;
            let previous_size = Size2D::new(self.config.width, self.config.height);
            // wgpu insists on nonzero values, so if we get a zero, ignore it
            if size != previous_size && size.width != 0 && size.height != 0 {
                self.config.width = size.width;
                self.config.height = size.height;
                self.update_info_text_size(viewport);
            }

            cfg_select! {
                feature = "rerun" => {
                    let enable_copy_out = self.rerun_image.is_enabled();
                }
                _ => {
                    let enable_copy_out = false;
                }
            }
            // Might need updates based on size or options, so ask it to check unconditionally.
            // Note: this must happen before `self.pipelines` is updated!
            self.fb.rebuild_if_changed(
                &self.device,
                &self.shaders,
                frame_texture::FbtConfig::new(
                    &self.config,
                    self.fb.config().features,
                    self.cameras.graphics_options(),
                    enable_copy_out,
                ),
            );
        }

        // Recompile pipelines if needed.
        self.update_postprocess_pipeline();
        self.pipelines.rebuild_if_changed(
            &self.device,
            queue,
            &self.shaders,
            &self.fb,
            PipelineConfig::from_graphics_options(self.cameras.graphics_options()),
        );

        // Identify spaces to be rendered
        let ws = self.cameras.world_space().get();
        let spaces_to_render = Layers {
            world: ws.as_ref(),
            ui: self.cameras.ui_space(),
        };

        // Ensure SpaceRenderers are pointing at those spaces
        // TODO: we should be able to express this as something like "Layers::zip()"
        self.space_renderers
            .world
            .set_space(&self.executor, read_tickets.world, spaces_to_render.world)
            .map_err(RenderError::Read)?;
        self.space_renderers
            .ui
            .set_space(&self.executor, read_tickets.ui, spaces_to_render.ui)
            .map_err(RenderError::Read)?;

        let mut belt_encoder =
            self.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
                label: Some("EverythingRenderer::update() staging belt encoder"),
            });

        let mut bwp = BeltWritingParts {
            device: &self.device,
            belt: &mut self.staging_belt,
            encoder: &mut belt_encoder,
        };

        let update_prep_to_space_update_time = time::Instant::now();

        let world_deadline =
            time::Deadline::At(update_prep_to_space_update_time + frame_budget.update_meshes.world);
        let ui_deadline = world_deadline + frame_budget.update_meshes.ui;

        let space_infos: Layers<SpaceUpdateInfo> = if should_raytrace(&self.cameras) {
            self.rt.update(read_tickets, time_offset, cursor_result)?;
            // TODO: convey update info instead of zeroes
            Layers::default()
        } else {
            Layers {
                world: self.space_renderers.world.update(
                    world_deadline,
                    read_tickets.world,
                    &self.device,
                    queue,
                    &self.pipelines,
                    &self.cameras.cameras().world,
                    bwp.reborrow(),
                )?,
                ui: self.space_renderers.ui.update(
                    ui_deadline,
                    read_tickets.ui,
                    &self.device,
                    queue,
                    &self.pipelines,
                    &self.cameras.cameras().ui,
                    bwp.reborrow(),
                )?,
            }
        };

        let space_update_to_lines_time = time::Instant::now();

        // Prepare cursor and debug lines.
        {
            let mut v: Vec<[WgpuLinesVertex; 2]> = Vec::new();

            if let Some(cursor) = cursor_result {
                // Draw cursor only if it's in the world space, because
                // (1) we don't want cursor boxes on the UI, and
                // (2) the lines are drawn in the world camera's transform
                if Some(cursor.space()) == spaces_to_render.world {
                    wireframe_vertices::<WgpuLinesVertex, _, _>(
                        &mut v,
                        palette::CURSOR_OUTLINE,
                        cursor,
                    );
                }
            }

            gather_debug_lines(
                read_tickets.world,
                self.cameras
                    .character()
                    .map(|c| c.read(read_tickets.world))
                    .transpose()
                    .map_err(RenderError::Read)?
                    .as_ref(),
                spaces_to_render
                    .world
                    .map(|s| s.read(read_tickets.world))
                    .transpose()
                    .map_err(RenderError::Read)?
                    .as_ref(),
                self.cameras.graphics_options(),
                &mut v,
                cursor_result,
            );

            // Chunk debug -- not currently part of gather_debug_lines
            self.space_renderers.world.debug_lines(&self.cameras.cameras().world, &mut v);

            v.extend(self.space_renderers.world.particle_lines());

            self.lines_buffer.write_with_resizing(
                bwp.reborrow(),
                &|| "EverythingRenderer::lines_buffer".into(),
                wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST,
                [bytemuck::must_cast_slice::<[WgpuLinesVertex; 2], u8>(&v)],
            );
            self.lines_vertex_count = v.len() as u32 * 2;
        };

        let lines_to_submit_time = time::Instant::now();

        // Store backdrop buffer.
        bwp.write_buffer(
            &self.backdrop_uniform_buffer,
            0,
            const { buffer_size_of::<BackdropUniforms>() },
        )
        .copy_from_slice(&{
            let color: Rgba = if should_raytrace(&self.cameras) {
                // If we are raytracing, both world and UI currently get drawn in the world pass,
                // and the raytracer adds the backdrop, so we shouldn’t add another one on top.
                Rgba::TRANSPARENT
            } else {
                self.cameras.ui_view_state().backdrop
            };
            let premultiplied_rgb = color.to_rgb() * color.alpha();
            let final_rgba: BackdropUniforms = [
                premultiplied_rgb.red().into_inner(),
                premultiplied_rgb.green().into_inner(),
                premultiplied_rgb.blue().into_inner(),
                color.alpha().into_inner(),
            ];
            bytemuck::must_cast::<BackdropUniforms, [u8; 16]>(final_rgba)
        });

        // Do raytracing
        if should_raytrace(&self.cameras) {
            self.rt.prepare_frame(
                &self.device,
                queue,
                &self.pipelines,
                &self.cameras.cameras().world,
                self.queries.as_ref(),
            );
        }

        // TODO: measure time of these
        self.staging_belt.finish();
        queue.submit(std::iter::once(belt_encoder.finish()));

        let finish_update_time = time::Instant::now();
        Ok(UpdateInfo {
            flaws: self.fb.flaws() | space_infos.world.flaws() | space_infos.ui.flaws(),
            total_time: finish_update_time.saturating_duration_since(start_frame_time),
            prep_time: update_prep_to_space_update_time.saturating_duration_since(start_frame_time),
            lines_time: lines_to_submit_time.saturating_duration_since(space_update_to_lines_time),
            submit_time: Some(finish_update_time.saturating_duration_since(lines_to_submit_time)),
            spaces: space_infos,
        })
    }

    fn update_postprocess_pipeline(&mut self) {
        // TODO: do this updating in a cleaner fashion than external mutation?
        self.postprocess.render_pipeline.get_or_insert(
            self.shaders.postprocess.get().global_id(),
            || {
                postprocess::create_postprocess_pipeline(
                    &self.device,
                    &self.shaders,
                    &self.postprocess.bind_group_layout,
                    self.config.format,
                )
            },
        );
    }

    /// Render the current scene content to the linear scene texture,
    /// in linear color values without tone mapping.
    pub(crate) fn draw_frame_linear(&mut self, queue: &wgpu::Queue) -> DrawInfo {
        let start_draw_time = time::Instant::now();

        // We need multiple encoders to avoid borrow conflicts between render pass and StagingBelt.
        let mut pass_encoder =
            self.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
                label: Some("EverythingRenderer::draw_frame_linear().pass_encoder"),
            });
        let mut belt_encoder =
            self.device.create_command_encoder(&wgpu::CommandEncoderDescriptor {
                label: Some("EverythingRenderer::draw_frame_linear().belt_encoder"),
            });

        let mut bwp = BeltWritingParts {
            device: &self.device,
            belt: &mut self.staging_belt,
            encoder: &mut belt_encoder,
        };

        let clear_op = if self.cameras.cameras().world.options().debug_pixel_cost {
            wgpu::LoadOp::Clear(wgpu::Color::BLACK)
        } else if self.space_renderers.world.space().is_none() {
            // There will be no skybox, so use the NO_WORLD color.
            // TODO: Refactor so that we can draw the skybox anyway, and have
            // a fancy error-display one.
            wgpu::LoadOp::Clear(to_wgpu_color(palette::NO_WORLD_TO_SHOW))
        } else {
            // The skybox will cover everything, so don't actually need to clear, but more
            // importantly, we don't want to depend on the previous contents, and clearing
            // to black is the best way to do that.
            // This color should never be actually visible.
            wgpu::LoadOp::Clear(wgpu::Color::BLACK)
        };

        let mut world_render_pass = pass_encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("EverythingRenderer world_render_pass"),
            color_attachments: &[Some(self.fb.color_attachment_for_scene(clear_op))],
            depth_stencil_attachment: Some(self.fb.depth_attachment_for_scene(
                wgpu::Operations {
                    load: wgpu::LoadOp::Clear(1.0),
                    // All 3D scene content
                    store: wgpu::StoreOp::Discard,
                },
                false,
            )),
            timestamp_writes: self.queries.as_ref().map(|queries| {
                wgpu::RenderPassTimestampWrites {
                    query_set: &queries.query_set,
                    beginning_of_pass_write_index: Some(Query::BeginWorldRenderPass.index()),
                    end_of_pass_write_index: Some(Query::EndWorldRenderPass.index()),
                }
            }),
            ..Default::default()
        });

        let (world_draw_info, is_raytracing): (SpaceDrawInfo, bool) =
            if should_raytrace(&self.cameras) {
                // Update camera buffer since space_renderers.world.draw() won't be doing that,
                // but the lines pass wants to have it available.
                let world_camera = &self.cameras.cameras().world;
                self.space_renderers.world.write_camera_only(bwp.reborrow(), world_camera);

                // Draw the raytracing results
                let flaws = self.rt.draw(&self.pipelines, &mut world_render_pass);
                // TODO: actually produce info from raytracing
                let info = SpaceDrawInfo {
                    flaws,
                    ..Default::default()
                };
                (info, true)
            } else {
                // Not raytracing, so render the meshes
                let info = self.space_renderers.world.draw(
                    bwp.reborrow(),
                    &mut world_render_pass,
                    &self.pipelines,
                    &self.cameras.cameras().world,
                    /* draw_sky: */ true,
                );

                (info, false)
            };
        let world_to_lines_time = time::Instant::now();

        // Draw debug lines
        if self.lines_vertex_count > 0 {
            world_render_pass.set_pipeline(&self.pipelines.lines_render_pipeline);
            world_render_pass.set_bind_group(
                0,
                self.space_renderers.world.camera_bind_group(),
                &[],
            );
            world_render_pass.set_vertex_buffer(
                0,
                self.lines_buffer.get().expect("missing lines buffer!").slice(..),
            );
            world_render_pass.draw(0..self.lines_vertex_count, 0..1);
        }

        // New render pass so we clear the depth buffer for the UI.
        drop(world_render_pass);
        let mut ui_render_pass = pass_encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
            label: Some("EverythingRenderer ui_render_pass"),
            color_attachments: &[Some(self.fb.color_attachment_for_scene(wgpu::LoadOp::Load))],
            depth_stencil_attachment: Some(self.fb.depth_attachment_for_scene(
                wgpu::Operations {
                    // UI is not clipped by world geometry, so clear the depth buffer.
                    load: wgpu::LoadOp::Clear(1.0),
                    // After rendering the UI, we are done with the depth buffer.
                    store: wgpu::StoreOp::Discard,
                },
                true,
            )),
            timestamp_writes: self.queries.as_ref().map(|queries| {
                wgpu::RenderPassTimestampWrites {
                    query_set: &queries.query_set,
                    beginning_of_pass_write_index: Some(Query::BeginUiRenderPass.index()),
                    end_of_pass_write_index: Some(Query::EndUiRenderPass.index()),
                }
            }),
            ..Default::default()
        });

        // Draw backdrop.
        ui_render_pass.set_pipeline(&self.pipelines.backdrop_render_pipeline);
        ui_render_pass.set_bind_group(0, Some(&self.backdrop_bind_group), &[]);
        ui_render_pass.draw(0..3, 0..1); // fullscreen triangle

        let lines_to_ui_time = time::Instant::now();
        let ui_draw_info = if !is_raytracing {
            self.space_renderers.ui.draw(
                bwp.reborrow(),
                &mut ui_render_pass,
                &self.pipelines,
                &self.cameras.cameras().ui,
                /* draw_sky: */ false,
            )
        } else {
            SpaceDrawInfo::default()
        };
        drop(ui_render_pass);
        let ui_to_postprocess_time = time::Instant::now();

        // Write the postprocess camera data.
        bwp.write_buffer(
            &self.postprocess.camera_buffer,
            0,
            const { buffer_size_of::<postprocess::PostprocessUniforms>() },
        )
        .copy_from_slice(bytemuck::bytes_of(
            &postprocess::PostprocessUniforms::from_options(
                self.cameras.graphics_options(),
                self.cameras.viewport(),
                self.maximum_intensity_source.get(),
                self.fb.config().output_color_space,
                self.info_text_coordinate_scale,
                &self.pipelines.info_text_font_metrics,
            ),
        ));

        // If we're copying the scene image to Rerun, then start that copy now.
        #[cfg(feature = "rerun")]
        if self.rerun_image.is_enabled() {
            self.rerun_image.start_frame_copy(
                queue,
                &self.cameras.cameras().world,
                &self.pipelines,
                &self.fb,
            );
        }

        let bloom_present = if !self.cameras.graphics_options().bloom_intensity.is_zero()
            && let Some(bloom) = &self.fb.bloom
        {
            bloom.run(&mut pass_encoder, self.queries.as_ref());
            true
        } else {
            false
        };

        // let postprocess_to_submit_time = Instant::now();

        let gpu_times = if let Some(queries) = &mut self.queries {
            queries.resolve_and_fetch(&self.device, &mut pass_encoder);
            queries.latest(crate::queries::TimestampInterpretation {
                bloom_present,
                reprojecting: self.rt.is_reprojecting(),
            })
        } else {
            None
        };

        // TODO(efficiency): allow this submit to happen externally and be combined with others
        // (postprocessing, in particular).
        self.staging_belt.finish();
        queue.submit([belt_encoder.finish(), pass_encoder.finish()]);
        self.staging_belt.recall();

        let end_time = time::Instant::now();
        DrawInfo {
            times: Layers {
                world: world_to_lines_time.saturating_duration_since(start_draw_time),
                ui: ui_to_postprocess_time.saturating_duration_since(lines_to_ui_time),
            },
            space_info: Layers {
                world: world_draw_info,
                ui: ui_draw_info,
            },
            // TODO: count bloom (call it postprocess) time separately from submit
            submit_time: Some(end_time.saturating_duration_since(ui_to_postprocess_time)),
            previous_postprocess_time: mem::take(&mut self.previous_postprocess_time),
            gpu_times,
        }
    }

    #[must_use]
    pub(crate) fn add_info_text_and_postprocess(
        &mut self,
        queue: &wgpu::Queue,
        output: &wgpu::TextureView,
        mut text: &str,
    ) -> (wgpu::CommandBuffer, Flaws) {
        let start_time = time::Instant::now();

        // Apply info text option
        if !self.cameras.cameras().world.options().debug_info_text {
            text = "";
        }

        let info_text_texture = &mut self.info_text_texture;
        // Update info text texture if there is text to draw or if there *was* text that we need to clear.
        if !text.is_empty() || info_text_texture.is_nonzero() {
            crate::text::render_text_to_character_texture(text, info_text_texture);
            info_text_texture.upload(queue);
        }

        let (postprocess_cmd, flaws) = self.postprocess.run(
            &self.device,
            &mut self.fb,
            &self.info_text_texture,
            &self.info_text_sampler,
            &self.pipelines.info_text_font,
            self.queries.as_ref(),
            output,
        );

        #[cfg(feature = "rerun")]
        self.rerun_image.finish_frame();

        // We can't incorporate the current time into rendering *this* frame’s info text,
        // so save it for reporting 1 frame later.
        self.previous_postprocess_time = start_time.elapsed();

        (postprocess_cmd, flaws)
    }

    /// Returns the [`SurfaceConfiguration`] for a surface this is to render to.
    pub(crate) fn config(&self) -> &wgpu::SurfaceConfiguration {
        &self.config
    }

    /// Activate logging performance information to a Rerun stream.
    #[cfg(feature = "rerun")]
    #[expect(
        clippy::needless_pass_by_value,
        reason = "avoiding extra clone more trouble than it's worth"
    )]
    pub fn log_to_rerun(&mut self, destination: rg::RootDestination, filter: RerunFilter) {
        let RerunFilter {
            performance,
            image,
            textures,
        } = filter;
        if performance {
            self.space_renderers.world.log_perf_to_rerun(
                destination.get(rg::Stem::RenderPerf).into_child(&rg::entity_path!["world"]),
            );
            self.space_renderers.ui.log_perf_to_rerun(
                destination.get(rg::Stem::RenderPerf).into_child(&rg::entity_path!["ui"]),
            );
        }
        if image {
            self.rerun_image.log_to_rerun(destination.get(rg::Stem::WorldImage));
        }
        if textures {
            self.space_renderers
                .world
                .log_texture_allocator_to_rerun(destination.get(rg::Stem::Textures));
        }
    }
}

// -------------------------------------------------------------------------------------------------

fn should_raytrace(cameras: &StandardCameras) -> bool {
    match cameras.graphics_options().render_method {
        RenderMethod::Preferred => false,
        RenderMethod::Mesh => false,
        RenderMethod::Reference => true,
        _ => false,
    }
}

/// Bottleneck where we transform the surface texture format,
/// so we can be reminded of all the places it needs to match.
#[inline]
pub(crate) fn surface_view_format(surface_format: wgpu::TextureFormat) -> wgpu::TextureFormat {
    surface_format.add_srgb_suffix()
}
