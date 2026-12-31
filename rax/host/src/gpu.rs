//! The card's side: rax/lens-host.mjs `LensScene3D.present`, with wgpu.
//! Two passes, as there: the world drawn flat and wide into a picture (once
//! whole at half sharpness, once its middle at all of it: the fovea), each
//! with the mask beside it (screens, nearness); then one triangle over the
//! screen that looks each pixel up through the lens. The two shaders are the
//! production WGSL (src/shaders/*.wgsl, written by tools/extract-shaders.mjs).
//! Not here: the resident shapes' own pipeline (every shape comes through the
//! page's stream instead, which draws the same picture), the shadow solids
//! and their stencil, the HUD and its strokes, textures (one empty layer).
use std::num::NonZeroU64;

const WORLD: &str = include_str!("shaders/world.wgsl");
const LENS: &str = include_str!("shaders/lens.wgsl");
const COLOR: wgpu::TextureFormat = wgpu::TextureFormat::Rgba8Unorm;
const DEPTH: wgpu::TextureFormat = wgpu::TextureFormat::Depth24Plus;
/// The sizes of the shaders' `Lens` and `Layer` structs (lens-host.mjs makes the lens's buffer 464 bytes). wgpu refuses a
/// buffer smaller than the struct when the pipeline is made, so a struct that has grown in lens-host.mjs is caught at start.
const LENS_BYTES: u64 = 464;
const LAYER_BYTES: u64 = 192;

struct Layer {
    view: wgpu::TextureView,
    mask_view: wgpu::TextureView,
    depth_view: wgpu::TextureView,
    uniform: wgpu::Buffer,
    bind: wgpu::BindGroup,
    pub size: (u32, u32),
}

/// What the lens is told each frame (lens-host.mjs `present`'s `lens`, the parts a film sets).
pub struct Look {
    pub sx: f32,
    pub sy: f32,
    pub wide: f32,
    pub lens: f32,
    pub time: f32,
    pub clear: [f32; 3],
    /// 1 / focus distance, or 0.
    pub focus: f32,
    pub dof: f32,
    pub bokeh: f32,
    /// How far under the water the eye is, 0 to 1 (dive.mjs `immersion`).
    pub water: f32,
    /// The dive room's water seen from over it (view.mjs `poolEye`, `poolR`, `poolU`, `poolF`, `poolBounds`), or none.
    pub pool: Option<[[f32; 4]; 5]>,
}

pub struct Options {
    pub width: u32,
    pub height: u32,
    /// The share of the wide picture drawn sharp (view.mjs FOVEA, 0.5); 0 for none.
    pub fovea: f32,
    /// Supersampling each way (lens-host.mjs `aa`, 1 in production).
    pub aa: u32,
    /// Canvas pixels to a grid pixel (view.mjs worldFine: 2 on a display of two or more device pixels, else 1).
    pub fine: u32,
    pub glaze: f32,
    pub grain: f32,
    pub chroma: f32,
    pub mist: f32,
}

pub struct Card {
    device: wgpu::Device,
    queue: wgpu::Queue,
    pub adapter: String,
    opt: Options,
    world_pipe: wgpu::RenderPipeline,
    lens_pipe: wgpu::RenderPipeline,
    layers: Vec<Layer>,
    lens_uniform: wgpu::Buffer,
    lens_bind: wgpu::BindGroup,
    output: wgpu::Texture,
    output_view: wgpu::TextureView,
    readback: wgpu::Buffer,
    padded_row: u32,
    vertices: wgpu::Buffer,
    uvs: wgpu::Buffer,
    capacity: usize, // triangles the two buffers hold
}

fn texture(device: &wgpu::Device, w: u32, h: u32, format: wgpu::TextureFormat, usage: wgpu::TextureUsages) -> wgpu::Texture {
    device.create_texture(&wgpu::TextureDescriptor {
        label: None,
        size: wgpu::Extent3d { width: w, height: h, depth_or_array_layers: 1 },
        mip_level_count: 1,
        sample_count: 1,
        dimension: wgpu::TextureDimension::D2,
        format,
        usage,
        view_formats: &[],
    })
}

fn uniform(device: &wgpu::Device, size: u64) -> wgpu::Buffer {
    device.create_buffer(&wgpu::BufferDescriptor { label: None, size, usage: wgpu::BufferUsages::UNIFORM | wgpu::BufferUsages::COPY_DST, mapped_at_creation: false })
}

impl Card {
    pub fn new(opt: Options) -> Result<Card, String> {
        let instance = wgpu::Instance::new(&wgpu::InstanceDescriptor { backends: wgpu::Backends::PRIMARY, ..Default::default() });
        // (A box with no GPU has only a software adapter (Mesa's lavapipe): that is what is wanted there, so nothing is refused.)
        let adapter = pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions { power_preference: wgpu::PowerPreference::HighPerformance, force_fallback_adapter: false, compatible_surface: None }))
            .or_else(|| pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions { power_preference: wgpu::PowerPreference::None, force_fallback_adapter: true, compatible_surface: None })))
            .ok_or("no graphics adapter (on Linux with no GPU, install Mesa's lavapipe: mesa-vulkan-drivers)")?;
        let info = adapter.get_info();
        let name = format!("{} ({:?}, {:?})", info.name, info.backend, info.device_type);
        let (device, queue) = pollster::block_on(adapter.request_device(
            &wgpu::DeviceDescriptor { label: Some("raxhost"), required_features: wgpu::Features::empty(), required_limits: wgpu::Limits::default(), memory_hints: wgpu::MemoryHints::Performance },
            None,
        ))
        .map_err(|e| format!("no device: {e}"))?;
        let world_module = device.create_shader_module(wgpu::ShaderModuleDescriptor { label: Some("world"), source: wgpu::ShaderSource::Wgsl(WORLD.into()) });
        let lens_module = device.create_shader_module(wgpu::ShaderModuleDescriptor { label: Some("lens"), source: wgpu::ShaderSource::Wgsl(LENS.into()) });
        let primitive = wgpu::PrimitiveState { topology: wgpu::PrimitiveTopology::TriangleList, cull_mode: None, ..Default::default() };
        let blend = wgpu::BlendState {
            color: wgpu::BlendComponent { src_factor: wgpu::BlendFactor::SrcAlpha, dst_factor: wgpu::BlendFactor::OneMinusSrcAlpha, operation: wgpu::BlendOperation::Add },
            alpha: wgpu::BlendComponent { src_factor: wgpu::BlendFactor::One, dst_factor: wgpu::BlendFactor::OneMinusSrcAlpha, operation: wgpu::BlendOperation::Add },
        };
        let world_pipe = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("world"),
            layout: None,
            vertex: wgpu::VertexState {
                module: &world_module,
                entry_point: Some("vertex"),
                compilation_options: Default::default(),
                buffers: &[
                    wgpu::VertexBufferLayout { array_stride: 24, step_mode: wgpu::VertexStepMode::Vertex, attributes: &wgpu::vertex_attr_array![0 => Float32x3, 1 => Float32x3] },
                    wgpu::VertexBufferLayout { array_stride: 16, step_mode: wgpu::VertexStepMode::Vertex, attributes: &wgpu::vertex_attr_array![2 => Float32x4] },
                ],
            },
            primitive,
            depth_stencil: Some(wgpu::DepthStencilState { format: DEPTH, depth_write_enabled: true, depth_compare: wgpu::CompareFunction::LessEqual, stencil: Default::default(), bias: Default::default() }),
            multisample: Default::default(),
            fragment: Some(wgpu::FragmentState {
                module: &world_module,
                entry_point: Some("fragment"),
                compilation_options: Default::default(),
                targets: &[Some(wgpu::ColorTargetState { format: COLOR, blend: Some(blend), write_mask: wgpu::ColorWrites::ALL }), Some(wgpu::ColorTargetState { format: COLOR, blend: None, write_mask: wgpu::ColorWrites::ALL })],
            }),
            multiview: None,
            cache: None,
        });
        let lens_pipe = device.create_render_pipeline(&wgpu::RenderPipelineDescriptor {
            label: Some("lens"),
            layout: None,
            vertex: wgpu::VertexState { module: &lens_module, entry_point: Some("vertex"), compilation_options: Default::default(), buffers: &[] },
            primitive,
            depth_stencil: None,
            multisample: Default::default(),
            fragment: Some(wgpu::FragmentState { module: &lens_module, entry_point: Some("fragment"), compilation_options: Default::default(), targets: &[Some(wgpu::ColorTargetState { format: COLOR, blend: None, write_mask: wgpu::ColorWrites::ALL })] }),
            multiview: None,
            cache: None,
        });
        // The samplers, as lens-host.mjs makes them.
        let pixel = device.create_sampler(&wgpu::SamplerDescriptor { mag_filter: wgpu::FilterMode::Nearest, min_filter: wgpu::FilterMode::Linear, ..Default::default() });
        let nearest = device.create_sampler(&wgpu::SamplerDescriptor { mag_filter: wgpu::FilterMode::Nearest, min_filter: wgpu::FilterMode::Nearest, ..Default::default() });
        let smooth = device.create_sampler(&wgpu::SamplerDescriptor { mag_filter: wgpu::FilterMode::Linear, min_filter: wgpu::FilterMode::Linear, ..Default::default() });
        // No textures come with a recording: one empty layer stands for the 64, and for the mirror and the two pigments.
        let sampled = wgpu::TextureUsages::TEXTURE_BINDING;
        let pictures = texture(&device, 1, 1, COLOR, sampled).create_view(&wgpu::TextureViewDescriptor { dimension: Some(wgpu::TextureViewDimension::D2Array), ..Default::default() });
        let blank = texture(&device, 1, 1, COLOR, sampled).create_view(&Default::default());
        let scales = uniform(&device, 64 * 16);
        let deck_rows = uniform(&device, 36 * 16);
        // The pictures: lens-host.mjs `room`. With a fovea the whole at half sharpness and the middle at all of it; with none, the whole at all of it and a middle of one pixel, unused.
        let (w, h, aa) = (opt.width as f32, opt.height as f32, opt.aa.max(1) as f32);
        let sizes: [(u32, u32); 2] = if opt.fovea > 0.0 {
            [((w * aa * 0.5).round().max(1.0) as u32, (h * aa * 0.5).round().max(1.0) as u32), ((w * aa * opt.fovea).round().max(1.0) as u32, (h * aa * opt.fovea).round().max(1.0) as u32)]
        } else {
            [((w * aa).round() as u32, (h * aa).round() as u32), (1, 1)]
        };
        let target = wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::TEXTURE_BINDING;
        let world_layout = world_pipe.get_bind_group_layout(0);
        let layers: Vec<Layer> = sizes
            .iter()
            .map(|&(lw, lh)| {
                let view = texture(&device, lw, lh, COLOR, target).create_view(&Default::default());
                let mask_view = texture(&device, lw, lh, COLOR, target).create_view(&Default::default());
                let depth_view = texture(&device, lw, lh, DEPTH, wgpu::TextureUsages::RENDER_ATTACHMENT).create_view(&Default::default());
                let layer_uniform = uniform(&device, LAYER_BYTES);
                let bind = device.create_bind_group(&wgpu::BindGroupDescriptor {
                    label: Some("world"),
                    layout: &world_layout,
                    entries: &[
                        wgpu::BindGroupEntry { binding: 0, resource: layer_uniform.as_entire_binding() },
                        wgpu::BindGroupEntry { binding: 1, resource: wgpu::BindingResource::Sampler(&pixel) },
                        wgpu::BindGroupEntry { binding: 2, resource: wgpu::BindingResource::TextureView(&pictures) },
                        wgpu::BindGroupEntry { binding: 3, resource: scales.as_entire_binding() },
                        wgpu::BindGroupEntry { binding: 4, resource: wgpu::BindingResource::TextureView(&blank) },
                        wgpu::BindGroupEntry { binding: 5, resource: wgpu::BindingResource::TextureView(&blank) },
                        wgpu::BindGroupEntry { binding: 6, resource: wgpu::BindingResource::TextureView(&blank) },
                        wgpu::BindGroupEntry { binding: 7, resource: deck_rows.as_entire_binding() },
                    ],
                });
                Layer { view, mask_view, depth_view, uniform: layer_uniform, bind, size: (lw, lh) }
            })
            .collect();
        let lens_uniform = uniform(&device, LENS_BYTES);
        // (binding 1: the smooth sampler where the picture is drawn finer than the grid (view.mjs `smooth`, worldFine over 1) or supersampled; else the nearest.)
        let looked = if opt.aa > 1 || opt.fine > 1 { &smooth } else { &nearest };
        let lens_bind = device.create_bind_group(&wgpu::BindGroupDescriptor {
            label: Some("lens"),
            layout: &lens_pipe.get_bind_group_layout(0),
            entries: &[
                wgpu::BindGroupEntry { binding: 0, resource: wgpu::BindingResource::TextureView(&layers[0].view) },
                wgpu::BindGroupEntry { binding: 1, resource: wgpu::BindingResource::Sampler(looked) },
                wgpu::BindGroupEntry { binding: 2, resource: wgpu::BindingResource::Buffer(wgpu::BufferBinding { buffer: &lens_uniform, offset: 0, size: NonZeroU64::new(LENS_BYTES) }) },
                wgpu::BindGroupEntry { binding: 3, resource: wgpu::BindingResource::TextureView(&layers[1].view) },
                wgpu::BindGroupEntry { binding: 4, resource: wgpu::BindingResource::Sampler(&nearest) },
                wgpu::BindGroupEntry { binding: 5, resource: wgpu::BindingResource::TextureView(&layers[0].mask_view) },
                wgpu::BindGroupEntry { binding: 6, resource: wgpu::BindingResource::TextureView(&layers[1].mask_view) },
                wgpu::BindGroupEntry { binding: 7, resource: wgpu::BindingResource::Sampler(&smooth) },
            ],
        });
        let output = texture(&device, opt.width, opt.height, COLOR, wgpu::TextureUsages::RENDER_ATTACHMENT | wgpu::TextureUsages::COPY_SRC);
        let output_view = output.create_view(&Default::default());
        let padded_row = (opt.width * 4).div_ceil(256) * 256;
        let readback = device.create_buffer(&wgpu::BufferDescriptor { label: None, size: (padded_row * opt.height) as u64, usage: wgpu::BufferUsages::COPY_DST | wgpu::BufferUsages::MAP_READ, mapped_at_creation: false });
        let capacity = 1 << 16;
        let (vertices, uvs) = Self::buffers(&device, capacity);
        Ok(Card { device, queue, adapter: name, opt, world_pipe, lens_pipe, layers, lens_uniform, lens_bind, output, output_view, readback, padded_row, vertices, uvs, capacity })
    }

    fn buffers(device: &wgpu::Device, triangles: usize) -> (wgpu::Buffer, wgpu::Buffer) {
        let make = |bytes: usize| device.create_buffer(&wgpu::BufferDescriptor { label: None, size: bytes as u64, usage: wgpu::BufferUsages::VERTEX | wgpu::BufferUsages::COPY_DST, mapped_at_creation: false });
        (make(triangles * 72), make(triangles * 48))
    }

    /// The sizes the two pictures are drawn at: (far, middle). view.mjs widens slivers to their pixels.
    pub fn world_pixels(&self) -> ((u32, u32), (u32, u32)) {
        (self.layers[0].size, self.layers[1].size)
    }

    /// One frame: the scene's triangles (18 floats each) and their 1/z stream (12 each), through the lens, into `pixels` (RGBA, top row first).
    pub fn present(&mut self, vertices: &[f32], uvs: &[f32], look: &Look, pixels: &mut Vec<u8>) {
        let triangles = vertices.len() / 18;
        if triangles > self.capacity {
            self.capacity = triangles.next_power_of_two();
            let (v, u) = Self::buffers(&self.device, self.capacity);
            self.vertices = v;
            self.uvs = u;
        }
        if triangles > 0 {
            self.queue.write_buffer(&self.vertices, 0, bytemuck::cast_slice(vertices));
            self.queue.write_buffer(&self.uvs, 0, bytemuck::cast_slice(uvs));
        }
        let o = &self.opt;
        let fovea = if o.fovea > 0.0 && o.fovea < 1.0 { o.fovea } else { 0.0 };
        let fine = o.fine.max(1) as f32;
        let [r, g, b] = look.clear;
        // The lens's numbers, in lens-host.mjs's own order (the struct `Lens`).
        let mut l: Vec<f32> = vec![
            look.sx, look.sy, look.wide, look.lens, fovea, 0.0, 0.0, look.time, // sx sy wide lens fovea idle dither time
            1.0, 1.0, 1.0, o.glaze, // shade, glaze
            0.0, 0.0, look.focus, look.dof, // blur, focus, dof
            r, g, b, o.mist, // haze, mist
            0.0, 0.0, 0.0, 0.0, // detailCenter, scan, reading
            0.0, 0.0, 0.0, 0.0, // ring
            0.0, 0.0, 0.0, 0.0, // flight, qualityLevel, radio
            -1.0, -1.0, 1.0, 1.0, // screenBounds
            -1.0, -1.0, 1.0, 1.0, // glassBounds
            o.grain, 0.0, 18.0 * fine, fine, // grain, pivot, reach (18 grid pixels), unit (one grid pixel)
            0.0, 0.0, 0.0, o.chroma, // slide, chroma
        ];
        l.extend_from_slice(&[0.0; 4 + 4 + 4 + 16 + 4 + 4 + 4]); // bang, radioSource, radioProject, warble, warbleBass, lamp, lampColor
        l.extend_from_slice(&[fine, look.bokeh, 0.0, 0.0, 0.0, 0.0, 0.0, look.water]); // hudPixel, bokeh, lost, daylight, darkOutline, squint, water
        for row in look.pool.unwrap_or([[0.0; 4]; 5]) {
            l.extend_from_slice(&row); // poolEye, poolR, poolU, poolF, poolBounds
        }
        assert_eq!(l.len() * 4, LENS_BYTES as usize, "the lens's numbers do not fill its struct: see lens-host.mjs `present`");
        self.queue.write_buffer(&self.lens_uniform, 0, bytemuck::cast_slice(&l));
        // Each picture's numbers (the struct `Layer`): the whole (zoom 1), then the middle (zoom 1 / fovea).
        for (n, layer) in self.layers.iter().enumerate() {
            let zoom = if n == 1 && fovea > 0.0 { 1.0 / fovea } else { 1.0 };
            let mut u: Vec<f32> = vec![
                zoom, -1.0, look.sx * look.wide, look.sy * look.wide, // zoom, metal, scale
                0.0, 1.0, 0.0, 0.0, // up, shiftX
                0.0, 1.0, 0.0, 0.0, // lamp, shiftY
                r, g, b, 0.0, // sky, the lamp's power
                0.0, 0.0, 0.0, -1.0, // detailCenter, asleep, roof
                r, g, b, 0.0, // zenith, mirrorReady
                -1.0, 0.0, 0.0, -1.0, // east, stoneLayer
            ];
            u.extend_from_slice(&[0.0; 12]); // portal
            u.extend_from_slice(&[-1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 1.0, 1.0]); // flagstone, daylight, -, -, glassCrop (glass.mjs FULL)
            assert_eq!(u.len() * 4, LAYER_BYTES as usize);
            self.queue.write_buffer(&layer.uniform, 0, bytemuck::cast_slice(&u));
        }
        let clear = wgpu::Color { r: r as f64, g: g as f64, b: b as f64, a: 1.0 };
        let mut encoder = self.device.create_command_encoder(&Default::default());
        // 1. The world, flat and wide: once whole, once its middle.
        let count = if fovea > 0.0 { 2 } else { 1 };
        for layer in self.layers.iter().take(count) {
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("world"),
                color_attachments: &[
                    Some(wgpu::RenderPassColorAttachment { view: &layer.view, resolve_target: None, ops: wgpu::Operations { load: wgpu::LoadOp::Clear(clear), store: wgpu::StoreOp::Store } }),
                    Some(wgpu::RenderPassColorAttachment { view: &layer.mask_view, resolve_target: None, ops: wgpu::Operations { load: wgpu::LoadOp::Clear(wgpu::Color::TRANSPARENT), store: wgpu::StoreOp::Store } }),
                ],
                depth_stencil_attachment: Some(wgpu::RenderPassDepthStencilAttachment { view: &layer.depth_view, depth_ops: Some(wgpu::Operations { load: wgpu::LoadOp::Clear(1.0), store: wgpu::StoreOp::Discard }), stencil_ops: None }),
                timestamp_writes: None,
                occlusion_query_set: None,
            });
            if triangles > 0 {
                pass.set_pipeline(&self.world_pipe);
                pass.set_bind_group(0, &layer.bind, &[]);
                pass.set_vertex_buffer(0, self.vertices.slice(..(triangles * 72) as u64));
                pass.set_vertex_buffer(1, self.uvs.slice(..(triangles * 48) as u64));
                pass.draw(0..(triangles * 3) as u32, 0..1);
            }
        }
        // 2. Through the lens.
        {
            let mut pass = encoder.begin_render_pass(&wgpu::RenderPassDescriptor {
                label: Some("lens"),
                color_attachments: &[Some(wgpu::RenderPassColorAttachment { view: &self.output_view, resolve_target: None, ops: wgpu::Operations { load: wgpu::LoadOp::Clear(clear), store: wgpu::StoreOp::Store } })],
                depth_stencil_attachment: None,
                timestamp_writes: None,
                occlusion_query_set: None,
            });
            pass.set_pipeline(&self.lens_pipe);
            pass.set_bind_group(0, &self.lens_bind, &[]);
            pass.draw(0..3, 0..1);
        }
        encoder.copy_texture_to_buffer(
            wgpu::TexelCopyTextureInfo { texture: &self.output, mip_level: 0, origin: wgpu::Origin3d::ZERO, aspect: wgpu::TextureAspect::All },
            wgpu::TexelCopyBufferInfo { buffer: &self.readback, layout: wgpu::TexelCopyBufferLayout { offset: 0, bytes_per_row: Some(self.padded_row), rows_per_image: Some(o.height) } },
            wgpu::Extent3d { width: o.width, height: o.height, depth_or_array_layers: 1 },
        );
        self.queue.submit(Some(encoder.finish()));
        let slice = self.readback.slice(..);
        slice.map_async(wgpu::MapMode::Read, |result| result.expect("the frame could not be read back"));
        self.device.poll(wgpu::Maintain::Wait);
        {
            let data = slice.get_mapped_range();
            let row = (o.width * 4) as usize;
            pixels.clear();
            pixels.reserve(row * o.height as usize);
            for y in 0..o.height as usize {
                let from = y * self.padded_row as usize;
                pixels.extend_from_slice(&data[from..from + row]);
            }
        }
        self.readback.unmap();
    }
}
