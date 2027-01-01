use std::sync::{Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use minifb::{Key, Window, WindowOptions};
use log::info;

use crate::memory::PhysicalMemory;
use crate::metrics::PerformanceMetrics;
use crate::process::Process;

/// Location of the pixels of a canvas (one 4-byte word per pixel) in the physical memory
#[derive(Clone)]
pub struct FrameBuffer {
    pub width: usize,
    pub height: usize,
    pages: Vec<u32>,
    page_offset: usize,
}

impl FrameBuffer {
    pub fn new(width: u32, height: u32, buffer_addr: u32, process: &mut Process, memory: &mut PhysicalMemory) -> FrameBuffer {
        FrameBuffer {
            width: width as usize,
            height: height as usize,
            pages: memory.physical_pages(process, buffer_addr, width * height * 4),
            page_offset: (buffer_addr & 0xFFF) as usize,
        }
    }

    pub fn read_pixels(&self, memory: &Mutex<PhysicalMemory>) -> Vec<u32> {
        let mut bytes = vec![0u8; self.width * self.height * 4];
        // Minimize lock scope
        memory.lock().unwrap().read_physical_pages(&self.pages, self.page_offset, &mut bytes);
        bytes.chunks_exact(4).map(|b| u32::from_le_bytes([b[0], b[1], b[2], b[3]])).collect()
    }
}

pub struct GraphicsThread {
    thread_handle: thread::JoinHandle<()>,
}

impl GraphicsThread {
    pub fn new(frame_buffer: FrameBuffer, memory: Arc<Mutex<PhysicalMemory>>) -> GraphicsThread {
        GraphicsThread {
            thread_handle: Self::spawn_graphics_thread(frame_buffer, memory),
        }
    }

    fn spawn_graphics_thread(frame_buffer: FrameBuffer, memory: Arc<Mutex<PhysicalMemory>>) -> thread::JoinHandle<()> {
        let (width, height) = (frame_buffer.width, frame_buffer.height);
        thread::spawn(move || {
            let mut window = Window::new(
                "Gypse",
                width,
                height,
                WindowOptions::default(),
            ).unwrap_or_else(|e| {
                panic!("Cannot init graphics: {}", e);
            });

            let frame_duration = Duration::from_secs_f64(1.0 / 60.0); // 60 FPS target
            let mut last_update = Instant::now();
            let mut metrics = PerformanceMetrics::new();

            info!("Graphics thread started with {}x{} resolution", width, height);

            while window.is_open() && !window.is_key_down(Key::Escape) {
                let now = Instant::now();
                if now.duration_since(last_update) >= frame_duration {
                    metrics.start_frame();
                    
                    let frame_data = frame_buffer.read_pixels(&memory);

                    // Update the window directly with the frame data
                    window.update_with_buffer(&frame_data, width, height)
                        .unwrap_or_else(|e| {
                            panic!("Cannot update graphics: {}", e);
                        });
                    metrics.end_frame();
                    
                    last_update = now;
                } else {
                    // Sleep to avoid busy waiting while maintaining target frame rate
                    let sleep_duration = frame_duration
                        .checked_sub(now.duration_since(last_update))
                        .unwrap_or(Duration::from_millis(1));
                    thread::sleep(sleep_duration);
                }
            }
        })
    }

    // Wait until the window is closed
    pub fn shutdown(self) {
        let _ = self.thread_handle.join();
    }
}
