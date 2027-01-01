use std::collections::HashSet;
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use minifb::{Key, MouseButton, MouseMode, Window, WindowOptions};
use log::info;

use crate::input::{InputEvent, InputState};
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

/// Code of a key for the programs, None if it is not supported
fn key_code(key: Key) -> Option<u8> {
    match key {
        // the digits and the letters are consecutive in minifb
        k if k <= Key::Key9 => Some(b'0' + k as u8),
        k if k <= Key::Z => Some(b'A' + (k as u8 - Key::A as u8)),
        Key::Backspace => Some(common::KEY_BACKSPACE),
        Key::Tab => Some(common::KEY_TAB),
        Key::Enter | Key::NumPadEnter => Some(common::KEY_ENTER),
        Key::LeftShift | Key::RightShift => Some(common::KEY_SHIFT),
        Key::LeftCtrl | Key::RightCtrl => Some(common::KEY_CTRL),
        Key::Space => Some(common::KEY_SPACE),
        Key::Left => Some(common::KEY_LEFT),
        Key::Up => Some(common::KEY_UP),
        Key::Right => Some(common::KEY_RIGHT),
        Key::Down => Some(common::KEY_DOWN),
        _ => None,
    }
}

fn update_input(window: &mut Window, input: &Mutex<InputState>) {
    // the release of a key is not received when another window is active
    let keys: HashSet<u8> = if window.is_active() {
        window.get_keys().into_iter().filter_map(key_code).collect()
    } else {
        HashSet::new()
    };
    let mut input = input.lock().unwrap();
    input.set_keys_down(keys);
    // before the buttons, to have the position of a click
    if let Some((x, y)) = window.get_mouse_pos(MouseMode::Clamp) {
        input.apply(InputEvent::MouseMove(x as u32, y as u32));
    }
    for (button, code) in [
        (MouseButton::Left, common::MOUSE_LEFT),
        (MouseButton::Right, common::MOUSE_RIGHT),
        (MouseButton::Middle, common::MOUSE_MIDDLE),
    ] {
        input.apply(if window.get_mouse_down(button) {
            InputEvent::MouseDown(code)
        } else {
            InputEvent::MouseUp(code)
        });
    }
}

pub struct GraphicsThread {
    thread_handle: thread::JoinHandle<()>,
}

impl GraphicsThread {
    pub fn new(frame_buffer: FrameBuffer, memory: Arc<Mutex<PhysicalMemory>>, input: Arc<Mutex<InputState>>) -> GraphicsThread {
        GraphicsThread {
            thread_handle: Self::spawn_graphics_thread(frame_buffer, memory, input),
        }
    }

    fn spawn_graphics_thread(frame_buffer: FrameBuffer, memory: Arc<Mutex<PhysicalMemory>>, input: Arc<Mutex<InputState>>) -> thread::JoinHandle<()> {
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
                    update_input(&mut window, &input);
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

    /// True once the window is closed
    pub fn is_finished(&self) -> bool {
        self.thread_handle.is_finished()
    }

    // Wait until the window is closed
    pub fn shutdown(self) {
        let _ = self.thread_handle.join();
    }
}
