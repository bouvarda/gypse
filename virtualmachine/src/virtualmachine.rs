use std::io::{BufRead, Write};
use log::info;

use std::sync::{Arc, Mutex};
use crate::clock::Clock;
use crate::cpu::CPU;
use crate::graphics_thread::{FrameBuffer, GraphicsThread};
use crate::input::InputEvent;
use crate::memory::PhysicalMemory;
use crate::process::Process;
use crate::runtime_error::RuntimeError;
use crate::utils::Interruption;

/// Pixels of a canvas, row by row, in 0x00RRGGBB format
pub struct Screenshot {
    pub width: usize,
    pub height: usize,
    pub pixels: Vec<u32>,
}

pub struct VirtualMachine {
    flags: u8,
    cpu: CPU,
    memory: Arc<Mutex<PhysicalMemory>>,
    processes: Vec<Process>,
    headless: bool, // never open a window
    frame_buffer: Option<FrameBuffer>,
    graphics: Option<GraphicsThread>,
}

impl VirtualMachine {
    pub fn new(vm_flags: u8, headless: bool) -> VirtualMachine {
        VirtualMachine {
            flags: vm_flags,
            cpu: CPU::new(vm_flags),
            memory: Arc::new(Mutex::new(PhysicalMemory::new())),
            processes: vec![],
            headless,
            frame_buffer: None,
            graphics: None,
        }
    }

    pub fn load_process(&mut self, binary: Vec<u8>, stdin: Box<dyn BufRead>, stdout: Box<dyn Write>, clock: Clock) -> Result<(), RuntimeError> {
        let mut process = Process::new(stdin, stdout, clock, self.flags);
        let mut memory = self.memory.lock().unwrap();
        process.load_from_binary(binary, &mut memory)
            .map_err(|e| RuntimeError { message: e.to_string(), call_stack: vec![] })?;
        self.processes.push(process);
        Ok(())
    }

    /// Current content of the canvas, if the program created one
    pub fn screenshot(&self) -> Option<Screenshot> {
        self.frame_buffer.as_ref().map(|f| Screenshot {
            width: f.width,
            height: f.height,
            pixels: f.read_pixels(&self.memory),
        })
    }

    /// Run all the processes, until their end or the first error
    pub fn run(&mut self) -> Result<(), RuntimeError> {
        loop {
            let mut can_stop = true;
            for process in &mut self.processes {
                if !process.is_stopped() {
                    can_stop = false;
                    while let Some(event) = process.clock.next_event() {
                        process.input.lock().unwrap().apply(event);
                    }
                    // also detects a window that cannot be opened
                    if self.graphics.as_ref().is_some_and(|g| g.is_finished()) {
                        process.input.lock().unwrap().apply(InputEvent::CloseWindow);
                    }
                    let mut sleep_duration = None;
                    // Execute CPU in larger batches for better performance while still allowing graphics updates
                    if let Ok(mut memory) = self.memory.lock() {
                        match self.cpu.execute(process, &mut memory, Some(1000)) {
                            Ok(_) => {},
                            Err(Interruption::GraphicsInit(w, h, buffer)) => {
                                let frame_buffer = FrameBuffer::new(w, h, buffer, process, &mut memory);
                                if !self.headless {
                                    self.graphics = Some(GraphicsThread::new(frame_buffer.clone(), self.memory.clone(), process.input.clone()));
                                }
                                self.frame_buffer = Some(frame_buffer);
                                process.set_running(); // resume interruption
                            },
                            Err(Interruption::Sleep(duration)) => sleep_duration = Some(duration),
                            Err(error) => {
                                // do not wait for the window to be closed, to report the error immediately
                                let _ = process.stdout.flush();
                                let call_stack = self.cpu.call_stack(process, &mut memory);
                                return Err(RuntimeError { message: error.to_string(), call_stack });
                            }
                        }
                    }
                    // The memory is no longer locked, the window can be updated while the program sleeps
                    if let Some(duration) = sleep_duration {
                        process.clock.sleep(duration);
                        process.set_running();
                    }
                    // Brief yield to allow graphics thread to run
                    std::thread::yield_now();
                }
            }
            if can_stop {
                break;
            }
        }
        // Shutdown graphics thread if it exists
        if let Some(graphics) = self.graphics.take() {
            graphics.shutdown();
        }
        for process in &mut self.processes {
            let _ = process.stdout.flush();
        }
        info!("Stop virtual machine, it has run {} cycles", self.cpu.cycle_count);
        Ok(())
    }
}
