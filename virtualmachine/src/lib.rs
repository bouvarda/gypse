use std::io::{stdin, BufRead, BufReader, Write};
use crate::virtualmachine::VirtualMachine;

mod virtualmachine;
mod process;
mod runtime_error;
mod memory;
mod paging;
mod utils;
mod cpu;
mod syscall;
mod heap;
mod debugger;
mod graphics_thread;
mod metrics;

pub use crate::runtime_error::RuntimeError;
pub use crate::virtualmachine::Screenshot;

pub const FLAG_ENABLE_DEBUGGER: u8 = 1;
pub const FLAG_ENABLE_TRACE: u8 = 2;

/// Run a program, if it uses a canvas a window is opened and it returns once the window is closed
pub fn run(binary: Vec<u8>, stdout: Box<dyn Write>, vm_flags: u8) -> Result<(), RuntimeError> {
    // no read-ahead (capacity of 1): the standard input is shared with the debugger
    let stdin = Box::new(BufReader::with_capacity(1, stdin()));
    let mut vm = VirtualMachine::new(vm_flags, false);
    vm.load_process(binary, stdin, stdout)?;
    vm.run()
}

/// Run a program without opening a window, and return the final content of its canvas (if any)
pub fn run_headless(binary: Vec<u8>, stdin: Box<dyn BufRead>, stdout: Box<dyn Write>, vm_flags: u8) -> Result<Option<Screenshot>, RuntimeError> {
    let mut vm = VirtualMachine::new(vm_flags, true);
    vm.load_process(binary, stdin, stdout)?;
    vm.run()?;
    Ok(vm.screenshot())
}
