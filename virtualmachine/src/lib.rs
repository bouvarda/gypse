use std::io::{stdin, BufRead, BufReader, Write};
use std::path::Path;
use crate::virtualmachine::VirtualMachine;

mod virtualmachine;
mod process;
mod memory;
mod paging;
mod utils;
mod cpu;
mod syscall;
mod heap;
mod debugger;
mod graphics_thread;
mod metrics;

pub use crate::virtualmachine::Screenshot;

pub const FLAG_ENABLE_DEBUGGER: u8 = 1;
pub const FLAG_ENABLE_TRACE: u8 = 2;

/// Run a program, if it uses a canvas a window is opened and it returns once the window is closed
pub fn run(bin_path: &Path, stdout: Box<dyn Write>, vm_flags: u8) {
    // no read-ahead (capacity of 1): the standard input is shared with the debugger
    let stdin = Box::new(BufReader::with_capacity(1, stdin()));
    run_vm(bin_path, stdin, stdout, vm_flags, false);
}

/// Run a program without opening a window, and return the final content of its canvas (if any)
pub fn run_headless(bin_path: &Path, stdin: Box<dyn BufRead>, stdout: Box<dyn Write>, vm_flags: u8) -> Option<Screenshot> {
    run_vm(bin_path, stdin, stdout, vm_flags, true).screenshot()
}

fn run_vm(bin_path: &Path, stdin: Box<dyn BufRead>, stdout: Box<dyn Write>, vm_flags: u8, headless: bool) -> VirtualMachine {
    let mut vm = VirtualMachine::new(vm_flags, headless);
    match vm.load_process(bin_path, stdin, stdout) {
        Ok(_) => {}
        Err(_) => panic!("ERROR: Cannot load program"),
    }
    vm.run();
    vm
}
