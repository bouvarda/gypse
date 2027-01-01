use std::io::{BufRead, Write};
use std::mem::size_of;
use std::sync::{Arc, Mutex};
use common::{ExecutableHeader, EXEC_DEBUG_FLAG, EXEC_MAGIC, EXEC_VERSION};
use crate::clock::Clock;
use crate::debugger::Debugger;
use crate::heap::Heap;
use crate::input::InputState;
use crate::memory::PhysicalMemory;
use crate::paging::Paging;
use crate::utils::Interruption;

#[derive(PartialEq, Debug, Clone)]
pub enum ProcessState {
    CREATED,
    RUNNING,
    SUSPENDED,
    STOPPED,
}

/// Method of the program, used to display the runtime errors
#[derive(Debug, Clone)]
pub struct MethodInfo {
    pub addr: u32,
    pub args_count: u32, // without 'this'
    pub is_entry: bool,
    pub name: String,
}

pub struct Process {
    methods: Vec<MethodInfo>,
    pub state: ProcessState,
    pub paging: Paging,
    pub heap: Heap,

    pub text_entry_addr: u32,
    pub text_segment_addr: u32,
    pub data_segment_addr: u32,
    pub heap_segment_addr: u32,
    pub debug_segment_addr: Option<u32>,

    pub stdin: Box<dyn BufRead>,
    pub stdout: Box<dyn Write>,
    pub input: Arc<Mutex<InputState>>, // shared with the window
    pub clock: Clock,
    pub debugger: Debugger,
}

impl Process {
    pub fn new(stdin: Box<dyn BufRead>, stdout: Box<dyn Write>, clock: Clock, vm_flags: u8) -> Process {
        Process {
            methods: vec![],
            state: ProcessState::CREATED,
            paging: Paging::new(),
            heap: Heap::empty(),
            text_entry_addr: 0x00000000,
            text_segment_addr: 0x00000000,
            data_segment_addr: 0x00000000,
            heap_segment_addr: 0x00000000,
            debug_segment_addr: None,
            stdin,
            stdout,
            input: Arc::new(Mutex::new(InputState::default())),
            clock,
            debugger: Debugger::new(vm_flags),
        }
    }

    pub fn is_created(&self) -> bool {
        self.state == ProcessState::CREATED
    }

    pub fn is_running(&self) -> bool {
        self.state == ProcessState::RUNNING
    }

    pub fn is_stopped(&self) -> bool {
        self.state == ProcessState::STOPPED
    }

    pub fn suspend(&mut self) {
        self.state = ProcessState::SUSPENDED;
    }

    pub fn set_running(&mut self) {
        self.state = ProcessState::RUNNING;
    }

    pub fn stop(&mut self) {
        self.state = ProcessState::STOPPED;
    }

    pub fn load_from_binary(&mut self, buffer: Vec<u8>, memory: &mut PhysicalMemory) -> Result<(), Interruption> {
        if buffer.len() < size_of::<ExecutableHeader>() || !buffer.starts_with(&EXEC_MAGIC) {
            return Err(Interruption::KernelPanic(String::from("this is not a Gypse program")));
        }
        // the size is verified, and all the values are valid for a header made of integers
        let header = unsafe { buffer.as_ptr().cast::<ExecutableHeader>().read_unaligned() };
        if header.version != EXEC_VERSION {
            return Err(Interruption::KernelPanic(format!(
                "unsupported program version {} (expected: {EXEC_VERSION}), it must be built again", header.version
            )));
        }
        // the symbols are at the end of the file
        let symbols = &header.symbols_header;
        if buffer.len() < (symbols.offset + symbols.size) as usize {
            return Err(Interruption::KernelPanic(String::from("the program file is truncated")));
        }

        self.text_segment_addr = 0x00000000;
        self.data_segment_addr = header.text_header.size;

        self.load_segment_into_memory(&buffer, header.text_header.offset, header.text_header.size, memory, self.text_segment_addr);
        self.load_segment_into_memory(&buffer, header.data_header.offset, header.data_header.size, memory, self.data_segment_addr);

        if header.flags & EXEC_DEBUG_FLAG == 1 {
            self.debug_segment_addr = Some(self.data_segment_addr + header.data_header.size);
            self.load_segment_into_memory(&buffer, header.debug_header.offset, header.debug_header.size, memory, self.debug_segment_addr.unwrap());
        }

        let heap_start = self.data_segment_addr + header.data_header.size + header.debug_header.size;
        self.heap_segment_addr = (heap_start + 3) & !3; // align on 4-byte words
        self.heap = Heap::new(self.heap_segment_addr, 0xffff0000); // reserve space for the stack at high memory addresses

        self.text_entry_addr = header.entry;
        self.load_methods(&buffer[symbols.offset as usize..(symbols.offset + symbols.size) as usize]);
        Ok(())
    }

    // read the names of the methods, they are not needed in the virtual memory
    fn load_methods(&mut self, mut symbols: &[u8]) {
        let read_u32 = |bytes: &[u8]| u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]);
        while !symbols.is_empty() {
            let addr = read_u32(symbols);
            let args_count = read_u32(&symbols[4..]);
            let name: Vec<u8> = symbols[8..].iter().copied().take_while(|c| *c != 0).collect();
            symbols = &symbols[8 + name.len() + 1..];
            self.methods.push(MethodInfo {
                addr,
                args_count,
                is_entry: addr == self.text_entry_addr,
                name: String::from_utf8_lossy(&name).into_owned(),
            });
        }
    }

    /// Method containing an instruction (the methods are sorted by address)
    pub fn find_method(&self, addr: u32) -> Option<&MethodInfo> {
        let next = self.methods.partition_point(|m| m.addr <= addr);
        self.methods[..next].last()
    }

    fn load_segment_into_memory(&mut self, buffer: &Vec<u8>, offset: u32, size: u32, memory: &mut PhysicalMemory, segment_virtual_addr: u32) {
        let segment_start = offset as usize;
        let segment_end = segment_start + size as usize;
        memory.write_slice(self, segment_virtual_addr, &buffer[segment_start..segment_end]);
    }
}
