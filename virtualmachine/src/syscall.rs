use common::{OBJECT_HEADER_SIZE, SYSCALL_ABORT, SYSCALL_ARRAY_ALLOC, SYSCALL_ARRAY_FILL, SYSCALL_ARRAY_GET, SYSCALL_ARRAY_PUT, SYSCALL_BREAKPOINT, SYSCALL_CANVAS_INIT, SYSCALL_CANVAS_IS_OPEN, SYSCALL_IO_IN_STRING, SYSCALL_IO_OUT_FLOAT, SYSCALL_IO_OUT_INT, SYSCALL_IO_OUT_NL, SYSCALL_IO_OUT_STRING, SYSCALL_KEYBOARD_IS_DOWN, SYSCALL_KEYBOARD_NEXT_KEY, SYSCALL_MOUSE_IS_DOWN, SYSCALL_MOUSE_WAS_CLICKED, SYSCALL_MOUSE_X, SYSCALL_MOUSE_Y, SYSCALL_STRING_EQUALS, SYSCALL_STRING_LEN, SYSCALL_STRING_SUBSTRING, SYSCALL_SYSTEM_EXIT, SYSCALL_SYSTEM_MALLOC, SYSCALL_TIME_NOW, SYSCALL_TIME_SLEEP};
use crate::memory::PhysicalMemory;
use crate::process::Process;
use crate::utils::Interruption;

// Copy a string in a new block on the heap
fn alloc_string(bytes: &[u8], process: &mut Process, memory: &mut PhysicalMemory) -> Result<u32, Interruption> {
    let size = (bytes.len() as u32 + 4) & !3; // with the string end, aligned on 4-byte words
    let Some(addr) = process.heap.malloc(size) else {
        return Err(Interruption::ProcessFault(String::from("heap exhausted, cannot allocate a string")));
    };
    memory.write_string_bytes(process, addr, bytes);
    Ok(addr)
}

pub fn execute_syscall(sb: u32, sp: u32, process: &mut Process, memory: &mut PhysicalMemory, syscall_num: u8) -> Result<u32, Interruption> {
    let wrapped_first_arg_addr = sb + 4; // when syscall is wrapped into a method, use SB+4 as first arg (+4 to skip the "this" pointer)
    let inline_first_arg_addr = sp; // when syscall is inlined, the args are on SP (the syscall is not wrapped in a method call)
    match syscall_num {
        //
        // System syscalls
        //
        SYSCALL_SYSTEM_EXIT => { // inlined syscall, no args
            Err(Interruption::ProcessTermination)
        }
        SYSCALL_SYSTEM_MALLOC => { // inlined syscall, single arg
            let requested_size = memory.read_u32(process, inline_first_arg_addr);
            let allocated_addr = process.heap.malloc(requested_size);
            match allocated_addr {
                Some(addr) => Ok(addr),
                None => {
                    Err(Interruption::ProcessFault(format!("heap exhausted, cannot allocate {requested_size} bytes")))
                }
            }
        }

        //
        // IO syscalls
        //
        SYSCALL_IO_OUT_INT => { // wrapped syscall, single arg
            let i = memory.read_u32(process, wrapped_first_arg_addr) as i32;
            write!(process.stdout, "{i}").map_err(|_| Interruption::ProcessFault(String::from("cannot print int")))?;
            Ok(4) // number of bytes written
        }
        SYSCALL_IO_OUT_FLOAT => { // wrapped syscall, 2 args
            let f = f32::from_bits(memory.read_u32(process, wrapped_first_arg_addr));
            let digits = memory.read_u32(process, wrapped_first_arg_addr + 4) as usize;
            write!(process.stdout, "{:.1$}", f, digits).map_err(|_| Interruption::ProcessFault(String::from("cannot print float")))?;
            Ok(4) // number of bytes written
        }
        SYSCALL_IO_OUT_STRING => { // wrapped syscall, single arg
            let addr = memory.read_u32(process, wrapped_first_arg_addr);
            let string = memory.read_string(process, addr);
            write!(process.stdout, "{}", string).map_err(|_| Interruption::ProcessFault(String::from("cannot print string")))?;
            Ok(string.len() as u32) // number of bytes written
        }
        SYSCALL_IO_OUT_NL => { // wrapped syscall, no args
            write!(process.stdout, "\n").map_err(|_| Interruption::ProcessFault(String::from("cannot print newline")))?;
            Ok(1) // number of bytes written
        }
        SYSCALL_IO_IN_STRING => { // wrapped syscall, no args
            // show a pending prompt before waiting for the input
            let _ = process.stdout.flush();
            let mut line: Vec<u8> = vec![];
            process.stdin.read_until(b'\n', &mut line).map_err(|_| Interruption::ProcessFault(String::from("cannot read input")))?;
            // the end of line is not part of the result, which is empty at the end of the input
            while matches!(line.last(), Some(b'\n' | b'\r')) {
                line.pop();
            }
            alloc_string(&line, process, memory)
        }
        SYSCALL_ABORT => {
            let addr = memory.read_u32(process, wrapped_first_arg_addr);
            let message = memory.read_string(process, addr);
            Err(Interruption::ProcessFault(message))
        }
        SYSCALL_BREAKPOINT => {
            process.debugger.set_breakpoint();
            Ok(0)
        }

        //
        // Array syscalls
        //
        SYSCALL_ARRAY_ALLOC => {  // wrapped syscall, single arg
            let array_length = memory.read_u32(process, wrapped_first_arg_addr);
            if (array_length as i32) < 0 {
                return Err(Interruption::ProcessFault(format!("invalid array length: {}", array_length as i32)));
            }
            let allocated_addr = array_length.checked_mul(4).and_then(|size| process.heap.malloc(size));
            match allocated_addr {
                Some(addr) => {
                    memory.zerofill_u32(process, addr, array_length);
                    Ok(addr)
                },
                None => Err(Interruption::ProcessFault(format!("heap exhausted, cannot allocate an array of length {array_length}")))
            }
        }
        x if x == SYSCALL_ARRAY_GET || x == SYSCALL_ARRAY_PUT  => {  // wrapped syscall with this
            let index = memory.read_u32(process, wrapped_first_arg_addr);
            let this_addr = memory.read_u32(process, sb);
            let array_len = memory.read_u32(process, this_addr + OBJECT_HEADER_SIZE as u32);

            if index >= array_len { // unsigned: a negative index is also out of bounds
                return Err(Interruption::ProcessFault(format!("array index {} is out of bounds (length: {array_len})", index as i32)));
            }
            let array_buf_addr = memory.read_u32(process, this_addr + OBJECT_HEADER_SIZE as u32 + 4);
            let element_addr = array_buf_addr + index * 4;

            if x == SYSCALL_ARRAY_GET {
                let value = memory.read_u32(process, element_addr);
                Ok(value)
            } else {
                let value = memory.read_u32(process, wrapped_first_arg_addr + 4);
                memory.write_u32(process, element_addr, value);
                Ok(value)
            }
        }

        SYSCALL_ARRAY_FILL => { // wrapped syscall with this, 3 args: start (inclusive), end (exclusive), value
            let start = memory.read_u32(process, wrapped_first_arg_addr);
            let end = memory.read_u32(process, wrapped_first_arg_addr + 4);
            let value = memory.read_u32(process, wrapped_first_arg_addr + 8);
            let this_addr = memory.read_u32(process, sb);
            let array_len = memory.read_u32(process, this_addr + OBJECT_HEADER_SIZE as u32);
            if start > end || end > array_len { // unsigned: a negative index is also out of bounds
                return Err(Interruption::ProcessFault(format!("fill({}, {}) is out of bounds (length: {array_len})", start as i32, end as i32)));
            }
            let array_buf_addr = memory.read_u32(process, this_addr + OBJECT_HEADER_SIZE as u32 + 4);
            for i in start..end {
                memory.write_u32(process, array_buf_addr + i * 4, value);
            }
            Ok(0)
        }

        //
        // String syscalls
        //
        SYSCALL_STRING_LEN => {  // wrapped syscall, no arg
            let addr = memory.read_u32(process, sb);
            let string = memory.read_string(process, addr);
            Ok(string.len() as u32)
        }
        SYSCALL_STRING_SUBSTRING => { // wrapped syscall, 2 args: start (inclusive), end (exclusive)
            let addr = memory.read_u32(process, sb);
            let bytes = memory.read_string_bytes(process, addr);
            let start = memory.read_u32(process, wrapped_first_arg_addr) as usize;
            let end = memory.read_u32(process, wrapped_first_arg_addr + 4) as usize;
            let Some(substring) = bytes.get(start..end) else {
                return Err(Interruption::ProcessFault(format!("substring({}, {}) is out of bounds (length: {})", start as i32, end as i32, bytes.len())));
            };
            alloc_string(substring, process, memory)
        }
        SYSCALL_STRING_EQUALS => { // wrapped syscall, single arg
            let addr_a = memory.read_u32(process, sb);
            let string_a = memory.read_string(process, addr_a);
            let addr_b = memory.read_u32(process, wrapped_first_arg_addr);
            let string_b = memory.read_string(process, addr_b);
            let cmp = string_a == string_b;
            Ok(u32::from(cmp))
        }

        //
        // Canvas syscalls
        //
        SYSCALL_CANVAS_INIT => { // wrapped syscall, 3 args
            let w = memory.read_u32(process, wrapped_first_arg_addr);
            let h = memory.read_u32(process, wrapped_first_arg_addr + 4);
            let array_obj_addr = memory.read_u32(process, wrapped_first_arg_addr + 8);
            // Read the 'buf' field from Array object (after the vtable pointer and length field)
            let array_buffer_addr = memory.read_u32(process, array_obj_addr + OBJECT_HEADER_SIZE as u32 + 4);
            Err(Interruption::GraphicsInit(w, h, array_buffer_addr))
        }
        SYSCALL_CANVAS_IS_OPEN => { // wrapped syscall, no args
            Ok(u32::from(!process.input.lock().unwrap().is_window_closed()))
        }

        //
        // Keyboard and mouse syscalls
        //
        SYSCALL_KEYBOARD_IS_DOWN => { // wrapped syscall, single arg
            let key = memory.read_u32(process, wrapped_first_arg_addr);
            Ok(u32::from(process.input.lock().unwrap().is_key_down(key)))
        }
        SYSCALL_KEYBOARD_NEXT_KEY => { // wrapped syscall, no args
            Ok(process.input.lock().unwrap().next_key().map_or(0, u32::from))
        }
        SYSCALL_MOUSE_X => { // wrapped syscall, no args
            Ok(process.input.lock().unwrap().mouse_position().0)
        }
        SYSCALL_MOUSE_Y => { // wrapped syscall, no args
            Ok(process.input.lock().unwrap().mouse_position().1)
        }
        SYSCALL_MOUSE_IS_DOWN => { // wrapped syscall, single arg
            let button = memory.read_u32(process, wrapped_first_arg_addr);
            Ok(u32::from(process.input.lock().unwrap().is_button_down(button)))
        }
        SYSCALL_MOUSE_WAS_CLICKED => { // wrapped syscall, single arg
            let button = memory.read_u32(process, wrapped_first_arg_addr);
            Ok(u32::from(process.input.lock().unwrap().take_click(button)))
        }

        //
        // Time syscalls
        //
        SYSCALL_TIME_NOW => { // wrapped syscall, no args
            Ok(process.clock.now())
        }
        SYSCALL_TIME_SLEEP => { // wrapped syscall, single arg
            let duration = memory.read_u32(process, wrapped_first_arg_addr) as i32;
            Err(Interruption::Sleep(duration.max(0) as u32))
        }

        _ => {
            Err(Interruption::KernelPanic(format!("unsupported syscall {syscall_num}")))
        }
    }
}
