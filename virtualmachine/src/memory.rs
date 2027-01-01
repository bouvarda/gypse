use crate::process::Process;

// 4k physical page frame
const PAGE_SIZE: usize = 4096;

type PhysicalPageFrame = [u8; PAGE_SIZE];

pub struct PhysicalMemory {
    page_frames: Vec<PhysicalPageFrame>,
}

impl PhysicalMemory {
    pub fn new() -> PhysicalMemory {
        PhysicalMemory { page_frames: vec![] }
    }

    pub fn read_u8(&mut self, process: &mut Process, virtual_addr: u32) -> u8 {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;
        page_frame[page_frame_offset]
    }

    pub fn read_i16(&mut self, process: &mut Process, virtual_addr: u32) -> i16 {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;
        let b1 = page_frame[page_frame_offset];
        let b2: u8;
        if page_frame_offset + 1 < PAGE_SIZE {
            b2 = page_frame[page_frame_offset+1];
        } else {
            b2 = self.read_u8(process, virtual_addr + 1);
        }
        // little endian
        // b1 | (b2 >> 8)
        i16::from_le_bytes([b1, b2])
    }

    pub fn read_u16(&mut self, process: &mut Process, virtual_addr: u32) -> u16 {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;
        let b1 = page_frame[page_frame_offset];
        let b2: u8;
        if page_frame_offset + 1 < PAGE_SIZE {
            b2 = page_frame[page_frame_offset+1];
        } else {
            b2 = self.read_u8(process, virtual_addr + 1);
        }
        // little endian
        // b1 | (b2 >> 8)
        u16::from_le_bytes([b1, b2])
    }

    pub fn read_u32(&mut self, process: &mut Process, virtual_addr: u32) -> u32 {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;

        let b1 = page_frame[page_frame_offset];
        let b2: u8;
        let b3: u8;
        let b4: u8;
        if page_frame_offset + 4 <= PAGE_SIZE {
            b2 = page_frame[page_frame_offset+1];
            b3 = page_frame[page_frame_offset+2];
            b4 = page_frame[page_frame_offset+3];
        } else {
            // change page
            b2 = self.read_u8(process, virtual_addr + 1);
            b3 = self.read_u8(process, virtual_addr + 2);
            b4 = self.read_u8(process, virtual_addr + 3);
        }
        // little endian
        // b1 | (b2 >> 8) | (b3 >> 16) | (b4 >> 24)
        u32::from_le_bytes([b1, b2, b3, b4])
    }

    pub fn read_word(&mut self, word_size: u8, process: &mut Process, virtual_addr: u32) -> u32 {
        match word_size {
            1 => self.read_u8(process, virtual_addr) as u32,
            2 => self.read_u16(process, virtual_addr) as u32,
            4 => self.read_u32(process, virtual_addr),
            _ => panic!("Unsupported word size: {word_size}")
        }
    }

    // Read the bytes of a null-terminated string
    pub fn read_string_bytes(&mut self, process: &mut Process, virtual_addr: u32) -> Vec<u8> {
        let mut bytes = vec![];
        loop {
            let c = self.read_u8(process, virtual_addr + bytes.len() as u32);
            if c == 0 {
                return bytes;
            }
            bytes.push(c);
        }
    }

    pub fn read_string(&mut self, process: &mut Process, virtual_addr: u32) -> String {
        String::from_utf8_lossy(&self.read_string_bytes(process, virtual_addr)).into_owned()
    }

    // Get the physical pages mapped to a virtual memory area, they are not always contiguous
    pub fn physical_pages(&mut self, process: &mut Process, virtual_addr: u32, size: u32) -> Vec<u32> {
        let first_page = virtual_addr >> 12;
        let last_page = (virtual_addr + size.max(1) - 1) >> 12;
        (first_page..=last_page)
            .map(|page| self.translate_virtual_to_physical(process, page << 12))
            .collect()
    }

    // Read a memory area directly from its physical pages (no process needed), starting at an offset in the first page
    pub fn read_physical_pages(&mut self, pages: &[u32], offset: usize, out: &mut [u8]) {
        let mut offset = offset;
        let mut copied = 0;
        for page in pages {
            let size = (PAGE_SIZE - offset).min(out.len() - copied);
            let page_frame = self.get_page_frame(*page);
            out[copied..copied + size].copy_from_slice(&page_frame[offset..offset + size]);
            copied += size;
            offset = 0; // next pages are read from their beginning
        }
    }

    pub fn write_string_bytes(&mut self, process: &mut Process, virtual_addr: u32, bytes: &[u8]) {
        self.write_slice(process, virtual_addr, bytes);
        self.write_u8(process, virtual_addr + bytes.len() as u32, 0u8); // string end
    }

    pub fn write_u8(&mut self, process: &mut Process, virtual_addr: u32, value: u8) {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;
        page_frame[page_frame_offset] = value;
    }

    pub fn write_u16(&mut self, process: &mut Process, virtual_addr: u32, value: u16) {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;
        // little endian
        page_frame[page_frame_offset] = (value & 0xFF) as u8;
        let b2 = ((value >> 8) & 0xFF) as u8;
        if page_frame_offset + 1 < PAGE_SIZE {
            page_frame[page_frame_offset + 1] = b2;
        } else {
            self.write_u8(process, virtual_addr + 1, b2);
        }
    }

    pub fn write_u32(&mut self, process: &mut Process, virtual_addr: u32, value: u32) {
        let physical_addr = self.translate_virtual_to_physical(process, virtual_addr);
        let page_frame = self.get_page_frame(physical_addr);
        let page_frame_offset = (physical_addr & 0xFFF) as usize;

        // little endian
        page_frame[page_frame_offset] = (value & 0xFF) as u8;
        let b2 = ((value >> 8) & 0xFF) as u8;
        let b3 = ((value >> 16) & 0xFF) as u8;
        let b4 = ((value >> 24) & 0xFF) as u8;
        if page_frame_offset + 4 <= PAGE_SIZE {
            page_frame[page_frame_offset+1] = b2;
            page_frame[page_frame_offset+2] = b3;
            page_frame[page_frame_offset+3] = b4;
        } else {
            self.write_u8(process, virtual_addr + 1, b2);
            self.write_u8(process, virtual_addr + 2, b3);
            self.write_u8(process, virtual_addr + 3, b4);
        }
    }

    pub fn write_word(&mut self, word_size: u8, process: &mut Process, virtual_addr: u32, value: u32) {
        match word_size {
            1 => self.write_u8(process, virtual_addr, value as u8),
            2 => self.write_u16(process, virtual_addr, value as u16),
            4 => self.write_u32(process, virtual_addr, value),
            _ => panic!("Unsupported word size: {word_size}")
        };
    }

    pub fn write_slice(&mut self, process: &mut Process, virtual_addr: u32, value: &[u8]) {
        for (i, b) in value.iter().enumerate() {
            self.write_u8(process, virtual_addr + i as u32, *b);
        }
    }

    pub fn zerofill_u32(&mut self, process: &mut Process, virtual_addr: u32, size: u32) {
        for i in 0..size {
            self.write_u32(process, virtual_addr + i * 4, 0);
        }
    }

    fn translate_virtual_to_physical(&mut self, process: &mut Process, virtual_addr: u32) -> u32 {
        process.paging.translate_virtual_to_physical(virtual_addr).unwrap_or_else(|_| {
            let physical_page_frame = self.alloc_page_frame();
            process.paging.assign_page_frame_mapping(virtual_addr, physical_page_frame);
            process.paging.translate_virtual_to_physical(virtual_addr).expect("Cannot allocate memory")
        })
    }

    pub fn get_page_frame(&mut self, physical_addr: u32) -> &mut PhysicalPageFrame {
        let page_frame_index = physical_addr >> 12;  // Remove the -1 to prevent underflow
        if page_frame_index >= self.page_frames.len() as u32 {
            panic!("Physical page fault {page_frame_index}");
        }
        &mut self.page_frames[page_frame_index as usize]
    }

    fn alloc_page_frame(&mut self) -> u32 {
        let page_frame_num = (self.page_frames.len() as u32) << 12;
        self.page_frames.push([0; PAGE_SIZE]);
        page_frame_num
    }
}

#[cfg(test)]
mod tests {
    use std::io::{empty, stdout};
    use crate::memory::PhysicalMemory;
    use crate::process::Process;

    #[test]
    fn test_memory_read_write() {
        let mut memory = PhysicalMemory::new();
        let mut process = Process::new(Box::new(empty()), Box::new(stdout()), crate::clock::Clock::real(), 0);

        memory.write_u8(&mut process, 0xFF000001, 42);
        assert_eq!(memory.read_u8(&mut process, 0xFF000001), 42);

        memory.write_u32(&mut process, 0xFF000004, 777);
        assert_eq!(memory.read_u32(&mut process, 0xFF000004), 777);

    }

    #[test]
    fn test_memory_read_string() {
        let mut memory = PhysicalMemory::new();
        let mut process = Process::new(Box::new(empty()), Box::new(stdout()), crate::clock::Clock::real(), 0);

        let string = "test string";
        memory.write_string_bytes(&mut process, 0xFF0000AB, string.as_bytes());
        assert_eq!(memory.read_string(&mut process, 0xFF0000AB), string);
    }

    #[test]
    fn test_memory_zerofill() {
        let mut memory = PhysicalMemory::new();
        let mut process = Process::new(Box::new(empty()), Box::new(stdout()), crate::clock::Clock::real(), 0);
        memory.write_u32(&mut process, 0xFF000000, 123);
        memory.write_u32(&mut process, 0xFF000004, 456);
        memory.write_u32(&mut process, 0xFF000008, 789);
        memory.zerofill_u32(&mut process, 0xFF000000, 2);
        assert_eq!(memory.read_u32(&mut process, 0xFF000000), 0);
        assert_eq!(memory.read_u32(&mut process, 0xFF000004), 0);
        assert_eq!(memory.read_u32(&mut process, 0xFF000008), 789);
    }

    #[test]
    fn test_access_across_pages() {
        let mut memory = PhysicalMemory::new();
        let mut process = Process::new(Box::new(empty()), Box::new(stdout()), crate::clock::Clock::real(), 0);
        for addr in 0x1FFA..0x2002 {
            memory.write_u32(&mut process, addr, 0x12345678);
            assert_eq!(memory.read_u32(&mut process, addr), 0x12345678);
            memory.write_u16(&mut process, addr, 0xABCD);
            assert_eq!(memory.read_u16(&mut process, addr), 0xABCD);
            assert_eq!(memory.read_i16(&mut process, addr), 0xABCDu16 as i16);
        }
    }

    #[test]
    fn test_read_physical_pages() {
        let mut memory = PhysicalMemory::new();
        let mut process = Process::new(Box::new(empty()), Box::new(stdout()), crate::clock::Clock::real(), 0);
        // map the virtual pages in reverse order: they are not contiguous in physical memory
        for page in [3, 2, 1] {
            memory.write_u8(&mut process, page << 12, 0);
        }
        let data: Vec<u8> = (0..6000).map(|i| (i % 251) as u8).collect();
        memory.write_slice(&mut process, 0x1FF1, &data);

        let pages = memory.physical_pages(&mut process, 0x1FF1, data.len() as u32);
        assert_eq!(pages.len(), 3);
        let mut out = vec![0u8; data.len()];
        memory.read_physical_pages(&pages, 0xFF1, &mut out);
        assert!(out == data);
    }
}
