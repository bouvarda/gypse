// Virtual address format
// [31        21             11           0]
//  dir_offset | table_offset | page offset

const ENTRY_COUNT: usize = 1024; // 10 bits for both directory and table offsets

#[derive(PartialEq, Debug)]
pub struct PageFault;

// Physical page frame of each virtual page, if mapped
type PageTable = [Option<u32>; ENTRY_COUNT];

// Plain arrays are used instead of maps because the translation is done on every memory access
#[derive(PartialEq, Debug, Clone)]
pub struct Paging {
    page_directory: Vec<Option<Box<PageTable>>>,
}

impl Paging {
    pub fn new() -> Paging {
        Paging {
            page_directory: vec![None; ENTRY_COUNT],
        }
    }

    fn get_page_directory_offset(virtual_addr: u32) -> usize {
        (virtual_addr >> 22) as usize // get 10 bits from index 22 to 31
    }

    fn get_page_table_offset(virtual_addr: u32) -> usize {
        ((virtual_addr >> 12) & 0x03FF) as usize // get 10 bits from index 12 to 21
    }

    pub fn translate_virtual_to_physical(&self, virtual_addr: u32) -> Result<u32, PageFault> {
        let page_table = self.page_directory[Self::get_page_directory_offset(virtual_addr)]
            .as_ref()
            .ok_or(PageFault)?;
        let physical_page_frame = page_table[Self::get_page_table_offset(virtual_addr)].ok_or(PageFault)?;
        let page_offset = virtual_addr & 0x0FFF; // get 12 bits from index 0 to 11
        Ok(physical_page_frame + page_offset)
    }

    // Map the page of the virtual address, an existing mapping is never replaced
    pub fn assign_page_frame_mapping(&mut self, virtual_addr: u32, physical_page_frame: u32) {
        self.page_directory[Self::get_page_directory_offset(virtual_addr)]
            .get_or_insert_with(|| Box::new([None; ENTRY_COUNT]))[Self::get_page_table_offset(virtual_addr)]
            .get_or_insert(physical_page_frame);
    }
}

#[cfg(test)]
mod tests {
    use crate::paging::{PageFault, Paging};

    #[test]
    fn test_virtual_memory_translation() {
        let mut mem = Paging::new();
        assert_eq!(mem.translate_virtual_to_physical(0xA0000000), Err(PageFault));
        mem.assign_page_frame_mapping(0xA0000000, 0xB0000000);
        assert_eq!(mem.translate_virtual_to_physical(0xA0000000), Ok(0xB0000000)); // same page same addr
        assert_eq!(mem.translate_virtual_to_physical(0xA0000111), Ok(0xB0000111)); // same page different addr
        assert_eq!(mem.translate_virtual_to_physical(0xA0100111), Err(PageFault)); // another page

        assert_eq!(mem.translate_virtual_to_physical(0x00000001), Err(PageFault));
        mem.assign_page_frame_mapping(0x00000100, 0xFFF0000);
        assert_eq!(mem.translate_virtual_to_physical(0x00000001), Ok(0xFFF0001));
    }
}