//!
//! Register allocation: replace the (unlimited) virtual registers of a method by physical ones
//!
//! Every virtual register gets a single location for the whole method, either a physical register
//! or a stack slot, so the location does not depend on the path taken at runtime (loops, branches).
//!
//! The stack frame has a fixed size, it is reserved at the beginning of the method:
//!
//!   SB - 4              return pointer
//!   SB - 8 ...          callee-saved registers, then spill slots
//!   ...                 local variables (shifted down by the size of the area above)
//!
use crate::bytecode::OpCode::{
    Add, And, Cmp, Cvti2f, Div, DynamicCall, FAdd, FCmp, FDiv, FMul, FSub, Je, Jg, Jge, Jl, Jle,
    Jmp, Jne, Mov, Mul, Not, Or, Pop, Push, Ret, SetE, SetG, SetGe, SetL, SetLe, SetNe, Shl, Shr,
    Sub, Xor,
};
use crate::bytecode::Operand::{
    ImmediateValue, MemoryAtRegister, MemoryAtRegisterOffset, MemoryAtRegisterOffsetScale,
    RegisterValue,
};
use crate::bytecode::Register::{Virtual, GP, SB, SP};
use crate::bytecode::{Bytecode, Label, OpCode, Operand, Register};
use crate::scope::FIRST_LOCAL_ADDR;
use std::collections::{BTreeSet, HashMap};

/// Registers never allocated, used to load a spilled pointer before dereferencing it.
/// An instruction has at most two operands, so two are enough.
const SCRATCH_COUNT: usize = 2;

#[derive(PartialEq, Debug, Clone, Copy)]
enum Location {
    Physical(usize),
    Spill(usize),
}

#[derive(PartialEq, Debug, Clone)]
struct Interval {
    virtual_reg: usize,
    start: usize,
    end: usize,
}

pub struct LinearScanAllocator {
    max_phys_registers: usize,
    locations: HashMap<usize, Location>,
    saved_regs: Vec<usize>,
    spill_count: usize,
}

fn operands_mut(op_code: &mut OpCode) -> Vec<&mut Operand> {
    match op_code {
        Add(a, b)
        | Sub(a, b)
        | Mul(a, b)
        | Div(a, b)
        | Cmp(a, b)
        | FAdd(a, b)
        | FSub(a, b)
        | FMul(a, b)
        | FDiv(a, b)
        | FCmp(a, b)
        | And(a, b)
        | Or(a, b)
        | Xor(a, b)
        | Shl(a, b)
        | Shr(a, b)
        | Mov(a, b) => vec![a, b],
        Cvti2f(a) | Not(a) | SetG(a) | SetGe(a) | SetL(a) | SetLe(a) | SetE(a) | SetNe(a)
        | Push(a) | Pop(a) | DynamicCall(a) => vec![a],
        _ => vec![],
    }
}

fn jump_target(op_code: &OpCode) -> Option<&Label> {
    match op_code {
        Jg(l) | Jge(l) | Jl(l) | Jle(l) | Je(l) | Jne(l) | Jmp(l) => Some(l),
        _ => None,
    }
}

fn virtual_registers(operand: &Operand) -> Vec<usize> {
    let regs: Vec<&Register> = match operand {
        RegisterValue(r) | MemoryAtRegister(r) | MemoryAtRegisterOffset(r, _) => vec![r],
        MemoryAtRegisterOffsetScale(r1, _, r2, _) => vec![r1, r2],
        _ => vec![],
    };
    regs.into_iter()
        .filter_map(|r| match r {
            Virtual(i) => Some(*i),
            _ => None,
        })
        .collect()
}

impl LinearScanAllocator {
    pub fn new(max_phys_registers: usize) -> LinearScanAllocator {
        assert!(max_phys_registers > SCRATCH_COUNT);
        LinearScanAllocator {
            max_phys_registers,
            locations: HashMap::new(),
            saved_regs: vec![],
            spill_count: 0,
        }
    }

    /// Live interval of each virtual register, sorted by start
    fn live_intervals(bytecode: &mut Bytecode) -> Vec<Interval> {
        let mut by_reg: HashMap<usize, Interval> = HashMap::new();
        let mut labels: HashMap<Label, usize> = HashMap::new();
        for (idx, instr) in bytecode.text.iter_mut().enumerate() {
            if let Some(label) = &instr.label {
                labels.insert(label.clone(), idx);
            }
            for operand in operands_mut(&mut instr.op_code) {
                for virtual_reg in virtual_registers(operand) {
                    by_reg
                        .entry(virtual_reg)
                        .or_insert(Interval {
                            virtual_reg,
                            start: idx,
                            end: idx,
                        })
                        .end = idx;
                }
            }
        }

        // a backward jump is a loop: a register used both inside and outside must stay reserved
        // during the whole loop (repeat because extending over a loop may reach another one)
        let loops: Vec<(usize, usize)> = bytecode
            .text
            .iter()
            .enumerate()
            .filter_map(|(idx, instr)| {
                let target = *labels.get(jump_target(&instr.op_code)?)?;
                (target <= idx).then_some((target, idx))
            })
            .collect();
        let mut intervals: Vec<Interval> = by_reg.into_values().collect();
        for interval in &mut intervals {
            let mut changed = true;
            while changed {
                changed = false;
                for (loop_start, loop_end) in &loops {
                    let overlaps = interval.start <= *loop_end && interval.end >= *loop_start;
                    let inside = interval.start >= *loop_start && interval.end <= *loop_end;
                    let covers = interval.start <= *loop_start && interval.end >= *loop_end;
                    if overlaps && !inside && !covers {
                        interval.start = interval.start.min(*loop_start);
                        interval.end = interval.end.max(*loop_end);
                        changed = true;
                    }
                }
            }
        }
        intervals.sort_by_key(|i| (i.start, i.virtual_reg));
        intervals
    }

    fn assign_locations(&mut self, intervals: Vec<Interval>) {
        let mut free: BTreeSet<usize> = (0..self.max_phys_registers - SCRATCH_COUNT).collect();
        let mut used: BTreeSet<usize> = BTreeSet::new();
        let mut active: Vec<(Interval, usize)> = vec![];

        for interval in intervals {
            active.retain(|(other, phys_reg)| {
                let still_live = other.end >= interval.start;
                if !still_live {
                    free.insert(*phys_reg);
                }
                still_live
            });

            if let Some(phys_reg) = free.pop_first() {
                used.insert(phys_reg);
                self.locations
                    .insert(interval.virtual_reg, Location::Physical(phys_reg));
                active.push((interval, phys_reg));
                continue;
            }

            // no more register: spill the longest living one
            let spill = Location::Spill(self.spill_count);
            self.spill_count += 1;
            let longest = (0..active.len())
                .max_by_key(|i| active[*i].0.end)
                .expect("No allocatable register");
            if active[longest].0.end > interval.end {
                let (spilled, phys_reg) = active.swap_remove(longest);
                self.locations.insert(spilled.virtual_reg, spill);
                self.locations
                    .insert(interval.virtual_reg, Location::Physical(phys_reg));
                active.push((interval, phys_reg));
            } else {
                self.locations.insert(interval.virtual_reg, spill);
            }
        }
        self.saved_regs = used.into_iter().collect();
    }

    fn saved_reg_offset(&self, index: usize) -> i16 {
        FIRST_LOCAL_ADDR - 4 * index as i16
    }

    fn spill_offset(&self, slot: usize) -> i16 {
        self.saved_reg_offset(self.saved_regs.len() + slot)
    }

    fn reserved_size(&self) -> i16 {
        4 * (self.saved_regs.len() + self.spill_count) as i16
    }

    /// Get a physical register holding a pointer, load it in the scratch register if it was spilled
    fn resolve_pointer(&self, reg: &Register, scratch: usize, out: &mut Bytecode) -> Register {
        match reg {
            Virtual(i) => match self.locations[i] {
                Location::Physical(phys_reg) => GP(phys_reg),
                Location::Spill(slot) => {
                    let scratch_reg = GP(self.max_phys_registers - SCRATCH_COUNT + scratch);
                    out.emit(
                        Mov(
                            RegisterValue(scratch_reg.clone()),
                            MemoryAtRegisterOffset(SB, self.spill_offset(slot)),
                        ),
                        Some("load spilled pointer"),
                    );
                    scratch_reg
                }
            },
            _ => reg.clone(),
        }
    }

    fn resolve_operand(&self, operand: &Operand, scratch: usize, out: &mut Bytecode) -> Operand {
        match operand {
            RegisterValue(Virtual(i)) => match self.locations[i] {
                Location::Physical(phys_reg) => RegisterValue(GP(phys_reg)),
                Location::Spill(slot) => MemoryAtRegisterOffset(SB, self.spill_offset(slot)),
            },
            // local variable: shift it below the area reserved by the allocator
            MemoryAtRegisterOffset(SB, offset) if *offset <= FIRST_LOCAL_ADDR => {
                MemoryAtRegisterOffset(SB, *offset - self.reserved_size())
            }
            MemoryAtRegister(r) => MemoryAtRegister(self.resolve_pointer(r, scratch, out)),
            MemoryAtRegisterOffset(r, offset) => {
                MemoryAtRegisterOffset(self.resolve_pointer(r, scratch, out), *offset)
            }
            MemoryAtRegisterOffsetScale(_, _, Virtual(_), _) => {
                panic!("Unsupported virtual register as scale")
            }
            MemoryAtRegisterOffsetScale(r, offset, r2, scale) => MemoryAtRegisterOffsetScale(
                self.resolve_pointer(r, scratch, out),
                *offset,
                r2.clone(),
                *scale,
            ),
            _ => operand.clone(),
        }
    }

    /// Allocate the registers of a single method, given the size of its local variables
    pub fn allocate(mut self, mut bytecode: Bytecode, locals_size: i16) -> Bytecode {
        let intervals = Self::live_intervals(&mut bytecode);
        self.assign_locations(intervals);

        // the main entry point never returns, it has no caller to preserve registers for
        let returns = bytecode.text.iter().any(|i| i.op_code == Ret);
        if !returns {
            self.saved_regs.clear();
        }
        let frame_size = (self.reserved_size() + locals_size) as i32;

        let mut out = Bytecode::new();
        out.data = bytecode.data;
        for (idx, mut instr) in bytecode.text.into_iter().enumerate() {
            if let Some(label) = instr.label.take() {
                out.set_label_next(label);
            }
            if idx == 0 && frame_size > 0 {
                out.emit(
                    Sub(RegisterValue(SP), ImmediateValue(frame_size)),
                    Some("reserve stack frame"),
                );
                for (i, r) in self.saved_regs.iter().enumerate() {
                    out.emit(
                        Mov(
                            MemoryAtRegisterOffset(SB, self.saved_reg_offset(i)),
                            RegisterValue(GP(*r)),
                        ),
                        Some("save callee-based register"),
                    );
                }
            }
            if instr.op_code == Ret && frame_size > 0 {
                for (i, r) in self.saved_regs.iter().enumerate() {
                    out.emit(
                        Mov(
                            RegisterValue(GP(*r)),
                            MemoryAtRegisterOffset(SB, self.saved_reg_offset(i)),
                        ),
                        Some("restore callee-based register"),
                    );
                }
                out.emit(
                    Add(RegisterValue(SP), ImmediateValue(frame_size)),
                    Some("release stack frame"),
                );
            }
            for (i, operand) in operands_mut(&mut instr.op_code).into_iter().enumerate() {
                *operand = self.resolve_operand(operand, i, &mut out);
            }
            out.emit(instr.op_code, instr.descr.as_deref());
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn reg(i: usize) -> Operand {
        RegisterValue(Virtual(i))
    }

    fn allocate(bytecode: Bytecode, max_phys_registers: usize) -> String {
        LinearScanAllocator::new(max_phys_registers)
            .allocate(bytecode, 4)
            .print_text_assembly("test")
            .lines()
            .skip(3)
            .map(|l| l.split(';').next().unwrap().trim())
            .map(|l| l.split_whitespace().collect::<Vec<_>>().join(" "))
            .collect::<Vec<_>>()
            .join("\n")
    }

    #[test]
    fn test_registers_are_reused_when_dead() {
        let mut bytecode = Bytecode::new();
        for i in 0..50 {
            bytecode.emit(Mov(reg(i), ImmediateValue(i as i32)), None);
            bytecode.emit(Push(reg(i)), None);
        }
        let mut allocator = LinearScanAllocator::new(16);
        allocator.assign_locations(LinearScanAllocator::live_intervals(&mut bytecode));
        assert_eq!(allocator.spill_count, 0);
        assert_eq!(allocator.saved_regs, vec![0]);
    }

    #[test]
    fn test_spill_and_frame_layout() {
        let mut bytecode = Bytecode::new();
        bytecode.set_label_next(Label::from("f"));
        bytecode.emit(Mov(reg(1), ImmediateValue(1)), None);
        bytecode.emit(Mov(reg(2), ImmediateValue(2)), None);
        bytecode.emit(Mov(MemoryAtRegisterOffset(SB, -8), reg(2)), None);
        bytecode.emit(Mov(MemoryAtRegisterOffset(SB, 4), reg(2)), None);
        bytecode.emit(Mov(MemoryAtRegister(Virtual(1)), ImmediateValue(3)), None);
        bytecode.emit(Ret, None);
        // a single allocatable register: #1 lives longer so it is spilled
        assert_eq!(
            allocate(bytecode, 3),
            "\
f:
sub sp, 12
mov [sb - 8], r0
mov [sb - 12], 1
mov r0, 2
mov [sb - 16], r0
mov [sb + 4], r0
mov r1, [sb - 12]
mov [r1], 3
mov r0, [sb - 8]
add sp, 12
ret"
        );
    }

    #[test]
    fn test_register_stays_reserved_during_whole_loop() {
        let mut bytecode = Bytecode::new();
        bytecode.emit(Mov(reg(1), ImmediateValue(1)), None);
        bytecode.set_label_next(Label::from("loop"));
        bytecode.emit(Push(reg(1)), None);
        bytecode.emit(Mov(reg(2), ImmediateValue(2)), None); // must not reuse the register of #1
        bytecode.emit(Jmp(Label::from("loop")), None);
        let mut allocator = LinearScanAllocator::new(16);
        allocator.assign_locations(LinearScanAllocator::live_intervals(&mut bytecode));
        assert_ne!(allocator.locations[&1], allocator.locations[&2]);
    }
}
