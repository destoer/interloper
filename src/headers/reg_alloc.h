#pragma once

// TODO: we need to handle 16 byte alignment
// if we need to call external functions or use sse


struct StackAlloc
{
    Array<ArrayAllocation> array_allocation;

    // how much has our stack been screwed up by function calls etc
    // so how much do we need to offset accesses to variables
    u32 stack_offset = 0;

    // where does each section for alloc start?
    std::array<u32,GPR_ALLOCATION_SECTIONS> stack_alloc{};

    // how much of each type of var is there at the moment?
    std::array<u32,GPR_ALLOCATION_SECTIONS> size_count{};

    // what is the total amount of space that this functions stack requires!
    u32 stack_size = 0;

    Array<RegSlot> pending_allocation;

    b32 print = false;
};


struct RegisterFile
{
    // what registers have we used total for this function?
    u32 used_set = 0;

    // what registers are we allowed to use?
    u32 free_set = 0;

    // which regs are currently unusable
    u32 locked_set = 0;

    // Has this register been modified?
    u32 dirty = 0;

    // What registers are saved by the current function?
    u32 saved_set = 0;

    // What slot is being used by a register?
    std::array<RegSlot,MACHINE_REG_SIZE> allocated{};
};

// http://web.cs.ucla.edu/~palsberg/course/cs132/linearscan.pdf
struct LinearAlloc
{
    arch_target arch = arch_target::x86_64_t;

    // what instruction are we on?
    u32 pc = 0;

    // allocation info of locals for current function
    // NOTE: this is owned by the func and we dont have to free it
    RegTable local;
    SymbolTable* table = nullptr;

    b32 print = false;

    RegisterFile gpr;
    RegisterFile fpr;

    // Registers marked for expiry
    std::array<RegSlot,3> dead_slot{};
    u32 dead_count = 0;
    u32 total_misplaced = 0;

    StackAlloc stack_alloc;

    b32 stack_only = false;
    b32 debug = false;

    IrRegSpanStorage ir_reg_span_storage{};
    IrRegSpan ir_reg_span = make_ir_reg_span(ir_reg_span_storage);

    LoweredRegSpanStorage lowered_reg_span_storage{};
    LoweredRegSpan lowered_reg_span = make_lowered_reg_span(lowered_reg_span_storage);
};
