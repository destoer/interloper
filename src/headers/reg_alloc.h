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
    AllocationSection stack_alloc = {};

    // how much of each type of var is there at the moment?
    AllocationSection size_count = {};

    // what is the total amount of space that this functions stack requires!
    u32 stack_size = 0;

    Array<RegSlot> pending_allocation;

    b32 print = false;
};

struct LocalRegisterFile
{
    // what registers are we currently allowed to use?
    u64 free_set = 0;
};

struct LiveRange
{
    u32 start = U32_MAX;
    u32 end = 0;
};

struct RegisterFile
{
    reg_type type = reg_type::gpr;

    // what registers have we used total for this function?
    u64 used_set = 0;

    // what is the default set of register that are free?
    u64 free_set_full = 0;

    // how many registers do we have free max
    u32 max_colours = 0;

    // What registers are saved by the current function?
    u64 saved_set = 0;

    // NOTE: This should only be used by the stack allocator in place.
    LocalRegisterFile local;

    std::array<Array<LiveRange>,MACHINE_REG_SIZE> held_range;
};

struct GraphAlloc
{
    arch_target arch = arch_target::x86_64_t;

    // allocation info of locals for current function
    // NOTE: this is owned by the func and we dont have to free it
    RegTable local;
    SymbolTable* table = nullptr;

    RegisterFile gpr;
    RegisterFile fpr;

    StackAlloc stack_alloc;

    b32 stack_only = false;
    b32 debug = false;

    b32 print = false;

    IrRegSpanStorage ir_reg_span_storage;
    IrRegSpan ir_reg = make_ir_reg_span(ir_reg_span_storage);

    LoweredRegSpanStorage lowered_reg_span_storage{};
    LoweredRegSpan lowered_reg = make_lowered_reg_span(lowered_reg_span_storage);
};

Reg& reg_from_slot(GraphAlloc& alloc, LocalSlot slot);
Reg& reg_from_slot(GraphAlloc& alloc, RegSlot slot);
