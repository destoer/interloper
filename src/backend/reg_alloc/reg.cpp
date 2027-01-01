#include <ir.h>
#include <reg_alloc.h>


void destroy_reg(Reg& ir_reg)
{
    destroy_arr(ir_reg.global_alloc);
}

u32 gpr_count(u32 size)
{
    return size / GPR_SIZE;
}

b32 is_mem_allocated(Reg& reg)
{
    return reg.flags & (STACK_ALLOCATED | GLOBALLY_ALLOCATED);
}

b32 is_mem_unallocated(Reg& reg)
{
    return !is_mem_allocated(reg);
}


b32 pending_stack_allocation(Reg& reg)
{
    return reg.flags & PENDING_STACK_ALLOCATION;
}


b32 is_stored_in_mem(Reg& reg)
{
    return reg.flags & (STORED_IN_MEM | ALIASED | SPILLED);
}

// NOTE: this only works for structs, vars, not arrays
std::pair<u32,u32> calc_var_alloc_size(u32 size)
{
    if(size > GPR_SIZE)
    {
        if((size % sizeof(u64)) == 0)
        {
            return std::pair{sizeof(u64),gpr_count(size)};
        }

        if((size % sizeof(u32)) == 0)
        {
            return std::pair{sizeof(u32),size / sizeof(u32)};
        }

        if((size % sizeof(u16)) == 0)
        {
            return std::pair{sizeof(u16),size / sizeof(u16)};
        }

        // Does not align needs to be in byte section
        return std::pair{sizeof(u8),size};
    }

    else
    {
        return std::pair{size,1};
    }       
}

void assign_reg_size(Reg& reg, u32 size)
{
    const auto [reg_size,count] = calc_var_alloc_size(size);

    reg.size = reg_size;
    reg.count = count;   
}


// NOTE: this doesn't account for external array storage
// just the type itself!
b32 resides_in_mem(const Type* type)
{
    return is_struct(type) || is_vla(type);
}

b32 is_aliased(const Reg& reg)
{
    return reg.flags & ALIASED;
}

b32 is_spilled(const Reg& reg)
{
    return reg.flags & (ALIASED | SPILLED);
}

b32 stored_in_mem(const Reg& reg)
{
    return reg.flags & STORED_IN_MEM;
}

b32 is_signed(const Reg& reg)
{
    return reg.flags & SIGNED_FLAG;
}

b32 is_global(const Reg& reg)
{
    return reg.segment == reg_segment::global || reg.segment == reg_segment::constant;
}

b32 is_local(const Reg& reg)
{
    return !is_global(reg);  
}

b32 is_stack_arg(const Reg& reg)
{
    return reg.flags & STACK_ARG;
}


reg_type spec_rtype(spec_reg reg)
{
    return reg == spec_reg::rv_fpr? reg_type::fpr : reg_type::gpr;
}

reg_type ir_rtype(const Reg& ir_reg)
{
    return (ir_reg.flags & REG_FLOAT)? reg_type::fpr : reg_type::gpr;
}

b32 is_special_reg(RegSlot slot)
{
    return slot.kind == reg_kind::spec;
}

b32 is_special_reg(RegSlot slot, spec_reg reg)
{
    return slot.kind == reg_kind::spec && slot.spec == reg;
}

b32 is_null_reg(RegSlot slot)
{
    return is_special_reg(slot,spec_reg::null);
}

b32 is_var(RegSlot slot)
{
    return !is_special_reg(slot);
}

Reg make_reg(Interloper& itl, const RegSlot& slot, const Type* type, u32 flags)
{
    Reg reg;
    reg.flags = flags;

    reg.reg_slot = slot;
    u32 size = type_size(itl,type);

    // Make sure tmp's are atleast gpr sized
    if(flags & REG_TMP)
    {
        size = size < GPR_SIZE?  GPR_SIZE : size;
    }

    assign_reg_size(reg,size);

    const b32 sign = is_signed(type);

    if(sign)
    {
        reg.flags |= SIGNED_FLAG;
    }

    const b32 in_mem = resides_in_mem(type);

    if(in_mem)
    {
        reg.flags |= STORED_IN_MEM;
    }

    // store if this reg is const for opt purposes
    if(is_const(type))
    {
        reg.flags |= CONST;
    }

    if(is_float(type))
    {
        reg.flags |= REG_FLOAT;
    }

    return reg;
}

Reg make_reg(const RegSlot& slot, u32 size, u32 flags)
{
    Reg reg;
    reg.reg_slot = slot;

    assign_reg_size(reg,size);
    reg.flags = flags;

    return reg;
}


void print(const Reg& reg)
{
    static constexpr std::array KIND_NAMES = {"local","global","constant","tmp"};
    const auto reg_slot = reg.reg_slot;
    printf("kind: %s\n",KIND_NAMES[static_cast<u32>(reg_slot.kind)]);
    printf("slot: 0x%x\n",reg_slot.kind == reg_kind::local? reg_slot.local.handle : reg_slot.global.handle);

    printf("size: %d\n",reg.size);
    printf("count: %d\n",reg.count);

    printf("offset: 0x%x\n",reg.offset);

    for(auto& alloc: reg.global_alloc)
    {
        printf("global reg[%x,%x]: r%x\n",alloc.start,alloc.end,alloc.reg);
    }
}


void print_regm(const RegSet& set);

void print_reg_name_internal(const Reg& reg,SymbolTable& table)
{   
    if(!is_valid_slot(reg.sym_slot))
    {
        const auto reg_slot = reg.reg_slot;
        printf("t%d",reg.reg_slot.kind == reg_kind::local? reg_slot.local.handle : reg_slot.global.handle);
    }

    else
    {
        auto& sym = sym_from_slot(table,reg.sym_slot);
        printf("%s",sym.name.buf);
    }
}


const char* spec_reg_name(spec_reg reg)
{
    return SPECIAL_REG_NAMES[static_cast<u32>(reg) - SPECIAL_REG_START];    
}



struct AbiInfo
{
    lowered_reg_t gpr_rv;
    lowered_reg_t fpr_rv;
    lowered_reg_t sp;
    lowered_reg_t fp;

    std::array<lowered_reg_t,MACHINE_REG_SIZE> gpr_arg;
    lowered_reg_t gpr_arg_count;
    
    u64 caller_saved_gpr_set = 0;
    u64 caller_saved_fpr_set = 0;

    std::span<const char* const> gpr_name;
    std::span<const char* const> fpr_name;
};


constexpr u64 make_flags() 
{
    return 0;
}

template <typename ...Params>
constexpr u64 make_flags(u32 flag, Params... flags)
{
    return (1 << flag) | make_flags(flags...);
}

static constexpr std::array ABI_INFO = std::to_array<AbiInfo>(
{
    // arch_target::x86_64_t
    {
        .gpr_rv=x86_gpr::rax,
        .fpr_rv=x86_fpr::xmm0,
        .sp=x86_gpr::rsp,
        .fp=x86_gpr::rbp,
        .gpr_arg={x86_gpr::rdi, x86_gpr::rsi, x86_gpr::rdx, x86_gpr::rcx, x86_gpr::r8, x86_gpr::r9},
        .gpr_arg_count=6,
        .caller_saved_gpr_set=make_flags(x86_gpr::rax,x86_gpr::rdi, x86_gpr::rsi, x86_gpr::rdx, x86_gpr::rcx, x86_gpr::r8, x86_gpr::r9),
        .caller_saved_fpr_set=make_flags(x86_fpr::xmm0),
        .gpr_name = X86_GPR_NAMES,
        .fpr_name = X86_FPR_NAMES,
    }, 
});

// TODO: This should not just be down to arch
const AbiInfo& get_abi_info(arch_target arch)
{
    return ABI_INFO[static_cast<u32>(arch)];
}

const char* error_reg_name(lowered_reg_t reg)
{
    if(reg == REG_FREE)
    {
        return "Free";
    }

    return "ERROR";
}

const char* gpr_name(arch_target arch, lowered_reg_t reg)
{
    auto& abi = get_abi_info(arch);

    if(reg < abi.gpr_name.size())
    {
        return abi.gpr_name[reg];
    }

    return error_reg_name(reg);
}

const char* fpr_name(arch_target arch, lowered_reg_t reg)
{
    auto& abi = get_abi_info(arch);

    if(reg < abi.fpr_name.size())
    {
        return abi.fpr_name[reg];
    }

    return error_reg_name(reg);
}

const char* reg_name(arch_target arch, reg_type type, lowered_reg_t reg)
{
    switch(type)
    {
        case reg_type::gpr: return gpr_name(arch,reg);
        case reg_type::fpr: return fpr_name(arch,reg);
    }

    unreachable();
}

const char* reg_name(arch_target arch, LoweredReg lower)
{
    return reg_name(arch,lower.type,lower.reg);
}


const char* reg_name(arch_target arch, const Reg& ir_reg, lowered_reg_t reg)
{
    return reg_name(arch,ir_rtype(ir_reg),reg);
}


void print_reg_name(GraphAlloc& alloc, RegSlot slot)
{
    switch(slot.kind)
    {
        case reg_kind::spec:
        {
            printf("%s",spec_reg_name(slot.spec));
            break;
        }

        case reg_kind::local:
        case reg_kind::global:
        {
            const auto &reg = reg_from_slot(*alloc.table,alloc.local,slot);
            print_reg_name_internal(reg,*alloc.table);
            break;
        }
    }
}

// Base case just print the string
void log_reg([[maybe_unused]] GraphAlloc& alloc, const String& fmt)
{
    printf("%s",fmt.buf);
}

template <typename Param>
void log_reg_specifier(GraphAlloc& alloc, const Param& parameter)
{
    // TODO: Is there a way to avoid repeating this, with the ITL template
    // i.e an internal function that we can continue the chain on
    if constexpr(std::is_integral_v<Param>)
    {
        if constexpr(sizeof(Param) > sizeof(u32))
        {
            printf("0x%lx",parameter);
        }

        else
        {
            printf("0x%x",parameter);
        }
    }

    else if constexpr(std::is_convertible_v<Param,const char*>)
    {
        printf("%s",parameter);
    }

    else if constexpr(std::is_same_v<Param,RegSlot>)
    {
        print_reg_name(alloc,parameter);
    }

    else if constexpr(std::is_same_v<Param,LocalSlot>)
    {
        print_reg_name(alloc,RegSlot(parameter));
    }

    else if constexpr(std::is_same_v<Param,spec_reg>)
    {
        printf("%s",spec_reg_name(parameter));
    }

    else if constexpr(std::is_same_v<Param,RegSet>)
    {
        print_regm(alloc.arch,parameter);
    }

    else
    {
        static_assert(false);
    }
}

template <typename Param, typename ...Params>
void log_reg(GraphAlloc& alloc, const String& fmt, const Param& parameter, Params... parameters)
{
    if(!alloc.print)
    {
        return;
    }

    size_t i = 0;
    for(i = 0; i < fmt.size; i++)
    {
        // NOTE: We rely on the null term here for peeking to be legal.
        if(fmt[i] == '{' && fmt[i + 1] == '}')
        {
            log_reg_specifier(alloc, parameter);
            i += 2;
            break;
        }

        else
        {
            putchar(fmt[i]);
        }
    }

    // Recursive on the next arg
    if(i != fmt.size)
    {
        String copy = string_offset(fmt,i);
        log_reg(alloc, copy, parameters...);
    }
}

template <typename ...Params>
void logln_reg(GraphAlloc& alloc, const String& fmt, Params... parameters)
{
    if(!alloc.print)
    {
        return;
    }

    log_reg(alloc,fmt,std::forward<Params>(parameters)...);
    putchar('\n');
}

template <typename ...Params>
[[noreturn]]
void panic_reg(GraphAlloc& alloc, const String& fmt, Params... parameters)
{
    // Override the print for this case
    alloc.print = true;
    log_reg(alloc,fmt,std::forward<Params>(parameters)...);
    putchar('\n');
    exit(1);
}

template <typename ...Params>
void panic_reg_cond(bool cond, GraphAlloc& alloc, const String& fmt, Params... parameters)
{
    if(!cond)
    {
        return;
    }

    panic_reg(alloc,fmt,std::forward<Params>(parameters)...);
}

lowered_reg_t find_allocation(GraphAlloc& alloc, const Reg& reg, OpcodeNode* node)
{
    const auto pc = node->value.pc;

    for(const auto& alloc: reg.global_alloc)
    {
        if(in_range(pc,alloc.start,alloc.end))
        {
            return alloc.reg;
        }
    }

    panic_reg(alloc,"Cannot find allocation for register {}",reg.reg_slot);
}


RegSlot add_untyped_local_reg(Function& func, u32 size, u32 flags)
{
    const LocalSlot tmp_slot = {count(func.local.registers)};
    const auto reg_slot = RegSlot(tmp_slot);

    const auto reg = make_reg(reg_slot,size,flags | REG_TMP);
    push_var(func.local.registers,reg);

    return reg_slot;
}

RegSlot copy_reg_unaliased(Function& func, const Reg& reg)
{
    const u32 copy_mask = REG_FLOAT | SIGNED_FLAG | CONST;

    return add_untyped_local_reg(func,reg.size * reg.count, reg.flags & copy_mask);
}

RegSlot new_tmp(Function& func, u32 size)
{
    return add_untyped_local_reg(func,size,0);
}

RegSlot new_struct(Function& func, u32 size)
{
    return add_untyped_local_reg(func,size,STORED_IN_MEM);
}

RegSlot new_float(Function& func)
{
    return add_untyped_local_reg(func,sizeof(f64),REG_FLOAT);
}

RegSlot new_max_tmp(Function& func,reg_type rtype)
{
    return rtype == reg_type::fpr? new_float(func) : new_tmp(func,GPR_SIZE);
}

RegSlot new_tmp_ptr(Function &func)
{
    return new_tmp(func,GPR_SIZE);
}

TypedReg new_typed_tmp(Interloper& itl,Function& func, Type* type)
{
    const LocalSlot tmp_slot = {count(func.local.registers)};
    const auto reg_slot = RegSlot(tmp_slot);

    auto reg = make_reg(itl,reg_slot,type,REG_TMP);

    push_var(func.local.registers,reg);

    return TypedReg { .slot=reg_slot, .type=type };    
}

bool is_local_reg(const Reg &reg)
{
    return !is_aliased(reg) && is_local(reg) && !stored_in_mem(reg);
}


lowered_reg_t arch_sp(arch_target arch)
{
    const auto info = get_abi_info(arch);

    return info.sp;
}

lowered_reg_t arch_fp(arch_target arch)
{
    const auto& info = get_abi_info(arch);

    return info.fp;
}

lowered_reg_t arch_rv(arch_target arch)
{
    const auto info = get_abi_info(arch);

    return info.gpr_rv;
}

lowered_reg_t arch_frv(arch_target arch)
{
    const auto info = get_abi_info(arch);

    return info.fpr_rv;
}


lowered_reg_t special_reg_to_reg(arch_target arch,spec_reg spec)
{
    auto& abi = get_abi_info(arch);

    switch(spec)
    {
        case spec_reg::sp: return abi.sp;
        
        case spec_reg::rv_gpr: return abi.gpr_rv;
        case spec_reg::rv_fpr: return abi.fpr_rv;
        
        case spec_reg::rax: return x86_gpr::rax;
        case spec_reg::rcx: return x86_gpr::rcx;
        case spec_reg::rdx: return x86_gpr::rdx;
        case spec_reg::rdi: return x86_gpr::rdi; 
        case spec_reg::rsi: return x86_gpr::rsi; 
        case spec_reg::r8: return x86_gpr::r8;
        case spec_reg::r9: return x86_gpr::r9;
        case spec_reg::r10: return x86_gpr::r10;
        case spec_reg::r11: return x86_gpr::r11;

        case spec_reg::const_seg: return static_cast<u32>(spec_reg::const_seg);
        case spec_reg::null: return static_cast<u32>(spec_reg::null);

        case spec_reg::a1:
        case spec_reg::a2:
        case spec_reg::a3:
        case spec_reg::a4:
        case spec_reg::a5:
        case spec_reg::a6:
        {
            const auto arg = static_cast<u32>(spec) - static_cast<u32>(spec_reg::a1);
            return abi.gpr_arg[arg];
        }

        default: crash_and_burn("unhandled special reg %x\n",static_cast<u32>(spec)); 
    }
    
    unreachable();
}

spec_reg return_reg_from_type(const Type* type)
{
    if(is_float(type))
    {
        return spec_reg::rv_fpr;
    }

    else if(is_struct(type) || is_array(type))
    {
        return spec_reg::rv_struct;
    }

    else
    {
        return spec_reg::rv_gpr;
    }
}

std::pair<LoweredReg,u32> reg_offset(Interloper& itl,const Reg& ir_reg, u32 stack_offset)
{
    switch(ir_reg.segment)
    {
        case reg_segment::local:
        {
            const auto SP = LoweredReg(arch_sp(itl.arch),reg_type::gpr);

            const u32 offset = ir_reg.offset + stack_offset;
            return std::pair{SP,offset};
        }

        case reg_segment::constant:
        {
            const u32 handle = ir_reg.offset;

            const PoolSlot pool_slot = pool_slot_from_idx(handle);
            auto& section = pool_section_from_slot(itl.const_pool,pool_slot);

            const auto CONST_SEG = LoweredReg(static_cast<u32>(spec_reg::const_seg),reg_type::gpr);
            return std::pair{CONST_SEG,section.offset};
        }

        case reg_segment::global:
        {
            const auto GLOBAL_SEG = LoweredReg(static_cast<u32>(spec_reg::global_seg),reg_type::gpr);
            return std::pair{GLOBAL_SEG,ir_reg.offset};
        }
    }

    unreachable();
}


LocalRegSet make_local_reg_set(const RegTable& local)
{
    LocalRegSet reg_set;
    reg_set.bit_set = make_bit_set(count(local.registers));

    return reg_set;
}


void clear_local_reg_set(LocalRegSet& reg_set)
{
    memset(&reg_set.bit_set.set[0],0,reg_set.bit_set.set.size);
}

void destroy_local_reg_set(LocalRegSet& reg_set)
{
    destroy_bit_set(reg_set.bit_set);
}

bool contains(const LocalRegSet& reg_set, LocalSlot local)
{
    return test_bit_set(reg_set.bit_set,local.handle);
}

bool contains(const LocalRegSet& reg_set, RegSlot slot)
{
    return slot.kind == reg_kind::local && test_bit_set(reg_set.bit_set,slot.local.handle);
}


void add(LocalRegSet& reg_set, LocalSlot local)
{
    set_bit_set(reg_set.bit_set,local.handle);
}