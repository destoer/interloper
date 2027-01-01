#pragma once
enum class slot_type
{
    symbol,
    local,
    global,
    spec,
    label,
    block,
    pool,
    func,
};

static constexpr u32 INVALID_HANDLE = 0xffff'ffff;

template<slot_type type>
struct Slot
{
    u32 handle;
};

using SymSlot = Slot<slot_type::symbol>;
using LocalSlot = Slot<slot_type::local>;
using GlobalSlot = Slot<slot_type::global>;
using LabelSlot = Slot<slot_type::label>;
using BlockSlot = Slot<slot_type::block>;
using PoolSlot = Slot<slot_type::pool>;

using lowered_reg_t = u32;


template<slot_type T>
b32 is_valid_slot(Slot<T> slot)
{
    return slot.handle != INVALID_HANDLE;
}

inline u32 u32_hash_func(u32 size, u32 v)
{
    // TODO: impl a better integer hash func
    const u32 hash = v;
    const u32 slot = hash & (size - 1); 

    return slot;
}


template<slot_type type>
u32 hash_slot(u32 size, Slot<type> v)
{
    return u32_hash_func(size,v.handle);
}

SymSlot sym_from_idx(u32 idx)
{
    return {idx};
}

template<slot_type type>
b32 operator==(const Slot<type> v1,const Slot<type> v2)
{
    return v1.handle == v2.handle;
}


enum class reg_type
{
    fpr,
    gpr,
};

enum class reg_kind
{
    global,
    local,
    spec,
};

enum class reg_arg_kind
{
    src,
    dst,
    dst_src
};

bool is_arg_dst(reg_arg_kind kind) 
{
    return kind == reg_arg_kind::dst || kind == reg_arg_kind::dst_src;
}


bool is_arg_src(reg_arg_kind kind) 
{
    return kind == reg_arg_kind::src || kind == reg_arg_kind::dst_src;
}


enum class reg_segment
{
    local,
    constant,
    global,
};

static constexpr u32 NON_ARG = 0xffffffff;

static constexpr u32 LOCATION_GLOBAL = 0xfffffffe;
static constexpr u32 SPECIAL_REG_START = 0x7000'0000;

// These constants are large so they cant be confused with any legitimate register
// NOTE: Only the following instructions are allowed to hold this
/*
    directives
    load/store (segment and sp only)
    mov
    x86_fixed
*/
enum class spec_reg
{
    // generic
    sp = SPECIAL_REG_START,
    pc = SPECIAL_REG_START + 1,
    rv_gpr = SPECIAL_REG_START + 2,
    rv_fpr = SPECIAL_REG_START + 3,

    // x86
    rax = SPECIAL_REG_START + 4,
    rcx = SPECIAL_REG_START + 5,
    rdx = SPECIAL_REG_START + 6,
    rdi = SPECIAL_REG_START + 7,
    rsi = SPECIAL_REG_START + 8,

    r8 = SPECIAL_REG_START + 9,
    r9 = SPECIAL_REG_START + 10,
    r10 = SPECIAL_REG_START + 11,
    r11 = SPECIAL_REG_START + 12,

    // Return that requires a memory copy
    rv_struct = SPECIAL_REG_START + 13,

    // dont perform any moves
    null = SPECIAL_REG_START + 14,

    const_seg = SPECIAL_REG_START + 15,
    global_seg = SPECIAL_REG_START + 16,

    // args
    a1 = SPECIAL_REG_START + 17,
    a2 = SPECIAL_REG_START + 18,
    a3 = SPECIAL_REG_START + 19,
    a4 = SPECIAL_REG_START + 20,
    a5 = SPECIAL_REG_START + 21,
    a6 = SPECIAL_REG_START + 22,
};

inline b32 spec_reg_is_gpr(spec_reg reg)
{
    return reg >= spec_reg::rv_gpr && reg <= spec_reg::r10;
}

static constexpr u32 SPECIAL_REG_SIZE = (static_cast<u32>(spec_reg::a6) - SPECIAL_REG_START) + 1;
static constexpr u32 SPECIAL_REG_END = (SPECIAL_REG_START + SPECIAL_REG_SIZE) - 1;


static constexpr u32 SPECIAL_REG_ARG_START = static_cast<u32>(spec_reg::a1);


static constexpr std::array<const char*,SPECIAL_REG_SIZE> SPECIAL_REG_NAMES = 
{
    "sp",
    "pc",
    "rv_gpr",
    "rv_fpr",

    "rax",
    "rcx",
    "rdx",
    "rdi",
    "rsi",

    "r8",
    "r9",
    "r10",
    "r11",

    "rv_struct",
    "null_slot",

    "const",
    "global",

    "a1",
    "a2",
    "a3",
    "a4",
    "a5",
    "a6",
};


inline b32 is_raw_special_reg(lowered_reg_t reg)
{
    return reg >= SPECIAL_REG_START && reg <= SPECIAL_REG_END;
}

struct RegSet
{
    explicit RegSet(u64 set, reg_type type)
    {
        this->set = set;
        this->type = type;
    }

    u64 set;
    reg_type type;
};

struct RegSlot
{
    RegSlot() = default;

    explicit RegSlot(LocalSlot local) : local(local), kind(reg_kind::local) {}
    explicit RegSlot(GlobalSlot global) : global(global), kind(reg_kind::global) {}
    explicit RegSlot(spec_reg spec) : spec(spec), kind(reg_kind::spec) {}

    union 
    {
        LocalSlot local;
        GlobalSlot global;
        spec_reg spec;
    };

    reg_kind kind;
};

inline bool operator == (const RegSlot& v1, const RegSlot &v2)
{
    if(v1.kind != v2.kind)
    {
        return false;
    }

    switch(v1.kind)
    {
        case reg_kind::local: return v1.local == v2.local;
        case reg_kind::global: return v1.global == v2.global;
        case reg_kind::spec: return v1.spec == v2.spec;
    }

    unreachable();
}

static constexpr u32 MAX_OPCODE_REGS = 8;

struct IrRegSpanStorage
{
    std::array<RegSlot,MAX_OPCODE_REGS> src = {};
    std::array<RegSlot,MAX_OPCODE_REGS> dst = {};
    std::array<RegSlot,MAX_OPCODE_REGS> dst_src = {};
};

struct IrRegSpan
{
    Span<RegSlot> dst;
    Span<RegSlot> src;
    Span<RegSlot> dst_src;
};



struct ConstIrRegSpan
{
    explicit ConstIrRegSpan(const IrRegSpan& span)
    {   
        dst = make_const_span(span.dst,0,span.dst.size);
        src = make_const_span(span.src,0,span.src.size);
        dst_src = make_const_span(span.dst_src,0,span.dst_src.size);
    }

    ConstIrRegSpan()
    = default;

    ConstSpan<RegSlot> dst{};
    ConstSpan<RegSlot> src{};
    ConstSpan<RegSlot> dst_src{};
};

IrRegSpan make_ir_reg_span(IrRegSpanStorage& storage)
{
    IrRegSpan regs;
    regs.dst = make_span(storage.dst);
    regs.src = make_span(storage.src);
    regs.dst_src = make_span(storage.dst_src);

    return regs;
}


struct LoweredReg
{
    LoweredReg() = default;

    explicit LoweredReg(lowered_reg_t reg, reg_type type)
    {
        this->reg = reg;
        this->type = type;
    }

    lowered_reg_t reg = 0;
    reg_type type = reg_type::gpr;
};

inline bool operator == (const LoweredReg& v1, const LoweredReg &v2)
{
    return v1.type == v2.type && v1.reg == v2.reg;
}

struct LoweredRegSpanStorage
{
    std::array<LoweredReg,MAX_OPCODE_REGS> src;
    std::array<LoweredReg,MAX_OPCODE_REGS> dst;
    std::array<LoweredReg,MAX_OPCODE_REGS> dst_src;
};


struct LoweredRegSpan
{
    Span<LoweredReg> dst;
    Span<LoweredReg> src;
    Span<LoweredReg> dst_src; 
};

LoweredRegSpan make_lowered_reg_span(LoweredRegSpanStorage& storage)
{
    LoweredRegSpan regs;
    regs.dst = make_span(storage.dst);
    regs.src = make_span(storage.src);
    regs.dst_src = make_span(storage.dst_src);

    return regs;
}

struct ConstLoweredRegSpan
{
    explicit ConstLoweredRegSpan(const LoweredRegSpan& span)
    {   
        dst = ConstSpan(span.dst);
        src = ConstSpan(span.src);
        dst_src = ConstSpan(span.dst_src);
    }

    ConstLoweredRegSpan() = default;

    ConstSpan<LoweredReg> dst{};
    ConstSpan<LoweredReg> src{};
    ConstSpan<LoweredReg> dst_src{};
};



struct Addr
{
    RegSlot base = RegSlot(spec_reg::null);
    RegSlot index = RegSlot(spec_reg::null);
    u32 scale = 1;
    u32 offset = 0;
};

struct LoweredAddr
{
    LoweredReg base;
    LoweredReg index;
    u32 scale = 1;
    u32 offset = 0;

    // Copy for struct addrs
    RegSlot base_ir = RegSlot(spec_reg::null);
};

// Subtyped for passing to emitters to ensure context is correct.
struct PointerAddr
{
    Addr addr;
};

struct StructAddr
{
    Addr addr;
};

struct AddrSlot
{
    Addr addr;

    // slot is not a pointer and refers to an actual variable
    b32 struct_addr = false;
};

enum class cmp_sign_op
{
    ult,
    ule,
    ugt,
    uge,   
    
    slt,
    sle,
    sgt,
    sge,  

    eq,
    ne, 
};

static constexpr std::array CMP_SIGN_INVERSE =
{
    cmp_sign_op::uge, // ult
    cmp_sign_op::ugt, // ule
    cmp_sign_op::ule, // ugt
    cmp_sign_op::ult, // uge   

    cmp_sign_op::sge, // slt
    cmp_sign_op::sgt, // sle
    cmp_sign_op::sle, // sgt
    cmp_sign_op::slt, // sge  

    cmp_sign_op::ne, // eq
    cmp_sign_op::eq, // ne     
};

static constexpr u32 CMP_SIGN_OP_SIZE = 10;

static constexpr std::array<const char*,CMP_SIGN_OP_SIZE> CMP_SIGN_NAMES = 
{
    "cmpult",
    "cmpule",
    "cmpugt",
    "cmpuge",

    "cmpslt",
    "cmpsle",
    "cmpsgt",
    "cmpsge",

    "cmpeqz",
    "cmpnez"
};

static constexpr std::array<const char*,CMP_SIGN_OP_SIZE> SET_FROM_GPR_NAMES = 
{
    "setult",
    "setule",
    "setugt",
    "setuge",
    "setslt",
    "setsle",
    "setsgt",
    "setsge",
    "seteqz",
    "setnez"
};

static constexpr std::array<const char*,CMP_SIGN_OP_SIZE> BRANCH_CMP_NAMES =
{
    "bult",
    "bule",
    "bugt",
    "buge",   
    
    "bslt",
    "bsle",
    "bsgt",
    "bsge",  

    "beq",
    "bne",     
};

enum class comparison_op
{
    lt,
    le,
    gt,
    ge,

    eq,
    ne,
};

static constexpr u32 CMP_OP_SIZE = 6;

static constexpr std::array<const char*,CMP_OP_SIZE> CMP_NAMES = 
{
    "<",
    "<=",
    ">",
    ">=",

    "==",
    "!="
};

static constexpr std::array<const char*,CMP_OP_SIZE> CMP_FPR_NAMES = 
{
    "cmpflt",
    "cmpfle",
    "cmpfgt",
    "cmpfge",

    "cmpfeq",
    "cmpfne"
};

static constexpr std::array<const char*, CMP_OP_SIZE> SET_FROM_FPR_NAMES = 
{
    "setflt",
    "setfle",
    "setfgt",
    "setfge",

    "setfeq",
    "setfne"
};


enum class boolean_logic_op
{
    and_t,
    or_t,
};

static constexpr std::array BOOLEAN_LOGIC_NAMES =
{
    "&&",
    "||"
};

enum class arith_unary_op
{
    add_t,
    sub_t,
    bitwise_not_t,
    logical_not_t,
};

static constexpr std::array ARITH_UNARY_NAMES =
{
    "+",
    "-",
    "~",
    "!",
};


enum class shift_type
{
    left,
    right,
};

enum class shift_op
{
    lsr,
    asr,
    lsl
};

inline shift_op shift_type_to_op(shift_type type, bool sign)
{
    switch(type)
    {
        case shift_type::right: return sign? shift_op::asr : shift_op::lsr;
        case shift_type::left: return shift_op::lsl; 
    }

    unreachable();
}

static constexpr std::array SHIFT_NAMES = 
{
    "<<",
    ">>"
};

static constexpr std::array SHIFT_OP_NAMES = 
{
    "lsr",
    "asr",
    "lsl"
};


static constexpr u32 ARITH_BIN_FLAG_FLOAT_ENABLED = (1 << 0);
static constexpr u32 ARITH_BIN_FLAG_BOOL_ENABLED = (1 << 1);
static constexpr u32 ARITH_BIN_IMM_SUPPORT = (1 << 2);
static constexpr u32 ARITH_BIN_COMMUTATIVE = (1 << 3);

enum class arith_bin_type
{
    add_t,
    sub_t,
    mul_t,
    div_t,
    mod_t,
    xor_t,
    and_t,
    or_t,
};

enum class arith_bin_op
{
    add_t,
    sub_t,
    mul_t,
    umod_t,
    smod_t,
    sdiv_t,
    udiv_t,
    xor_t,
    and_t,
    or_t,
};

static constexpr std::array ARITH_NAMES =
{
    "add",
    "sub",
    "mul",
    "umod",
    "smod",
    "sdiv",
    "udiv",
    "xor",
    "and",
    "or"
};


static constexpr u64 ARITH_GPR_COMMUTATIVE = 
    true << 0 |
    true << 1 |
    true << 2 |
    false << 3 |
    false << 4 |
    false << 5 |
    false << 6 |
    true << 7 |
    true << 8 |
    true << 9;


enum class fpr_arith
{
    add_t,
    sub_t,
    mul_t,
    div_t
};

static constexpr u64 ARITH_FPR_COMMUTATIVE = 
    true << 0 |
    false << 1 |
    true << 2 |
    false << 3;


static constexpr std::array FPR_ARITH_NAMES =
{
    "addf",
    "subf",
    "mulf",
    "divf"
};


inline fpr_arith arith_bin_to_fpr(arith_bin_type type)
{
    assert(type <= arith_bin_type::div_t);
    return fpr_arith(static_cast<u32>(type));
}

struct ArithBinInfo
{
    u32 flags = 0;
    arith_bin_op signed_form = arith_bin_op::add_t;
    arith_bin_op unsigned_form = arith_bin_op::add_t;
};

static constexpr u32 ARITH_BIN_TYPE_SIZE = 8;

// NOLINTNEXTLINE
static const ArithBinInfo ARITH_BIN_INFO[ARITH_BIN_TYPE_SIZE] = 
{
    {.flags=ARITH_BIN_FLAG_FLOAT_ENABLED | ARITH_BIN_IMM_SUPPORT | ARITH_BIN_COMMUTATIVE,.signed_form=arith_bin_op::add_t,.unsigned_form=arith_bin_op::add_t}, 
    {.flags=ARITH_BIN_FLAG_FLOAT_ENABLED | ARITH_BIN_IMM_SUPPORT,.signed_form=arith_bin_op::sub_t,.unsigned_form=arith_bin_op::sub_t},
    {.flags=ARITH_BIN_FLAG_FLOAT_ENABLED | ARITH_BIN_IMM_SUPPORT | ARITH_BIN_COMMUTATIVE,.signed_form=arith_bin_op::mul_t,.unsigned_form=arith_bin_op::mul_t},
    {.flags=ARITH_BIN_FLAG_FLOAT_ENABLED,.signed_form=arith_bin_op::sdiv_t,.unsigned_form=arith_bin_op::udiv_t},
    {.flags=0,.signed_form=arith_bin_op::smod_t,.unsigned_form=arith_bin_op::umod_t},
    {.flags=ARITH_BIN_IMM_SUPPORT | ARITH_BIN_COMMUTATIVE,.signed_form=arith_bin_op::xor_t,.unsigned_form=arith_bin_op::xor_t},
    {.flags=ARITH_BIN_FLAG_BOOL_ENABLED | ARITH_BIN_IMM_SUPPORT | ARITH_BIN_COMMUTATIVE,.signed_form=arith_bin_op::and_t,.unsigned_form=arith_bin_op::and_t},
    {.flags=ARITH_BIN_FLAG_BOOL_ENABLED | ARITH_BIN_COMMUTATIVE,.signed_form=arith_bin_op::or_t,.unsigned_form=arith_bin_op::or_t}
};

static const std::array<const char*,ARITH_BIN_TYPE_SIZE> ARITH_BIN_NAMES =
{
    "+",
    "-",
    "*",
    "/",
    "%",
    "^",
    "&",
    "|",
};

inline arith_bin_op arith_type_to_op(arith_bin_type type, bool sign)
{
    const auto& arith_info = ARITH_BIN_INFO[static_cast<u32>(type)];
    return sign? arith_info.signed_form : arith_info.unsigned_form;
}

enum class op_group
{
    implicit,
    branch_label,
    branch_reg,
    branch_cond,
    branch_cmp,
    branch_cmp_imm,
    branch_cmp_flag,
    directive,
    mov_gpr_imm,
    mov_fpr_imm,
    arith_imm3,
    arith_imm2,
    arith_gpr3,
    arith_gpr2,
    arith_fpr3,
    arith_fpr2,
    shift_reg3,
    shift_reg2,
    lea,
    addrof,
    load,
    load_struct,
    store,
    store_struct,
    shift_imm3,
    shift_imm2,
    unary_reg2,
    unary_reg1,
    sign_extend,
    cmp_imm3,
    cmp_gpr3,
    cmp_fpr3,
    reg2_src,
    reg1_src,
    reg1_dst,
    imm2_src,
    set_from_flag_gpr,
    set_from_flag_fpr,
    x86_fixed,
};

static constexpr std::array OP_GROUP_NAMES =
{
    "implicit",
    "branch_label",
    "branch_reg",
    "branch_cond",
    "branch_cmp",
    "branch_cmp_imm",
    "branch_cmp_flag",
    "directive",
    "mov_gpr_imm",
    "mov_fpr_imm",
    "arith_imm3",
    "arith_imm2",
    "arith_gpr3",
    "arith_gpr2",
    "arith_fpr3",
    "arith_fpr2",
    "shift_reg3",
    "shift_reg2",
    "lea",
    "addrof",
    "load",
    "load_struct",
    "store",
    "store_struct",
    "shift_imm3",
    "shift_imm2",
    "unary_reg2",
    "unary_reg1",
    "sign_extend",
    "cmp_imm3",
    "cmp_gpr3",
    "cmp_fpr3",
    "reg2_src",
    "reg1_src",
    "reg1_dst",
    "imm2_src",
    "set_from_flag_gpr",
    "set_from_flag_fpr",
    "x86_fixed",    
};

enum class ir_reg_type
{
    src,
    dst,
    dst_src,
    directive,    
};

struct DirectiveReg
{
    RegSlot slot;
    ir_reg_type type;
};

struct IrRegister
{
    union
    {
        RegSlot ir;
        LoweredReg lower;
    };
};

enum class directive_operand_type
{
    // Bottom of this must match ir_reg_type
    src,
    dst,
    dst_src,
    directive_reg,
    decimal,
    imm,
    reg_set,
    pool,
    label,
    lowered_reg,
};

struct DirectiveOperand
{
    union 
    {
        f64 decimal;
        u64 imm;
        RegSet reg_set;
        RegSlot ir_reg = RegSlot(spec_reg::null);
        LabelSlot label;
        PoolSlot pool;
        LoweredReg reg;
    };

    directive_operand_type type = directive_operand_type::dst_src;
};

enum class directive_type
{
    push_arg,
    push_float_arg,
    reload_slot_to,
    spill_slot_to,
    clean_args,
    lock_reg_set,
    unlock_reg_set,
    lock_reg,
    mov_lock,
    mov_unlock,
    pool_addr,
    alloc_stack,
    alloc_slot,
    load_func_addr,
    alloc_local_array,
    alloc_global_array,
    load_const_float,
    spill,
    load,
};

static constexpr std::array DIRECTIVE_NAMES = 
{
    "push_arg",
    "push_float_arg",
    "reload_slot_to",
    "spill_slot_to",
    "clean_args",
    "lock_reg_set",
    "unlock_reg_set",
    "lock",
    "mov_lock",
    "mov_unlock",
    "pool_addr",
    "alloc_stack",
    "alloc_slot",
    "load_func_addr",
    "alloc_local_array",
    "alloc_global_array",
    "load_const_float",
    "spill",
    "load",
};

struct Directive
{
    directive_type type{};
    std::array<DirectiveOperand,MAX_OPCODE_REGS> operand;
    u32 size = 0;
};

enum class implicit_type
{
    syscall,
    ret,
    cqo,
    leave
};

static constexpr std::array IMPLICIT_NAMES = 
{
    "syscall",
    "ret",
    "cqo",
    "leave"
};

struct Implicit
{
    implicit_type type;
};



enum class branch_type
{
    call,
    branch,
};

static constexpr std::array BRANCH_NAMES = 
{
    "call",
    "b",
};

struct BranchLabel
{
    branch_type type;
    LabelSlot label;
};

struct BranchReg
{
    branch_type type;
    IrRegister src;
};

struct BranchCmp
{
    cmp_sign_op type;
    IrRegister v1;
    IrRegister v2;
    LabelSlot label;
};

struct BranchCmpImm
{
    cmp_sign_op type;
    IrRegister src;
    u64 imm;
    LabelSlot label;
};

struct BranchCmpFlag
{
    cmp_sign_op type;
    LabelSlot label;
};

enum class branch_cond_type
{
    eqz,
    nez,
};

static constexpr std::array BRANCH_COND_NAMES =
{
    "beqz",
    "bnez"
};

struct BranchCond
{
    branch_cond_type type;
    IrRegister src;
    LabelSlot label;
};

struct MovGprImm
{
    IrRegister dst;
    u64 imm;      
};

struct MovFprImm
{
    IrRegister dst;
    f64 imm;
};


template<typename op_type,const bool IS_LOAD, const bool IS_STRUCT, op_group group>
struct AddrOpcode
{
    op_type type = {};

    union
    {
        Addr addr_ir = {};
        LoweredAddr addr;
    };

    IrRegister v1 = {};    
};

enum class load_type
{
    lb,
    lh,
    lw,
    ld,

    lsb,
    lsh,
    lsw,

    lf,
};

static constexpr std::array LOAD_NAMES =
{
    "lb",
    "lh",
    "lw",
    "ld",

    "lsb",
    "lsh",
    "lsw",

    "lf",
};

static constexpr std::array LOAD_STRUCT_NAMES =
{
    "load_struct_u8",
    "load_struct_u16",
    "load_struct_u32",
    "load_struct_u64",

    "load_struct_s8",
    "load_struct_s16",
    "load_struct_s32",

    "load_struct_f64",    
};

enum class store_type
{
    sb,
    sh,
    sw,
    sd,
    
    sf,
};

const std::array STORE_NAMES = 
{
    "sb",
    "sh",
    "sw",
    "sd",

    "sf",
};


const std::array STORE_STRUCT_NAMES =
{
    "store_struct_u8",
    "store_struct_u16",
    "store_struct_u32",
    "store_struct_u64",

    "store_struct_f64",    
};


static constexpr std::array LEA_NAME =
{
    "lea"
};

static constexpr std::array ADDROF_NAME = 
{
    "addrof"
};

// Dummy type for the template
enum class take_addr_type
{
    take_addr,
};


using Load = AddrOpcode<load_type,true,false,op_group::load>;
using LoadStruct = AddrOpcode<load_type,true,true,op_group::load_struct>;

using Store = AddrOpcode<store_type,false,false,op_group::store>;
using StoreStruct = AddrOpcode<store_type,false,true,op_group::store_struct>;

using Lea = AddrOpcode<take_addr_type,true,false,op_group::lea>;
using AddrOf = AddrOpcode<take_addr_type,true,true,op_group::addrof>;

template<typename op_type, op_group group>
struct ImmThree
{
    op_type type{};

    IrRegister dst{};
    IrRegister src{};

    u64 imm = 0;
};


template<typename op_type, op_group group>
struct ImmTwoDst
{
    op_type type{};
    IrRegister dst{};

    u64 imm = 0;
};

enum class imm_two_src
{
    cmp_flags_imm
};

static constexpr std::array IMM_TWO_SRC_NAMES =
{
    "cmp_flags_imm",
};

struct ImmTwoSrc
{
    imm_two_src type{};
    IrRegister src{};

    u64 imm = 0;
};

template<typename op_type, op_group group>
struct RegThree
{
    op_type type;

    IrRegister dst;
    IrRegister v1;
    IrRegister v2;
};

template<typename op_type, op_group group>
struct RegTwoDst
{
    op_type type;

    IrRegister dst;
    IrRegister src;
};


enum class x86_fixed_type
{
	lsl,
	asr,
	lsr,
	udiv,
	sdiv,
	umod,
	smod,
};

static constexpr std::array X86_FIXED_NAMES = 
{
	"lsl_x86",
	"asr_x86",
	"lsr_x86",
	"udiv_x86",
	"sdiv_x86",
	"umod_x86",
	"smod_x86",
};

enum class reg_two_src
{
    cmp_flags_gpr,
    cmp_flags_fpr,
    test
};

static constexpr std::array REG_TWO_SRC_NAMES = 
{
    "cmp_flags",
    "cmp_flags_float",
    "test",
};


struct RegTwoSrc
{
    reg_two_src type;

    IrRegister v1;
    IrRegister v2;
};


using ShiftImm3 = ImmThree<shift_op,op_group::shift_imm3>;
using ShiftImm2 = ImmTwoDst<shift_op,op_group::shift_imm2>;
using ArithImm3 = ImmThree<arith_bin_op,op_group::arith_imm3>;
using ArithImm2 = ImmTwoDst<arith_bin_op,op_group::arith_imm2>;

using ArithGpr3 = RegThree<arith_bin_op,op_group::arith_gpr3>;
using ArithGpr2 = RegTwoDst<arith_bin_op,op_group::arith_gpr2>;
using ArithFpr3 = RegThree<fpr_arith,op_group::arith_fpr3>;
using ArithFpr2 = RegTwoDst<fpr_arith,op_group::arith_fpr2>;
using ShiftReg3 = RegThree<shift_op,op_group::shift_reg3>;
using ShiftReg2 = RegTwoDst<shift_op,op_group::shift_reg2>;

using X86Fixed = RegTwoDst<x86_fixed_type,op_group::x86_fixed>;


using CmpGpr3 = RegThree<cmp_sign_op,op_group::cmp_gpr3>;
using CmpFpr3 = RegThree<comparison_op,op_group::cmp_fpr3>;
using CmpImm3 = ImmThree<cmp_sign_op,op_group::cmp_imm3>;

enum class unary_reg2_op
{
    mov_gpr_reg,
    mov_fpr_reg,
    bitwise_not,
    cvt_if,
    cvt_fi
};

static constexpr std::array UNARY_REG_TWO_NAMES = 
{
    "mov",
    "movf",
    "not",
    "cvtif",
    "cvtfi"
};

enum class unary_reg1_op
{
    bitwise_not,
};

static constexpr std::array UNARY_REG_ONE_NAMES =
{
    "not",
};

enum class sign_extend_op
{
    sxb,
    sxh,
    sxw
};

static constexpr std::array SIGN_EXTEND_NAMES = 
{
    "sxb",
    "sxh",
    "sxw"
};

template<typename op_type,op_group group>
struct UnaryReg2
{
    op_type type{};
    IrRegister dst{};
    IrRegister src{};
};


template<typename op_type, op_group group>
struct UnaryReg1
{
    op_type type{};
    IrRegister dst{};
};

enum class reg1_src_type
{
    push
};

static constexpr std::array REG_ONE_SRC_NAMES = 
{
    "push",
};

struct RegOneSrc
{
    reg1_src_type type;
    IrRegister src;
};

enum class reg1_dst_type
{
    pop
};

static constexpr std::array REG_ONE_DST_NAMES = 
{
    "pop"
};

struct RegOneDst
{
    reg1_dst_type type;
    IrRegister dst;
};


using UnaryRegTwo = UnaryReg2<unary_reg2_op,op_group::unary_reg2>;
using UnaryRegOne = UnaryReg1<unary_reg1_op,op_group::unary_reg1>;
using SignExtend = UnaryReg2<sign_extend_op,op_group::sign_extend>;
using SetFromFlagGpr = UnaryReg1<cmp_sign_op,op_group::set_from_flag_gpr>;
using SetFromFlagFpr = UnaryReg1<comparison_op,op_group::set_from_flag_fpr>;


enum class opcode_state
{
    ir,
    lowered
};

struct Opcode
{
    op_group group = op_group::directive;

    Opcode(const Directive& value,opcode_state state) : directive(value), state(state) {}
    Opcode(const BranchLabel& value,opcode_state state) : group(op_group::branch_label), branch_label(value), state(state) {}
    Opcode(const BranchCond& value,opcode_state state) : group(op_group::branch_cond), branch_cond(value), state(state) {}
    Opcode(const BranchCmp& value, opcode_state state) : group(op_group::branch_cmp), branch_cmp(value), state(state) {}
    Opcode(const BranchCmpImm& value, opcode_state state) : group(op_group::branch_cmp_imm), branch_cmp_imm(value), state(state) {}
    Opcode(const BranchCmpFlag& value, opcode_state state) : group(op_group::branch_cmp_flag), branch_cmp_flag(value), state(state) {}
    Opcode(const Implicit& value,opcode_state state) : group(op_group::implicit), implicit(value), state(state) {}
    Opcode(const MovGprImm& value,opcode_state state) : group(op_group::mov_gpr_imm), mov_gpr_imm(value), state(state) {} 
    Opcode(const MovFprImm& value,opcode_state state) : group(op_group::mov_fpr_imm), mov_fpr_imm(value), state(state) {} 
    Opcode(const ArithImm3& value,opcode_state state) : group(op_group::arith_imm3), arith_imm3(value), state(state) {}
    Opcode(const ArithImm2& value,opcode_state state) : group(op_group::arith_imm2), arith_imm2(value), state(state) {}
    Opcode(const ArithGpr3& value,opcode_state state) : group(op_group::arith_gpr3), arith_gpr3(value), state(state) {}
    Opcode(const ArithGpr2& value,opcode_state state) : group(op_group::arith_gpr2), arith_gpr2(value), state(state) {}
    Opcode(const ArithFpr3& value,opcode_state state) : group(op_group::arith_fpr3), arith_fpr3(value), state(state) {}
    Opcode(const ArithFpr2& value,opcode_state state) : group(op_group::arith_fpr2), arith_fpr2(value), state(state) {}
    Opcode(const Lea& value,opcode_state state) : group(op_group::lea), lea(value), state(state) {}
    Opcode(const AddrOf& value,opcode_state state) : group(op_group::addrof), addrof(value), state(state) {}
    Opcode(const Load& value,opcode_state state) : group(op_group::load), load(value), state(state) {}
    Opcode(const LoadStruct& value,opcode_state state) : group(op_group::load_struct), load_struct(value), state(state) {}
    Opcode(const Store& value,opcode_state state) : group(op_group::store), store(value), state(state) {}
    Opcode(const StoreStruct& value,opcode_state state) : group(op_group::store_struct), store_struct(value), state(state) {}
    Opcode(const BranchReg& value,opcode_state state) : group(op_group::branch_reg), branch_reg(value), state(state) {}
    Opcode(const ShiftImm3& value,opcode_state state) : group(op_group::shift_imm3), shift_imm3(value), state(state) {}
    Opcode(const ShiftImm2& value,opcode_state state) : group(op_group::shift_imm2), shift_imm2(value), state(state) {}
    Opcode(const ShiftReg3& value,opcode_state state) : group(op_group::shift_reg3), shift_reg3(value), state(state) {}
    Opcode(const ShiftReg2& value,opcode_state state) : group(op_group::shift_reg2), shift_reg2(value), state(state) {}
    Opcode(const UnaryRegTwo& value,opcode_state state) : group(op_group::unary_reg2), unary_reg2(value), state(state) {}
    Opcode(const UnaryRegOne& value,opcode_state state) : group(op_group::unary_reg1), unary_reg1(value), state(state) {}
    Opcode(const SignExtend& value,opcode_state state) : group(op_group::sign_extend), sign_extend(value), state(state) {}
    Opcode(const CmpImm3& value,opcode_state state) : group(op_group::cmp_imm3), cmp_imm3(value), state(state) {}
    Opcode(const CmpGpr3& value,opcode_state state) : group(op_group::cmp_gpr3), cmp_gpr3(value), state(state) {}
    Opcode(const CmpFpr3& value,opcode_state state) : group(op_group::cmp_fpr3), cmp_fpr3(value), state(state) {}
    Opcode(const RegTwoSrc& value,opcode_state state) : group(op_group::reg2_src), reg2_src(value), state(state) {}
    Opcode(const RegOneSrc& value,opcode_state state) : group(op_group::reg1_src), reg1_src(value), state(state) {}
    Opcode(const RegOneDst& value,opcode_state state) : group(op_group::reg1_dst), reg1_dst(value), state(state) {}
    Opcode(const ImmTwoSrc& value,opcode_state state) : group(op_group::imm2_src), imm2_src(value), state(state) {}
    Opcode(const SetFromFlagFpr& value,opcode_state state) : group(op_group::set_from_flag_fpr), set_from_flag_fpr(value), state(state) {}
    Opcode(const SetFromFlagGpr& value,opcode_state state) : group(op_group::set_from_flag_gpr), set_from_flag_gpr(value), state(state) {}
    Opcode(const X86Fixed& value,opcode_state state) : group(op_group::x86_fixed), x86_fixed(value), state(state) {}

    Opcode() = default;

    union
    {
        Directive directive = {};
        BranchLabel branch_label;
        BranchCond branch_cond;
        BranchCmp branch_cmp;
        BranchCmpImm branch_cmp_imm;
        BranchCmpFlag branch_cmp_flag;
        Implicit implicit;
        MovGprImm mov_gpr_imm;
        MovFprImm mov_fpr_imm;
        ArithImm3 arith_imm3;
        ArithImm2 arith_imm2;
        ArithGpr3 arith_gpr3;
        ArithGpr2 arith_gpr2;
        ArithFpr3 arith_fpr3;
        ArithFpr2 arith_fpr2;
        Lea lea;
        AddrOf addrof;
        Load load;
        LoadStruct load_struct;
        Store store;
        StoreStruct store_struct;
        BranchReg branch_reg;
        ShiftImm3 shift_imm3;
        ShiftImm2 shift_imm2;
        ShiftReg3 shift_reg3;
        ShiftReg2 shift_reg2;
        UnaryRegTwo unary_reg2;
        UnaryRegOne unary_reg1;
        SignExtend sign_extend;
        CmpImm3 cmp_imm3;
        CmpGpr3 cmp_gpr3;
        CmpFpr3 cmp_fpr3;
        RegTwoSrc reg2_src;
        RegOneSrc reg1_src;
        RegOneDst reg1_dst;
        ImmTwoSrc imm2_src;
        SetFromFlagFpr set_from_flag_fpr;
        SetFromFlagGpr set_from_flag_gpr;
        X86Fixed x86_fixed;
    };

    opcode_state state = opcode_state::ir;
    u32 pc = 0;
};