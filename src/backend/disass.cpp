struct Disass
{
    Disass(SymbolTable& src_table, RegTable& src_local, arch_target src_arch) : table(src_table), local(src_local), arch(src_arch) {}

    SymbolTable& table;
    RegTable& local;
    arch_target arch;
};

void print_regm(u64 set)
{
    printf("{");

    u32 count = 0;

    for(u32 r = 0; r < MACHINE_REG_SIZE; r++)
    {
        if(is_set(set,r))
        {
            printf("%s%s",count != 0? "," : "",X86_NAMES[r]);
            count++;
        }
    }

    printf("}");
}

void print_ir_reg(const Disass& disass, RegSlot reg)
{
    switch(reg.kind)
    {
        case reg_kind::spec:
        {
            printf("%s",spec_reg_name(reg.spec));
            break;
        }

        case reg_kind::local:
        case reg_kind::global:
        {
            const auto &ir_reg = reg_from_slot(disass.table,disass.local,reg);
            print_reg_name_internal(ir_reg,disass.table);
            break;
        }
    }
}


void print_lowered_reg(const Disass& disass, lowered_reg_t reg)
{
    if(is_raw_special_reg(reg))
    {
        const u32 idx = reg - SPECIAL_REG_START;
        printf("%s",SPECIAL_REG_NAMES[idx]);
        return;
    }

    switch(disass.arch)
    {
        case arch_target::x86_64_t:
        {
            printf("%s",X86_NAMES[reg]);
            break;
        }
    }
    
}

void vprint_disass(const Opcode& opcode, const Disass& disass, const String& fmt, va_list args)
{
    // %x  hex
    // %f  float
    // %r  register
    // %p  pool
    // %a  address
    // %m  register set
    // %s  string

    for(size_t i = 0; i < fmt.size; i++)
    {
        const char token = fmt[i];

        if(token != '%')
        {
            putchar(token);
            continue;
        }

        assert(i != fmt.size);

        const char specifier = fmt[++i];
        switch(specifier)
        {
            case 'r':
            {
                const IrRegister reg = va_arg(args,IrRegister);

                if(opcode.state == opcode_state::lowered)
                {
                    print_lowered_reg(disass,reg.reg);
                }

                else
                {
                    print_ir_reg(disass,reg.ir);
                }
                break;
            }


            // hex constant
            case 'x':
            {
                const u64 imm = va_arg(args,u64);
                printf("0x%lx",imm);
                break;
            }

            case 'f':
            {
                const f64 decimal = va_arg(args,f64);
                printf("%lf",decimal);
                break;
            }

            case 'm':
            {
                const u64 imm = va_arg(args,u64);
                print_regm(imm);
                break;
            }

            // pool
            case 'p':
            {
                const PoolSlot pool = va_arg(args,PoolSlot);
                printf("%d",pool.handle);
                break;
            }

            // address
            case 'a':
            {
                const LabelSlot label = va_arg(args,LabelSlot);
                const String& name = disass.table.label_lookup[label.handle].name;
                printf("%s",name.buf);
                break;
            }

            case 's':
            {
                const char* str = va_arg(args,const char*);
                printf("%s",str);
                break;
            }

            default: assert(false);
        }
    }
}


// Base case just print the string
void print_disass2([[maybe_unused]] const Disass& disass, [[maybe_unused]] const Opcode& opcode, const String& fmt)
{
    printf("%s",fmt.buf);
}

String type_name(Interloper& itl,const Type *type);

template <typename Param>
void print_specifier_disass([[maybe_unused]] const Disass& disass, [[maybe_unused]] const Opcode& opcode, const Param& parameter)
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

    else if constexpr(std::is_same_v<Param,String>)
    {
        printf("%s",parameter.buf);
    }

    else if constexpr(std::is_convertible_v<Param,const char*>)
    {
        printf("%s",parameter);
    }

    else if constexpr(std::is_same_v<Param,f64>)
    {
        printf("%f",parameter);
    }

    else if constexpr(std::is_same_v<Param,IrRegister>)
    {
        if(opcode.state == opcode_state::lowered)
        {
            print_lowered_reg(disass,parameter.reg);
        }

        else
        {
            print_ir_reg(disass,parameter.ir);
        }
    }

    else if constexpr(std::is_same_v<Param,PoolSlot>)
    {
        printf("%d",parameter.handle);
    }

    else if constexpr(std::is_same_v<Param,LabelSlot>)
    {
        const String& name = disass.table.label_lookup[parameter.handle].name;
        printf("%s",name.buf);        
    }

    else
    {
        static_assert(false);
    }
}

// NOTE: We are using this because we cannot pass non POD types as va_args (cannot default initialize fields).
// We also cannot use std::format as we need to pass through a context for accessing compiler state.
// This does give us the benefit of type checking as we are using customer formatters otherwise
template <typename Param, typename ...Params>
void print_disass2(const Disass& disass, const Opcode& opcode, const String& fmt, const Param& parameter, Params... parameters)
{
    size_t i = 0;
    for(i = 0; i < fmt.size; i++)
    {
        // NOTE: We rely on the null term here for peeking to be legal.
        if(fmt[i] == '{' && fmt[i + 1] == '}')
        {
            print_specifier_disass(disass,opcode, parameter);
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
        print_disass2(disass,opcode, copy, parameters...);
    }
}

template <typename ...Params>
void println_disass2(const Disass& disass, const Opcode& opcode, const String& fmt, Params... parameters)
{
    print_disass2(disass,opcode,fmt,std::forward<Params>(parameters)...);
    putchar('\n');
}


void disass_directive(const Opcode& opcode, const Disass& disass)
{
    const auto& directive = opcode.directive;
    printf("%s",DIRECTIVE_NAMES[static_cast<u32>(directive.type)]);

    if(directive.size != 0)
    {
        putchar(' ');
    }

    for(u32 i = 0; i < directive.size; i++)
    {
        auto& operand = directive.operand[i];


        switch(operand.type)
        {
            case directive_operand_type::src:
            case directive_operand_type::dst:
            case directive_operand_type::dst_src:
            case directive_operand_type::directive_reg:
            {
                print_ir_reg(disass,operand.ir_reg);
                break;
            }

            case directive_operand_type::lowered_reg:
            {
                print_lowered_reg(disass,operand.reg);
                break;
            }

            case directive_operand_type::decimal: printf("%f",operand.decimal); break;
            case directive_operand_type::imm: printf("0x%lx",operand.imm); break;
            case directive_operand_type::reg_set: print_regm(operand.reg_set); break;
            case directive_operand_type::pool: printf("0x%x",operand.pool.handle); break;
            case directive_operand_type::label: 
            {
                const String& name = disass.table.label_lookup[operand.label.handle].name;
                printf("%s",name.buf); 
                break;
            }
        }


        if(i != directive.size - 1)
        {
            printf(", ");
        }
    }

    printf("\n");
}

void disass_mov_gpr_imm(const Opcode& opcode, const Disass& disass)
{
    auto& mov = opcode.mov_gpr_imm;
    println_disass2(disass,opcode,"mov {}, {}",mov.dst,mov.imm);
}

void disass_mov_fpr_imm(const Opcode& opcode, const Disass& disass)
{
    auto& mov = opcode.mov_fpr_imm;
    println_disass2(disass,opcode,"movf {}, {}",mov.dst,mov.imm);
}


void disass_branch_label(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_label;
    println_disass2(disass,opcode,"{} {}",BRANCH_NAMES[static_cast<u32>(branch.type)],branch.label);
}

void disass_branch_reg(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_reg;
    println_disass2(disass,opcode,"{} {}",BRANCH_NAMES[static_cast<u32>(branch.type)],branch.src);
}


template<typename type,op_group group>
void disass_unary_reg2(const Opcode& opcode, const Disass& disass, const UnaryReg2<type,group>& unary, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}, {}",names[u32(unary.type)],unary.dst,unary.src);
}

template<typename type,op_group group>
void disass_unary_reg1(const Opcode& opcode, const Disass& disass, const UnaryReg1<type,group>& unary, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}",names[u32(unary.type)],unary.dst);
}

template<typename type, const bool IS_LOAD, const bool IS_STRUCT,op_group group>
void disass_addr(const Opcode& opcode, const Disass& disass, const AddrOpcode<type,IS_LOAD,IS_STRUCT,group>& addr_op, std::span<const char* const> names)
{
    IrRegister base{};
    IrRegister index{};
    u32 offset = 0;
    u32 scale = 0;

    bool is_null = true;

    if(opcode.state == opcode_state::lowered)
    {
        const auto& addr = addr_op.addr;
        base.reg = addr.base;
        index.reg = addr.index;
        scale = addr.scale;
        offset = addr.offset;
        is_null = spec_reg(index.reg) == spec_reg::null;
    }

    else
    {
        const auto& addr = addr_op.addr_ir;
        base.ir = addr.base;
        index.ir = addr.index;
        scale = addr.scale;
        offset = addr.offset;
        is_null = is_null_reg(index.ir);
    }


    print_disass2(disass,opcode,"{} {}, [{}",names[u32(addr_op.type)],addr_op.v1,base);

    if(!is_null)
    {
        if(scale == 1)
        {
            print_disass2(disass,opcode," + {}",index);
        }

        else
        {
            print_disass2(disass,opcode," + ({} * {})",index,scale);
        }
    }

    if(offset)
    {
        printf(" + 0x%x",offset);
    }

    printf("]\n");
}

void disass_branch_cond(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_cond;
    println_disass2(disass,opcode,"{} {}, {}",BRANCH_COND_NAMES[static_cast<u32>(branch.type)],branch.label,branch.src);
}


void disass_branch_cmp(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_cmp;
    println_disass2(disass,opcode,"{} {}, {}, {}",BRANCH_CMP_NAMES[static_cast<u32>(branch.type)],branch.label,branch.v1,branch.v2);
}

void disass_branch_cmp_imm(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_cmp_imm;
    println_disass2(disass,opcode,"{} {}, {}, {}",BRANCH_CMP_NAMES[static_cast<u32>(branch.type)],branch.label,branch.src,branch.imm);
}

void disass_branch_cmp_flag(const Opcode& opcode, const Disass& disass)
{
    auto& branch = opcode.branch_cmp_flag;
    println_disass2(disass,opcode,"{} {}",BRANCH_CMP_NAMES[static_cast<u32>(branch.type)],branch.label);
}

template<typename type,op_group group>
void disass_reg3(const Opcode& opcode, const Disass& disass,const RegThree<type,group>& reg, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}, {}, {}",names[u32(reg.type)],reg.dst,reg.v1,reg.v2);
}

template<typename type,op_group group>
void disass_reg2_dst(const Opcode& opcode, const Disass& disass,const RegTwoDst<type,group>& reg, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}, {}",names[u32(reg.type)],reg.dst,reg.src);
}

void disass_reg2_src(const Opcode& opcode, const Disass& disass,const RegTwoSrc& reg)
{
    println_disass2(disass,opcode,"{} {}, {}",REG_TWO_SRC_NAMES[static_cast<u32>(reg.type)],reg.v1,reg.v2);
}

void disass_reg1_src(const Opcode& opcode, const Disass& disass,const RegOneSrc& reg)
{
    println_disass2(disass,opcode,"{} {}",REG_ONE_SRC_NAMES[static_cast<u32>(reg.type)],reg.src);
}

void disass_reg1_dst(const Opcode& opcode, const Disass& disass,const RegOneDst& reg)
{
    println_disass2(disass,opcode,"{} {}",REG_ONE_DST_NAMES[static_cast<u32>(reg.type)],reg.dst);
}

template<typename type,op_group group>
void disass_imm3(const Opcode& opcode, const Disass& disass,const ImmThree<type,group>& imm, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}, {}, {}",names[u32(imm.type)],imm.dst,imm.src,imm.imm);
}

template<typename type,op_group group>
void disass_imm2_dst(const Opcode& opcode, const Disass& disass,const ImmTwoDst<type,group>& imm, std::span<const char* const> names)
{
    println_disass2(disass,opcode,"{} {}, {}",names[u32(imm.type)],imm.dst,imm.imm);
}

void disass_imm2_src(const Opcode& opcode, const Disass& disass,const ImmTwoSrc& imm)
{
    println_disass2(disass,opcode,"{} {}, {}",IMM_TWO_SRC_NAMES[static_cast<u32>(imm.type)],imm.src,imm.imm);
}

void disass_opcode(const Opcode& opcode, const Disass& disass)
{
    switch(opcode.group)
    {
        case op_group::implicit: printf("%s\n",IMPLICIT_NAMES[static_cast<u32>(opcode.implicit.type)]); break;
        case op_group::branch_cond: disass_branch_cond(opcode,disass); break;
        case op_group::branch_cmp: disass_branch_cmp(opcode,disass); break;
        case op_group::branch_cmp_imm: disass_branch_cmp_imm(opcode,disass); break;
        case op_group::branch_cmp_flag: disass_branch_cmp_flag(opcode,disass); break;
        case op_group::directive: disass_directive(opcode,disass); break;
        case op_group::mov_gpr_imm: disass_mov_gpr_imm(opcode,disass); break;
        case op_group::mov_fpr_imm: disass_mov_fpr_imm(opcode,disass); break;
        case op_group::branch_label: disass_branch_label(opcode,disass); break;
        case op_group::branch_reg: disass_branch_reg(opcode,disass); break;
        case op_group::unary_reg2: disass_unary_reg2(opcode,disass,opcode.unary_reg2,UNARY_REG_TWO_NAMES); break;
        case op_group::unary_reg1: disass_unary_reg1(opcode,disass,opcode.unary_reg1,UNARY_REG_ONE_NAMES); break;
        case op_group::sign_extend: disass_unary_reg2(opcode,disass,opcode.sign_extend,SIGN_EXTEND_NAMES); break;
        case op_group::lea: disass_addr(opcode,disass,opcode.lea,LEA_NAME); break;
        case op_group::addrof: disass_addr(opcode,disass,opcode.addrof,ADDROF_NAME); break;
        case op_group::load_struct: disass_addr(opcode,disass,opcode.load_struct,LOAD_STRUCT_NAMES); break;
        case op_group::store_struct: disass_addr(opcode,disass,opcode.store_struct,STORE_STRUCT_NAMES); break;
        case op_group::load: disass_addr(opcode,disass,opcode.load,LOAD_NAMES); break;
        case op_group::store: disass_addr(opcode,disass,opcode.store,STORE_NAMES); break;
        case op_group::arith_gpr3: disass_reg3(opcode,disass,opcode.arith_gpr3,ARITH_NAMES); break;
        case op_group::arith_gpr2: disass_reg2_dst(opcode,disass,opcode.arith_gpr2,ARITH_NAMES); break;
        case op_group::arith_fpr3: disass_reg3(opcode,disass,opcode.arith_fpr3,FPR_ARITH_NAMES); break;
        case op_group::arith_fpr2: disass_reg2_dst(opcode,disass,opcode.arith_fpr2,FPR_ARITH_NAMES); break;
        case op_group::shift_reg3: disass_reg3(opcode,disass,opcode.shift_reg3,SHIFT_OP_NAMES); break;
        case op_group::shift_reg2: disass_reg2_dst(opcode,disass,opcode.shift_reg2,SHIFT_OP_NAMES); break;
        case op_group::cmp_gpr3: disass_reg3(opcode,disass,opcode.cmp_gpr3,CMP_SIGN_NAMES); break;
        case op_group::cmp_imm3: disass_imm3(opcode,disass,opcode.cmp_imm3,CMP_SIGN_NAMES); break;
        case op_group::cmp_fpr3: disass_reg3(opcode,disass,opcode.cmp_fpr3,CMP_FPR_NAMES); break;
        case op_group::arith_imm3: disass_imm3(opcode,disass,opcode.arith_imm3,ARITH_NAMES); break;
        case op_group::arith_imm2: disass_imm2_dst(opcode,disass,opcode.arith_imm2,ARITH_NAMES); break;
        case op_group::shift_imm3: disass_imm3(opcode,disass,opcode.shift_imm3,SHIFT_OP_NAMES); break;
        case op_group::shift_imm2: disass_imm2_dst(opcode,disass,opcode.shift_imm2,SHIFT_OP_NAMES); break;
        case op_group::reg2_src: disass_reg2_src(opcode,disass,opcode.reg2_src); break;
        case op_group::reg1_src: disass_reg1_src(opcode,disass,opcode.reg1_src); break;
        case op_group::reg1_dst: disass_reg1_dst(opcode,disass,opcode.reg1_dst); break;
        case op_group::imm2_src: disass_imm2_src(opcode,disass,opcode.imm2_src); break;
        case op_group::set_from_flag_gpr: disass_unary_reg1(opcode,disass,opcode.set_from_flag_gpr,SET_FROM_GPR_NAMES); break;
        case op_group::set_from_flag_fpr: disass_unary_reg1(opcode,disass,opcode.set_from_flag_fpr,SET_FROM_FPR_NAMES); break;
        case op_group::x86_fixed: disass_reg2_dst(opcode,disass,opcode.x86_fixed,X86_FIXED_NAMES); break;
    }
}

void dump_ir(Interloper& itl,Function &func,SymbolTable& table)
{
    printf("%s:\n",func.name.buf);
    Disass disass =  Disass(table,func.local,itl.arch);

    for(auto& block : func.emitter.program)
    {       
        const auto label = label_from_slot(table.label_lookup,block.label_slot);
        printf("%s:\n",label.name.buf);
        
        for(const OpcodeNode& node : block.list)
        {
            printf("    ");
            disass_opcode(node.value,disass);
        }
    }

    printf("\n");  
}