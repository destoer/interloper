ConstIrRegSpan directive_reg_span(const Directive& directive, IrRegSpan& reg)
{
    for(u32 i = 0; i < directive.size; i++)
    {
        const auto& oper = directive.operand[i];

        switch(oper.type)
        {
            case directive_operand_type::dst_src:
            {
                reg.dst_src[reg.dst_src.size++] = oper.ir_reg;
                break;
            }

            case directive_operand_type::dst:
            {
                reg.dst[reg.dst.size++] = oper.ir_reg;
                break;
            }

            case directive_operand_type::src:
            {
                reg.src[reg.src.size++] = oper.ir_reg;
                break;
            }

            default: break;
        }
    }

    return ConstIrRegSpan(reg);
}

DirectiveOperand make_reg_operand(RegSlot slot,ir_reg_type rtype)
{
    DirectiveOperand oper;
    oper.ir_reg = slot;
    oper.type = directive_operand_type(rtype);

    return oper;
}


DirectiveOperand make_lowered_reg_operand(lowered_reg_t reg)
{
    DirectiveOperand oper;
    oper.reg = reg;
    oper.type = directive_operand_type::lowered_reg;

    return oper;
}


DirectiveOperand make_decimal_operand(f64 decimal)
{
    DirectiveOperand oper;
    oper.decimal = decimal;
    oper.type = directive_operand_type::decimal;

    return oper;
}

DirectiveOperand make_imm_operand(u64 imm)
{
    DirectiveOperand oper;
    oper.imm = imm;
    oper.type = directive_operand_type::imm;

    return oper;
}

DirectiveOperand make_reg_set_operand(u64 set)
{
    DirectiveOperand oper;
    oper.reg_set = set;
    oper.type = directive_operand_type::reg_set;

    return oper;
}


DirectiveOperand make_label_operand(LabelSlot slot)
{
    DirectiveOperand oper;
    oper.label = slot;
    oper.type = directive_operand_type::label;

    return oper;
}

DirectiveOperand make_spec_operand(spec_reg reg)
{
    return make_reg_operand(RegSlot(reg),ir_reg_type::directive);
}

DirectiveOperand make_pool_operand(PoolSlot slot)
{
    DirectiveOperand oper;
    oper.pool = slot;
    oper.type = directive_operand_type::pool;

    return oper;
}

Opcode make_directive_zero(directive_type type)
{
    Directive directive;
    directive.type = type;

    return {directive,opcode_state::ir};
}


Opcode make_directive_one(directive_type type,const DirectiveOperand& v1)
{
    Directive directive;
    directive.type = type;
    directive.operand[directive.size++] = v1;

    return {directive,opcode_state::ir};
}

Opcode make_directive_two(directive_type type,const DirectiveOperand& v1,const DirectiveOperand& v2)
{
    Directive directive;
    directive.type = type;
    directive.operand[directive.size++] = v1;
    directive.operand[directive.size++] = v2;

    return {directive,opcode_state::ir};
}

Opcode make_directive_three(directive_type type,const DirectiveOperand& v1,const DirectiveOperand& v2, const DirectiveOperand& v3)
{
    Directive directive;
    directive.type = type;
    directive.operand[directive.size++] = v1;
    directive.operand[directive.size++] = v2;
    directive.operand[directive.size++] = v3;

    return {directive,opcode_state::ir};
}

void emit_directive_reg1(Interloper& itl, Function& func, directive_type type, const DirectiveReg& reg)
{
    const auto opcode = make_directive_one(type,make_reg_operand(reg.slot,reg.type));
    emit_block_func(itl,func,opcode);
}

void emit_directive_reg2(Interloper& itl, Function& func, directive_type type, const DirectiveReg& v1, const DirectiveReg& v2)
{
    const auto opcode = make_directive_two(type,make_reg_operand(v1.slot,v1.type),make_reg_operand(v2.slot,v2.type));
    emit_block_func(itl,func,opcode);  
}


void emit_directive_imm1(Interloper& itl, Function& func, directive_type type, u64 imm)
{
    const auto opcode = make_directive_one(type,make_imm_operand(imm));
    emit_block_func(itl,func,opcode);
}

void emit_directive_reg_imm2(Interloper& itl, Function& func, directive_type type, const DirectiveReg& v1, u64 v2, u64 v3)
{
    const auto opcode = make_directive_three(type,make_reg_operand(v1.slot,v1.type), make_imm_operand(v2), make_imm_operand(v3));
    emit_block_func(itl,func,opcode);
}

void emit_directive_reg_imm1(Interloper& itl, Function& func, directive_type type, const DirectiveReg& v1, u64 v2)
{
    const auto opcode = make_directive_two(type,make_reg_operand(v1.slot,v1.type),make_imm_operand(v2));
    emit_block_func(itl,func,opcode);    
}

void emit_directive_reg_set(Interloper& itl, Function& func, directive_type type, u64 set)
{
    const auto opcode = make_directive_one(type, make_reg_set_operand(set));
    emit_block_func(itl,func,opcode);     
}


void alloc_local_array(Interloper& itl, Function& func, RegSlot dst, const u64 size, const u64 count)
{
    const DirectiveReg dst_reg = {.slot=dst,.type=ir_reg_type::dst};
    emit_directive_reg_imm2(itl,func,directive_type::alloc_local_array,dst_reg,size,count);
}

void alloc_global_array(Interloper& itl, Function& func, RegSlot dst, const u64 alloc_idx)
{
    const DirectiveReg dst_reg = {.slot=dst,.type=ir_reg_type::dst};
    emit_directive_reg_imm1(itl,func,directive_type::alloc_global_array,dst_reg,alloc_idx);
}


void clean_args(Interloper& itl, Function& func, u64 args)
{
    if(args != 0)
    {
        emit_directive_imm1(itl,func,directive_type::clean_args,args);
    }
}

void unlock_reg_set(Interloper& itl, Function& func, u64 set)
{
    if(set != 0)
    {
        emit_directive_reg_set(itl,func,directive_type::unlock_reg_set,set);
    }
}


void lock_reg_set(Interloper& itl, Function& func, u64 set)
{
    if(set != 0)
    {
        emit_directive_reg_set(itl,func,directive_type::lock_reg_set,set);
    }
}

void lock_reg(Interloper& itl, Function& func, spec_reg reg)
{
    const DirectiveReg v1 = {.slot=RegSlot(reg),.type=ir_reg_type::directive};
    emit_directive_reg1(itl,func,directive_type::lock_reg,v1);
}


void push_arg(Interloper& itl, Function& func, ArgPass& pass, RegSlot src)
{
    pass.arg_clean++;
    const DirectiveReg v1 = {.slot=src,.type=ir_reg_type::src};
    emit_directive_reg1(itl,func,directive_type::push_arg,v1);
}

void push_float_arg(Interloper& itl, Function& func, ArgPass& pass, RegSlot src)
{
    pass.arg_clean++;
    const DirectiveReg v1 = {.slot=src,.type=ir_reg_type::src};
    emit_directive_reg1(itl,func,directive_type::push_float_arg,v1);
}

Opcode make_reload_slot_to(RegSlot dst,RegSlot slot)
{
    const auto dst_operand = make_reg_operand(dst,ir_reg_type::dst);
    const auto slot_operand = make_reg_operand(slot,ir_reg_type::directive);
    return make_directive_two(directive_type::reload_slot_to,dst_operand,slot_operand);
}

void reload_slot(Interloper& itl, Function& func, const Reg& reg)
{
    const DirectiveReg v1 = {.slot=reg.reg_slot,.type=ir_reg_type::dst};
    emit_directive_reg1(itl,func,directive_type::reload_slot,v1);
}

Opcode make_spill_slot_to(RegSlot src,RegSlot slot)
{
    const auto src_operand = make_reg_operand(src,ir_reg_type::src);
    const auto slot_operand = make_reg_operand(slot,ir_reg_type::directive);
    return make_directive_two(directive_type::spill_slot_to,src_operand,slot_operand);
}

Opcode make_spill_slot(RegSlot slot)
{
    const auto operand = make_reg_operand(slot,ir_reg_type::src);
    return make_directive_one(directive_type::spill_slot,operand);
}

void spill_slot(Interloper& itl, Function& func, const Reg& reg)
{
    const DirectiveReg v1 = {.slot=reg.reg_slot,.type=ir_reg_type::src};
    emit_directive_reg1(itl,func,directive_type::spill_slot,v1);
}

Opcode make_mov_unlock(RegSlot dst, spec_reg spec)
{
    const DirectiveReg v1 = {.slot=RegSlot(dst),.type=ir_reg_type::dst};
    const DirectiveReg v2 = {.slot=RegSlot(spec),.type=ir_reg_type::src};
    return make_directive_two(directive_type::mov_unlock,make_reg_operand(v1.slot,v1.type),make_reg_operand(v2.slot,v2.type));
}


void mov_unlock(Interloper& itl, Function& func, RegSlot dst, spec_reg spec)
{
    emit_block_func(itl,func,make_mov_unlock(dst,spec));
}

void pool_addr(Interloper& itl, Function& func, RegSlot dst, PoolSlot pool_slot, u32 offset)
{
    const auto opcode = make_directive_three(directive_type::pool_addr,
        make_reg_operand(dst,ir_reg_type::dst), make_pool_operand(pool_slot), make_imm_operand(offset)
    );

    emit_block_func(itl,func,opcode);
}

RegSlot pool_addr_res(Interloper& itl, Function& func, PoolSlot pool_slot, u32 offset)
{
    const auto tmp = new_tmp(func,GPR_SIZE);
    pool_addr(itl,func,tmp,pool_slot,offset);

    return tmp;
}

void alloc_stack(Interloper& itl, Function& func, u32 size)
{
    emit_directive_imm1(itl,func,directive_type::alloc_stack,size);
}

void alloc_slot(Interloper& itl, Function& func, RegSlot src, bool forced)
{
    const auto opcode = make_directive_two(directive_type::alloc_slot, make_reg_operand(src,ir_reg_type::directive),make_imm_operand(forced));
    emit_block_func(itl,func,opcode);  
}

void load_func_addr(Interloper& itl, Function& func, RegSlot dst, LabelSlot label)
{
    const auto opcode = make_directive_two(directive_type::load_func_addr, make_reg_operand(dst,ir_reg_type::dst),make_label_operand(label));
    emit_block_func(itl,func,opcode);  
}

Opcode make_spill(lowered_reg_t reg, RegSlot slot, u64 stack_offset)
{
    const auto reg_oper = make_lowered_reg_operand(reg);
    const auto slot_oper = make_reg_operand(slot,ir_reg_type::directive);
    const auto opcode = make_directive_three(directive_type::spill,reg_oper,slot_oper,make_imm_operand(stack_offset));

    return opcode;
}

Opcode make_load(lowered_reg_t reg, RegSlot slot, u64 stack_offset)
{
    const auto reg_oper = make_lowered_reg_operand(reg);
    const auto slot_oper = make_reg_operand(slot,ir_reg_type::directive);
    const auto opcode = make_directive_three(directive_type::load,reg_oper,slot_oper,make_imm_operand(stack_offset));

    return opcode;
}

void spill_func_bounds(Interloper& itl, Function& func)
{
    const auto opcode = make_directive_zero(directive_type::spill_func_bounds);
    emit_block_func(itl,func,opcode);
}