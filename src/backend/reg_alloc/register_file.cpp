
RegisterFile& get_register_file(GraphAlloc& alloc, reg_type rtype)
{
    switch(rtype)
    {
        case reg_type::fpr:
        {
            return alloc.fpr;
        }

        case reg_type::gpr:
        {
            return alloc.gpr;
        }
    }

    unreachable();
}

RegisterFile& get_register_file(GraphAlloc& alloc, spec_reg spec)
{
    return get_register_file(alloc,spec_rtype(spec));
}

RegisterFile& get_register_file(GraphAlloc& alloc, Reg& reg)
{
    return get_register_file(alloc,ir_rtype(reg));
}


RegisterFile& get_register_file(GraphAlloc& alloc, LocalSlot local)
{
    auto& reg = reg_from_local(alloc.local,local);   
    return get_register_file(alloc,reg);
}

RegisterFile& get_register_file(GraphAlloc& alloc, RegSlot slot)
{
    auto& reg = reg_from_slot(alloc,slot);   
    return get_register_file(alloc,ir_rtype(reg));
}

void remove_reg(LocalRegisterFile& regs, u32 reg)
{
    regs.free_set = deset_bit(regs.free_set,reg);
}

void free_reg(LocalRegisterFile& regs,u32 reg)
{
    regs.free_set = set_bit(regs.free_set,reg);
}

void add_reg(LocalRegisterFile& regs, x86::x86_reg reg)
{
    free_reg(regs,static_cast<u32>(reg));
}

void mark_used(RegisterFile& regs, u32 reg)
{
    regs.used_set = set_bit(regs.used_set,reg);
}


void reset_stack_only_registers(GraphAlloc& alloc)
{
    // just add the scratch registers
    add_reg(alloc.gpr.local,x86_gpr::r11);
    add_reg(alloc.gpr.local,x86_gpr::r12);
    add_reg(alloc.gpr.local,x86_gpr::r13);

    add_reg(alloc.fpr.local,x86_fpr::xmm5);
    add_reg(alloc.fpr.local,x86_fpr::xmm6);
    add_reg(alloc.fpr.local,x86_fpr::xmm7);
}

void init_regs(GraphAlloc& alloc)
{
    if(alloc.stack_only)
    {
        reset_stack_only_registers(alloc);
        return;
    }

    // add grps

    // Restrict register usage for fixed args
    add_reg(alloc.gpr.local,x86_gpr::rax);
    add_reg(alloc.gpr.local,x86_gpr::rcx);
    add_reg(alloc.gpr.local,x86_gpr::rdx);

    add_reg(alloc.gpr.local,x86_gpr::rbx);

    // Frame pointer is reserved in debug
    if(!alloc.debug)
    {
        add_reg(alloc.gpr.local,x86_gpr::rbp);
    }

    add_reg(alloc.gpr.local,x86_gpr::rsi);
    add_reg(alloc.gpr.local,x86_gpr::rdi);

    add_reg(alloc.gpr.local,x86_gpr::r8);
    add_reg(alloc.gpr.local,x86_gpr::r9);
    add_reg(alloc.gpr.local,x86_gpr::r10);
    add_reg(alloc.gpr.local,x86_gpr::r11);
    add_reg(alloc.gpr.local,x86_gpr::r12);
    add_reg(alloc.gpr.local,x86_gpr::r13);
    add_reg(alloc.gpr.local,x86_gpr::r14);
    add_reg(alloc.gpr.local,x86_gpr::r15);

    // add sse regs
    add_reg(alloc.fpr.local,x86_fpr::xmm0);
    add_reg(alloc.fpr.local,x86_fpr::xmm1);
    add_reg(alloc.fpr.local,x86_fpr::xmm2);
    add_reg(alloc.fpr.local,x86_fpr::xmm3);
    add_reg(alloc.fpr.local,x86_fpr::xmm4);
    add_reg(alloc.fpr.local,x86_fpr::xmm5);
    add_reg(alloc.fpr.local,x86_fpr::xmm6);
    add_reg(alloc.fpr.local,x86_fpr::xmm7);
}

void reset_register_file(RegisterFile& file, LocalRegisterFile& local)
{
    local.free_set = file.free_set_full;
}

void reset_register_files(GraphAlloc& alloc)
{
    reset_register_file(alloc.gpr,alloc.gpr.local);
    reset_register_file(alloc.fpr,alloc.fpr.local);
}

u32 find_pref_register(u32 set, u32 pref)
{
    return destoer::ffs(set & pref);
}

u32 find_free_register(u32 set, u32 used, u32 pref)
{
    u32 reg = FFS_EMPTY;

    if(pref != REG_FREE)
    {
        // ATTEMPT passed pref first
        reg = find_pref_register(set,pref);
    }

    if(reg == FFS_EMPTY)
    {
        reg = find_pref_register(set,used);
    }

    // get any reg we can
    if(reg == FFS_EMPTY)
    {
        reg = destoer::ffs(set);
    }

    return reg;
}


u32 alloc_reg(RegisterFile& file, LocalRegisterFile& local, u32 pref)
{
    const u32 reg = find_free_register(local.free_set,file.used_set,pref);

    if(reg != FFS_EMPTY)
    {
        remove_reg(local,reg);
        mark_used(file,reg);
    }

    return reg;
}


LocalRegisterFile make_local_reg_file(RegisterFile& file)
{
    // TODO: Deal with locks
    LocalRegisterFile local = {.free_set=file.free_set_full};

    return local;
}

lowered_reg_t reload_reg(GraphAlloc& alloc,Block& block,OpcodeNode* node, RegSlot slot, u32 reg,insertion_type type)
{
    auto& ir_reg = reg_from_slot(alloc,slot);

    const auto opcode = make_load(reg,slot,alloc.stack_alloc.stack_offset);
    logln_reg(alloc,"reload {} to {} (size {})",ir_reg.reg_slot,reg_name(alloc.arch,ir_reg,reg),ir_reg.size);

    insert_node(block.list,node,opcode,type);

    panic_reg_cond(is_mem_unallocated(ir_reg),alloc,"Register {} is unallocated for reload",slot);

    return reg;
}

void reserve_offset(GraphAlloc& alloc, Reg& ir_reg,u32 reg)
{
    logln_reg(alloc,"reserve offset for {} in {}",ir_reg.reg_slot,reg_name(alloc.arch,ir_reg,reg));
    stack_reserve_reg(alloc.stack_alloc,ir_reg);
}


// Spill a register to memory
void spill_reg(GraphAlloc& alloc,Block& block,OpcodeNode* node, RegSlot slot, u32 reg, insertion_type type)
{
    auto& ir_reg = reg_from_slot(alloc,slot);
    auto& regs = get_register_file(alloc,ir_reg);


    if(ir_reg.segment == reg_segment::constant)
    {
        logln_reg(alloc,"Constant {} deallocated from {} (size {})",ir_reg.reg_slot,reg_name(alloc.arch,ir_reg,reg),ir_reg.size);
        free_reg(regs.local,reg);
        return;
    }

    // TODO: handle if structs aren't always in memory
    assert(ir_reg.size * ir_reg.count <= GPR_SIZE);

    // we have not spilled this value on the stack yet we need to actually allocate its position

    if(is_mem_unallocated(ir_reg))
    {
        reserve_offset(alloc,ir_reg,reg);
    }

    logln_reg(alloc,"spill {} from {} (size {})",ir_reg.reg_slot,reg_name(alloc.arch,ir_reg,reg),ir_reg.size);


    const auto opcode = make_spill(reg,slot,alloc.stack_alloc.stack_offset);
    insert_node(block.list,node,opcode,type);

    // Mark the register as freed
    if(!alloc.stack_only)
    {
        free_reg(regs.local,reg);
    }
}
