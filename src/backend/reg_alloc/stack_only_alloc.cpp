LoweredReg stack_allocate_and_rewrite_var(GraphAlloc& alloc, Block& block, OpcodeNode* node, const RegSlot& slot, reg_arg_kind kind)
{
    auto& ir_reg = reg_from_slot(alloc,slot);
    auto& file = get_register_file(alloc,ir_reg);
    const auto scratch = alloc_reg(file,file.local,0);

    // This allocation should never fail for the stack.
    assert(scratch.reg != FFS_EMPTY);

    // src do a reload
    if(is_arg_src(kind)) 
    {
        reload_reg(alloc,block,node,slot,scratch,insertion_type::before);
    }

    // If this is also a dst just spill
    if(is_arg_dst(kind))
    {
        spill_reg(alloc,block,node,slot,scratch,insertion_type::after);      
    }

    return scratch;
}

OpcodeNode* rewrite_x86_fixed_shift_stack(GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    auto& fixed = node->value.x86_fixed;
    const auto src = fixed.src.ir;
    const auto dst = fixed.dst.ir;

    // Issue the load into rcx
    fixed.src.lower = reload_reg(alloc,block,node,src,LoweredReg(x86_gpr::rcx,reg_type::gpr),insertion_type::before);
    
    // Finally allocate in dst
    fixed.dst.lower = graph_allocate_reg(alloc,block,node,dst,reg_arg_kind::dst_src);

    node->value.state = opcode_state::lowered;
    
    return node->next;
}

OpcodeNode* rewrite_x86_fixed_arith_stack(GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    auto& fixed = node->value.x86_fixed;

    // RAX, is always the "dst" with RDX an implicit operand
    // What register we actually want the result out of varies
    const auto dst = fixed.dst.ir;
    fixed.dst.lower = reload_reg(alloc,block,node,dst,LoweredReg(x86_gpr::rax,reg_type::gpr),insertion_type::before);

    // Rewrite flexible operand
    fixed.src.lower = graph_allocate_reg(alloc,block,node,fixed.src.ir,reg_arg_kind::src);
    
    if(dst.kind != reg_kind::spec)
    { 
        const auto type = fixed.type;
        const bool rdx_out = type == x86_fixed_type::umod || type == x86_fixed_type::smod;
        const x86_gpr out_reg = rdx_out? x86_gpr::rdx : x86_gpr::rax;

        spill_reg(alloc,block,node, dst, LoweredReg(out_reg,reg_type::gpr), insertion_type::after);
    }

    node->value.state = opcode_state::lowered;
    return node->next;
}