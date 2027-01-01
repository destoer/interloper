LoweredReg graph_allocate_reg(GraphAlloc& alloc,Block& block,OpcodeNode* node, RegSlot reg, reg_arg_kind arg_kind);
OpcodeNode* rewrite_x86_fixed_arith_stack(GraphAlloc& alloc,Block& block, OpcodeNode* node);
OpcodeNode* rewrite_x86_fixed_shift_stack(GraphAlloc& alloc,Block& block, OpcodeNode* node);

OpcodeNode* rewrite_x86_fixed_arith(GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    if(alloc.stack_only)
    {
        return rewrite_x86_fixed_arith_stack(alloc,block,node);
    }

    auto& fixed = node->value.x86_fixed;

    const auto dst = fixed.dst.ir;
    const auto src = fixed.src.ir;

    // Rewrite dst
    fixed.dst.lower = graph_allocate_reg(alloc,block,node,dst,reg_arg_kind::dst);
    const auto dst_reg = fixed.dst.lower;

    // Rewrite flexible operand
    fixed.src.lower = graph_allocate_reg(alloc,block,node,src,reg_arg_kind::src);

    // Mark it with its real dst
    fixed.dst.lower = LoweredReg(x86_gpr::rax,reg_type::gpr);


    // RAX, is always the "dst" with RDX an implicit operand
    // What register we actually want the result out of varies.
    const auto mov = make_mov_gpr_lowered_instr(fixed.dst.lower,dst_reg);
    insert_at(block.list,node,mov);

    node->value.state = opcode_state::lowered;

    if(dst.kind != reg_kind::spec)
    { 
        const auto type = fixed.type;
        const bool rdx_out = type == x86_fixed_type::umod || type == x86_fixed_type::smod;
        const x86_gpr out_reg = rdx_out? x86_gpr::rdx : x86_gpr::rax;

        // Copy the out reg back into the real one.
        const auto mov = make_mov_gpr_lowered_instr(dst_reg,LoweredReg(out_reg,reg_type::gpr));
        node = insert_after(block.list,node,mov);
    }
    
    return node->next;
}   

OpcodeNode* rewrite_x86_fixed_shift(GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    if(alloc.stack_only)
    {
        return rewrite_x86_fixed_shift_stack(alloc,block,node);
    }

    auto& fixed = node->value.x86_fixed;
    const auto src = fixed.src.ir;
    const auto dst = fixed.dst.ir;

    // Allocate in src and dst
    fixed.src.lower = graph_allocate_reg(alloc,block,node,src,reg_arg_kind::src);
    fixed.dst.lower = graph_allocate_reg(alloc,block,node,dst,reg_arg_kind::dst_src);

    // Copy src into rcx and rewrite.
    const LoweredReg rcx = LoweredReg(x86_gpr::rcx,reg_type::gpr);
    const auto mov = make_mov_gpr_lowered_instr(rcx,fixed.src.lower);

    insert_at(block.list,node,mov);
    fixed.src.lower = rcx;

    node->value.state = opcode_state::lowered;
    
    return node->next;
}

OpcodeNode* lower_x86_fixed(GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    auto& fixed = node->value.x86_fixed;

    switch(fixed.type)
    {
        case x86_fixed_type::lsl:
        case x86_fixed_type::asr:
        case x86_fixed_type::lsr:
        {
            return rewrite_x86_fixed_shift(alloc,block,node);
        }

        case x86_fixed_type::udiv:
        case x86_fixed_type::sdiv:
        case x86_fixed_type::umod:
        case x86_fixed_type::smod:
        {
            return rewrite_x86_fixed_arith(alloc,block,node);
        }
    }

    assert(false);
    return node->next;
}