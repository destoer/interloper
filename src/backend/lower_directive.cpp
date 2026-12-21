load_type determine_load_type_from_reg_flags(u32 size, u32 flags);
store_type determine_store_type_from_reg_flags(u32 size, u32 flags);
Opcode make_load_struct(RegSlot dst, RegSlot base, load_type type);
Opcode make_store_struct(RegSlot src, RegSlot base, store_type type);

void lower_directive_regs(Directive& directive, const ConstLoweredRegSpan& regs)
{
    u32 src = 0;
    u32 dst = 0;
    u32 dst_src = 0;

    for(auto& operand : directive.operand)
    {
        switch(operand.type)
        {
            case directive_operand_type::dst_src:
            {
                operand = make_lowered_reg_operand(regs.dst_src[dst_src++]);
                break;
            }

            case directive_operand_type::dst:
            {
                operand = make_lowered_reg_operand(regs.dst[dst++]);
                break;
            }

            case directive_operand_type::src:
            {
                operand = make_lowered_reg_operand(regs.src[src++]);
                break;
            }

            default: break;
        }
    }
}


OpcodeNode* lower_directive_addr_pass(Interloper& itl, GraphAlloc& alloc,[[maybe_unused]] Block& block, OpcodeNode* node)
{
    auto& directive = node->value.directive;

    switch(directive.type)
    {

        case directive_type::alloc_local_array:
        {
            const u32 idx = directive.operand[1].imm;
            const lowered_reg_t dst = directive.operand[0].reg;

            ArrayAllocation &allocation = alloc.stack_alloc.array_allocation[idx];

            allocation.offset = finalise_offset(alloc.stack_alloc,allocation.offset,allocation.size);

            logln_reg(alloc,"final array offset {} = [{},{}] -> ({})",allocation.slot,allocation.size,allocation.count,allocation.offset);

            // NOTE: this is allways on the stack, globals handle their own allocation...
            node->value = make_lowered_lea_instr(dst,arch_sp(itl.arch),static_cast<u32>(spec_reg::null),1,allocation.offset + allocation.stack_offset);

            return node->next;
        }

        case directive_type::spill:
        {
            RegSlot slot = directive.operand[1].ir_reg;
            auto& reg = reg_from_slot(alloc,slot);

            const auto stack_offset = static_cast<s32>(directive.operand[2].imm);
            const lowered_reg_t src = directive.operand[0].reg;

            // write value back out into mem
            const auto [offset_reg,offset] = reg_offset(itl,reg,stack_offset);

            if(!(reg.flags & REG_FLOAT))
            {
                static constexpr std::array instr = {store_type::sb, store_type::sh, store_type::sw,store_type::sd};
                node->value = make_lowered_store_instr(src,offset_reg,offset,instr[log2(reg.size)]);
            }

            else
            {
                node->value = make_lowered_store_instr(src,offset_reg,offset,store_type::sf);
            }

            return node->next;
        }

        case directive_type::load:
        {
            const lowered_reg_t dst = directive.operand[0].reg;

            RegSlot slot = directive.operand[1].ir_reg;
            auto& reg = reg_from_slot(alloc,slot);

            const auto stack_offset = static_cast<s32>(directive.operand[2].imm);
            const auto [offset_reg,offset] = reg_offset(itl,reg,stack_offset);

            if(!(reg.flags & REG_FLOAT))
            {
                // reload the spilled var
                if(is_signed(reg))
                {
                    // word is register size (we dont need to extend it)
                    static constexpr std::array instr = {load_type::lsb, load_type::lsh, load_type::lsw,load_type::ld};

                    // this here does not otherwise need rewriting so we will emit SP directly
                    node->value = make_lowered_load_instr(dst,offset_reg,offset,instr[log2(reg.size)]);
                }

                // "plain data"
                // just move by size
                else
                {
                    static constexpr std::array instr = {load_type::lb, load_type::lh, load_type::lw,load_type::ld};

                    node->value = make_lowered_load_instr(dst,offset_reg,offset,instr[log2(reg.size)]);
                }
            }

            else
            {
                node->value = make_lowered_load_instr(dst,offset_reg,offset,load_type::lf);
            }

            return node->next;
        }
        
        default: break;
    }

    return node->next;
}

// Ignore ABI constraints, remove later.
OpcodeNode* remove_ignore_abi(OpcodeList& list, OpcodeNode* node)
{
    return remove(list,node);
}

OpcodeNode* lower_directive_reg_pass(Interloper& itl, GraphAlloc& alloc,Block& block, OpcodeNode* node)
{
    auto& directive = node->value.directive;

    switch(directive.type)
    {
        case directive_type::load_const_float: 
        {
            // grab the offset we want
            const auto pool_slot = directive.operand[1].pool;
            auto& section = pool_section_from_slot(itl.const_pool,pool_slot);

            const auto dst = directive.operand[0].ir_reg;
            const auto addr = make_addr(RegSlot(spec_reg::const_seg),section.offset);
            node->value = Opcode(make_addr_op<Load>(dst,addr,load_type::lf),opcode_state::ir);

            allocate_and_rewrite_opcode(alloc,block,node);
            return node->next;
        }

        case directive_type::load_func_addr:
        {
            // Just rewrite the dst for now
            allocate_and_rewrite_opcode(alloc,block,node);
            return node->next;
        }

        case directive_type::push_arg:
        {
            node->value = Opcode(make_reg1_src(directive.operand[0].ir_reg,reg1_src_type::push),opcode_state::ir);

            // adjust opcode for reg alloc
            allocate_and_rewrite_opcode(alloc,block,node);

            // variables now have to be accessed at a different offset
            // until this is corrected by clean call
            alloc.stack_alloc.stack_offset += GPR_SIZE;

            return node->next;
        }

        case directive_type::clean_args:
        {
            // clean up args
            const auto stack_clean = GPR_SIZE * directive.operand[0].imm;

            node->value = Opcode(make_arith_imm2(RegSlot(spec_reg::sp),stack_clean,arith_bin_op::add_t),opcode_state::ir);
            alloc.stack_alloc.stack_offset -= stack_clean;

            // adjust opcode for reg alloc
            allocate_and_rewrite_opcode(alloc,block,node);

            log(alloc.stack_alloc.print,"clean args: %x\n",stack_clean);

            return node->next;
        }

        case directive_type::alloc_stack:
        {
            const u32 size = directive.operand[0].imm;

            // nothing to do
            if(size == 0)
            {
                return remove(block.list,node);
            }

            node->value = Opcode(make_arith_imm2(RegSlot(spec_reg::sp),size,arith_bin_op::sub_t),opcode_state::ir);
            allocate_and_rewrite_opcode(alloc,block,node);

            alloc.stack_alloc.stack_offset += size;

            if(alloc.stack_alloc.print)
            {
                printf("allocate stack %x\n",size);
            }

            return node->next;
        }

        case directive_type::alloc_slot:
        {
            const auto slot = directive.operand[0].ir_reg;
            auto& reg = reg_from_slot(alloc,slot);

            const b32 force_lower = directive.operand[1].imm;

            logln_reg(alloc,"alloc slot: {} : {}",slot,force_lower? "forced" : "unforced");

            // explicitly force a stack alloc now
            if(force_lower && reg.segment == reg_segment::local)
            {
                stack_reserve_reg(alloc.stack_alloc,reg);
            }

            return remove(block.list,node);  
        }

        case directive_type::alloc_local_array:
        {
            const u32 size = directive.operand[1].imm;
            const u32 count = directive.operand[2].imm;
            const auto reg = directive.operand[0].ir_reg;

            const u32 offset = allocate_stack_array(alloc,reg,size,count);

            const auto directive = make_directive_two(directive_type::alloc_local_array,make_reg_operand(reg,ir_reg_type::dst),make_imm_operand(offset));
            node->value = directive;
            allocate_and_rewrite_opcode(alloc,block,node);

            return node->next;
        }

        case directive_type::alloc_global_array:
        {
            assert(false);
            break;
        }

        case directive_type::unlock_reg_set:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return remove_ignore_abi(block.list,node);
        }

        case directive_type::lock_reg_set:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return remove_ignore_abi(block.list,node);
        }

        case directive_type::lock_reg:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return remove_ignore_abi(block.list,node);
        }

        case directive_type::mov_unlock:
        {
            if(alloc.stack_only)
            {
                const auto reg = directive.operand[1].ir_reg;
                const auto dst = directive.operand[0].ir_reg;
                node->value = mov_reg_ir(dst,reg,reg_type::gpr);

                allocate_and_rewrite_opcode(alloc,block,node);
            }

            return node->next;
        }
        
        // These are for memory moves and are not relevant for the stack
        case directive_type::spill_slot:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return node->next;
        }

        case directive_type::reload_slot:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return node->next;
        }

        case directive_type::spill_func_bounds:
        {
            if(alloc.stack_only)
            {
                return remove(block.list,node);
            }

            return remove_ignore_abi(block.list,node);
        }

        case directive_type::reload_slot_to:
        {
            // Sugar to a load struct
            const auto dst = directive.operand[0].ir_reg;
            const auto base = directive.operand[1].ir_reg;
            const auto& ir_reg = reg_from_slot(alloc,base);

            const auto load_type = determine_load_type_from_reg_flags(ir_reg.size,ir_reg.flags);

            node->value = make_load_struct(dst,base,load_type);

            // Rewrite the same node
            return node;
        }

        case directive_type::spill_slot_to:
        {
            // Sugar a store struct
            const auto src = directive.operand[0].ir_reg;
            const auto base = directive.operand[1].ir_reg;
            const auto& ir_reg = reg_from_slot(alloc,base);

            const auto store_type = determine_store_type_from_reg_flags(ir_reg.size,ir_reg.flags);

            node->value = make_store_struct(src,base,store_type);

            // Rewrite the same node
            return node;
        }

        default:
        {
            allocate_and_rewrite_opcode(alloc,block,node);
            return node->next;
        }
    }

    return node;
}