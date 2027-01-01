
struct VariableRange : LiveRange
{
    BlockSlot block_slot = {INVALID_HANDLE};
};

// TODO: Probably want a complete range for optimization reasons.
struct VariableLive
{
    LocalSlot slot = {INVALID_HANDLE};
    Array<VariableRange> range;
};

struct ProgramRange
{
    Array<VariableLive> var;
};


enum class usage_type
{
    use,
    def
};

ProgramRange make_linear_program(GraphAlloc& alloc)
{
    ProgramRange program;

    resize(program.var,count(alloc.local.registers));
    for(u32 v = 0; v < count(program.var); v++)
    {
        program.var[v].slot = {v};
    }

    return program;
}

void destroy_linear_program(ProgramRange& program)
{
    for(auto& var : program.var)
    {
        destroy_arr(var.range);
    }

    destroy_arr(program.var);
}

void number_cfg(Function& func)
{
    u32 pc = 0;

    // Add in increments of two so we can insert 
    // spills/loads on odd addresses.
    for(auto& block : func.emitter.program)
    {
        block.pc_start = pc;
        pc += 2;

        for(auto& node : block.list)
        {
            node.value.pc = pc;
            pc += 2;
        }

        block.pc_end = pc;
    }
}

template <typename T>
concept RangeLike = requires(T t) {
    { t.start } -> std::same_as<u32&>;
    { t.end } -> std::same_as<u32&>;
};

template<RangeLike T, RangeLike Y> 
bool live_range_overlaps(const T& v1, const Y& v2)
{
    return v1.start <= v2.end && v1.end >= v2.start;
}

template<RangeLike T, RangeLike Y> 
bool live_ranges_overlap(const Array<T>& var, const Array<Y>& other)
{
    for(const auto& range : var)
    {
        for(const auto& other_range: other)
        {
            if(live_range_overlaps(range,other_range))
            {
                return true;
            }
        }   
    }

    return false;
}


void collapse_ranges(VariableLive& variable)
{
    // TODO: There will be more efficient ways to do this
    for(u32 r = 0; r < count(variable.range) - 1; )
    {
        auto& cur = variable.range[r];
        auto& next = variable.range[r + 1];

        if(live_range_overlaps(cur,next))
        {
            cur.end = max(cur.end,next.end);
            cur.start = min(cur.start,next.start);
            remove_out_of_place(variable.range,r+1);
        }

        else
        {
            r++;
        }
    }
}

void update_range(ProgramRange& program, LocalSlot slot, Block& block,u32 pc)
{
    auto& variable = program.var[slot.handle];

    const b32 def = contains(block.def,slot);

    // If this is the first range or we have just hit a def then we need to create a new range
    if(!variable.range || (def && variable.range[count(variable.range) - 1].block_slot != block.block_slot))
    {
        resize_end(variable.range,1);
    }

    auto& range = variable.range[count(variable.range) - 1];

    if(pc < range.start)
    {
        range.block_slot = block.block_slot;
        range.start = pc;
    }

    range.end = std::max(range.end,pc);
    collapse_ranges(variable);
}

void update_regs_range(ProgramRange& program, Block& block, u64 pc, const ConstSpan<RegSlot>& regs)
{
    for(const auto& reg : regs)
    {
        if(reg.kind != reg_kind::local)
        {
            continue;
        }

        update_range(program,reg.local,block,pc);
    }
}


constexpr double INNER_LOOP_ACCESS_SCALE = 10.0;


void handle_src_regs(Function& func, Block& block, const ConstSpan<RegSlot>& src_span)
{
    for(const auto& src : src_span)
    {
        // Only interested in local registers
        if(src.kind != reg_kind::local)
        {
            continue;
        }

        const auto local = src.local;
        auto& ir_reg = reg_from_local(func,local);

        ir_reg.spill_cost += static_cast<u32>(pow(INNER_LOOP_ACCESS_SCALE,block.loop_depth));

        // ir reg, that is not stored in memory
        if(!stored_in_mem(ir_reg) && !contains(block.def,local))
        {
            // used as src, without a def -> use
            add(block.use,local); 
        }
    }
}


void handle_dst_regs(Function& func, Block& block, const ConstSpan<RegSlot>& dst_span)
{
    for(const auto& dst : dst_span)
    {
        // Only interested in local registers
        if(dst.kind != reg_kind::local)
        {
            continue;
        }

        const auto local = dst.local;
        auto& ir_reg = reg_from_local(func,local);

        ir_reg.spill_cost += static_cast<u32>(pow(INNER_LOOP_ACCESS_SCALE,block.loop_depth));

        // used as dst before use, def 
        if(!stored_in_mem(ir_reg) && !contains(block.use,local))
        {
            add(block.def,local);
        }
    }
}


void compute_use_def(Interloper& itl,Function& func)
{
    // each block
    for(auto& block : func.emitter.program)
    {
        block.live_in = make_local_reg_set(func.local);
        block.live_out = make_local_reg_set(func.local);
        block.def = make_local_reg_set(func.local);
        block.use = make_local_reg_set(func.local);

        // ignore empty blocks
        if(!block.list.start)
        {
            continue;
        }
        
        // run a pass on the block
        for(const OpcodeNode& node : block.list)
        {
            const auto regs = opcode_ir_reg_span(node.value,itl.reg_span);

            handle_src_regs(func,block,regs.src);
            handle_src_regs(func,block,regs.dst_src);

            handle_dst_regs(func,block,regs.dst);
        }

        // if block has a use of a var it must be an input
        // computed here for speed rather than in liveness func
        bit_set_union(block.live_in.bit_set,block.use.bit_set);        
    }
}

BlockSlot find_last_reachable_block(Function& func)
{
    // Find last node that is reachable from the first node
    const BlockSlot entry_slot = block_from_idx(0);
    auto& entry_block = block_from_slot(func,entry_slot);

    const auto bit = bit_set_last(entry_block.links);
    return block_from_idx(bit.value());
}


void destroy_block_use_def(Block& block)
{
    destroy_local_reg_set(block.def);
    destroy_local_reg_set(block.use);
}

void destroy_block_liveness(Block& block)
{
    destroy_local_reg_set(block.live_in);
    destroy_local_reg_set(block.live_out);
}

void destroy_liveness_info(Function& func)
{
    for(auto& block : func.emitter.program)
    {
        destroy_block_use_def(block);
        destroy_block_liveness(block);
        destroy_bit_set(block.links);
    }
}


void compute_var_live(Interloper& itl, Function& func)
{
    // empty function we are done!!
    if(!count(func.emitter.program))
    {
        return;
    }

    destroy_liveness_info(func);

    connect_flow_graph(func); 

    // first compute a use def chain for each block
    compute_use_def(itl,func);

    const auto last_reachable_block = find_last_reachable_block(func);

    // run a liveness pass
    BlockWorkList work_list = make_block_worklist(func);

    // backprop until we get no changes to account for loops!
    b32 modified = true;

    while(modified)
    {
        modified = false;
        reset_block_worklist(work_list,last_reachable_block);

        // run pass on cur block
        while(work_list.to_visit)
        {
            const BlockSlot cur = pop(work_list.to_visit);
            auto& block = block_from_slot(func,cur);

            // used as a use -> input
            // NOTE: computed above in use def for speed 
            // as it will not change from propagation
            // set_union(block.input,block.use);

            // input of exit -> output
            for(const auto& block_slot : block.exit)
            {
                const auto& exit = block_from_slot(func,block_slot);
                modified |= bit_set_union(block.live_out.bit_set,exit.live_in.bit_set);
            }

            // finally if there is no def for an output 
            // then it must be an input (the value must arise somewhere)  
            modified |= bit_set_difference(block.live_in.bit_set,block.live_out.bit_set,block.def.bit_set);

            append_worklist(work_list,block.entry);
            append_worklist(work_list,block.exit);
        }
    }

    destroy_block_worklist(work_list);


    if(itl.print_ir)
    {
        dump_cfg(itl,func);
    }
}

// TODO: This is not ergonomic to use in places fix it.

void mark_fixed_use(GraphAlloc& alloc, RegisterFile& file, RegSlot slot, lowered_reg_t reg)
{
    mark_used(file,reg);

    if(slot.kind != reg_kind::local)
    {
        return;
    }

    const auto local = slot.local;
    auto& ir_reg = reg_from_local(alloc.local,local);
    ir_reg.fixed_set |= (1ULL << reg);

    logln_reg(alloc,"Marked fixed register {} {} <- {} {}",local.handle,slot,reg_name(alloc.arch,ir_reg,reg),RegSet(ir_reg.fixed_set,ir_rtype(ir_reg)));
}

void mark_fixed_use(GraphAlloc& alloc, RegSlot slot, spec_reg spec)
{
    auto& file = get_register_file(alloc,slot);
    const auto reg = special_reg_to_reg(alloc.arch,spec);
    mark_fixed_use(alloc,file,slot,reg);
}

void add_fixed_range(RegisterFile& file, lowered_reg_t reg, u32 start, u32 end)
{
    mark_used(file,reg);
    const LiveRange range = {.start=start,.end=end};
    push_var(file.held_range[reg],range);
}


void add_fixed_range(GraphAlloc& alloc, spec_reg spec, u32 start, u32 end)
{
    auto& file = get_register_file(alloc,spec);
    const auto reg = special_reg_to_reg(alloc.arch,spec);
    add_fixed_range(file,reg,start,end);
}


void start_fixed_range(RegisterFile& file, lowered_reg_t reg, u32 start)
{
    add_fixed_range(file,reg,start,start);
}

void start_fixed_range(GraphAlloc& alloc, spec_reg spec, u32 start)
{
    add_fixed_range(alloc,spec,start,start);
}


void end_fixed_range(RegisterFile& file, lowered_reg_t reg, u32 end)
{
    auto& range = file.held_range[reg];
    range[count(range)-1].end = end;
}


void handle_directive_locks(GraphAlloc& alloc, const Opcode& opcode)
{
    const auto& directive = opcode.directive; 

    switch(directive.type)
    {
        case directive_type::unlock_reg_set:
        {
            const auto reg_set = directive.operand[0].reg_set;
            auto& file = get_register_file(alloc,reg_set.type);

            for(lowered_reg_t reg = 0; reg < MACHINE_REG_SIZE; reg++)
            {
                if(is_set(reg_set.set,reg))
                {
                    end_fixed_range(file,reg,opcode.pc);
                }
            }

            break;
        }

        case directive_type::lock_reg_set:
        {
            const auto reg_set = directive.operand[0].reg_set;
            auto& file = get_register_file(alloc,reg_set.type);
            for(lowered_reg_t reg = 0; reg < MACHINE_REG_SIZE; reg++)
            {
                if(is_set(reg_set.set,reg))
                {
                    start_fixed_range(file,reg,opcode.pc);
                }
            }

            break;
        }

        case directive_type::lock_reg:
        {
            start_fixed_range(alloc,directive.operand[0].ir_reg.spec,opcode.pc);            
            break;
        }

        case directive_type::mov_unlock:
        {
            const auto spec = directive.operand[1].ir_reg.spec;
            const auto reg = special_reg_to_reg(alloc.arch,spec);
            auto& file = get_register_file(alloc,spec);
            end_fixed_range(file,reg,opcode.pc);
            mark_fixed_use(alloc,directive.operand[0].ir_reg,spec);
            break;
        }

        case directive_type::mov_lock:
        {
            // This is locked AFTER the instruction
            const auto spec = directive.operand[0].ir_reg.spec;
            mark_fixed_use(alloc,directive.operand[1].ir_reg,spec);
            start_fixed_range(alloc,spec,opcode.pc + 1);
            break;
        }

        default: break;
    }
}


void spill_func_bounds(GraphAlloc& alloc, const Opcode& opcode)
{
    const auto& abi = get_abi_info(alloc.arch);

    // TODO: Clean this up with a callee saved bitset.
    // (Probably want to go back to spill func bounds we do want to be able to allocate into these registers)
    // we just want to avoid doing so...

    // Mark all arg regs as used
    for(u32 a = 0; a < abi.gpr_arg_count; a++)
    {
        add_fixed_range(alloc.gpr,abi.gpr_arg[a],opcode.pc,opcode.pc);
    }

    // for(u32 a = 0; a < abi.fpr_arg_count; a++)
    // {
    //     add_fixed_range(alloc.gpr,abi.fpr_arg[a],opcode.pc,opcode.pc);
    // }


    // And the return register
    add_fixed_range(alloc.gpr,abi.gpr_rv,opcode.pc,opcode.pc);
    add_fixed_range(alloc.fpr,abi.fpr_rv,opcode.pc,opcode.pc);
}

void handle_branch_label(GraphAlloc& alloc,  const Opcode& opcode)
{
    const auto& branch = opcode.branch_label;
    if(branch.type != branch_type::call)
    {
        return;
    }

    spill_func_bounds(alloc,opcode);
}

void handle_branch_reg(GraphAlloc& alloc,  const Opcode& opcode)
{
    const auto& branch = opcode.branch_reg;
    if(branch.type != branch_type::call)
    {
        return;
    }

    spill_func_bounds(alloc,opcode);
}

void handle_x86_fixed_locks(GraphAlloc& alloc, const Opcode& opcode)
{
    const auto& fixed = opcode.x86_fixed;
    switch(fixed.type)
    {
        case x86_fixed_type::lsl:
        case x86_fixed_type::asr:
        case x86_fixed_type::lsr:
        {
            mark_fixed_use(alloc,alloc.gpr,fixed.src.ir,x86_gpr::rcx);
            break;
        }

        case x86_fixed_type::udiv:
        case x86_fixed_type::sdiv:
        {
            mark_fixed_use(alloc,alloc.gpr,fixed.dst.ir,x86_gpr::rax);
            add_fixed_range(alloc.gpr,x86_gpr::rdx,opcode.pc,opcode.pc);
            break;
        }

        // TODO: This is legal but may not be exactly efficient when we can put it into rax
        // and then use it from rdx from then on
        case x86_fixed_type::umod:
        case x86_fixed_type::smod:
        {
            mark_fixed_use(alloc,alloc.gpr,fixed.dst.ir,x86_gpr::rdx);
            add_fixed_range(alloc.gpr,x86_gpr::rax,opcode.pc,opcode.pc);
            break;
        }
    }
}

void handle_opcode_locks(GraphAlloc& alloc, const Opcode& opcode)
{
    switch(opcode.group)
    {
        case op_group::directive:
        {
            handle_directive_locks(alloc,opcode);
            break;
        }

        case op_group::branch_label:
        {
            handle_branch_label(alloc,opcode);
            break;
        }

        case op_group::branch_reg:
        {
            handle_branch_reg(alloc,opcode);
            break;
        }

        case op_group::x86_fixed:
        {
            handle_x86_fixed_locks(alloc,opcode);
            break;
        }

        default: break;
    }
}

void find_program_ranges(Interloper& itl, Function& func, GraphAlloc& alloc, ProgramRange& program)
{
    compute_var_live(itl,func);

    // for each block
    for(auto& block : func.emitter.program)
    {
        for(const LocalSlot slot : block.live_in)
        {
            update_range(program,slot,block,block.pc_start);
        }

        // for each opcode
        for(const OpcodeNode& node : block.list)
        {
            const auto& opcode = node.value;
            handle_opcode_locks(alloc,opcode);

            const auto regs = opcode_ir_reg_span(opcode,itl.reg_span);

            update_regs_range(program,block,opcode.pc,regs.src);
            update_regs_range(program,block,opcode.pc,regs.dst_src);

            // dst only regs have have a later pc
            update_regs_range(program,block,opcode.pc + 1,regs.dst);
        }

        for(const LocalSlot slot : block.live_out)
        {
            update_range(program,slot,block,block.pc_end);
        }
    }
}