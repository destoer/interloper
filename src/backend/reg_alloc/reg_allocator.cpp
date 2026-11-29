#include "backend/reg_alloc/register_file.cpp"
#include "backend/lower_reg.cpp"

GraphAlloc make_graph_alloc(b32 print,b32 stack_only, b32 debug, RegTable local, SymbolTable* table,arch_target arch);
void destroy_graph_alloc(GraphAlloc& alloc);
ConstLoweredRegSpan graph_allocate_registers(GraphAlloc& alloc,Block& block,OpcodeNode* node, const ConstIrRegSpan& ir_reg);
void graph_allocate(GraphAlloc& alloc,Interloper& itl, Function& func);

Reg& reg_from_slot(GraphAlloc& alloc, LocalSlot slot)
{
    return reg_from_local(alloc.local,slot);
}

Reg& reg_from_slot(GraphAlloc& alloc, RegSlot slot)
{
    return reg_from_slot(*alloc.table,alloc.local,slot);
}


void allocate_and_rewrite_opcode(GraphAlloc& alloc, Block& block, OpcodeNode* node)
{
    const auto ir_span = opcode_ir_reg_span(node->value,alloc.ir_reg);
    const auto lowered_reg_span = graph_allocate_registers(alloc,block,node,ir_span);

    auto& opcode = node->value;
    lower_opcode(alloc,opcode,lowered_reg_span);
}

OpcodeNode* allocate_opcode_reg_pass(Interloper& itl,Function &func, GraphAlloc& alloc, Block& block, OpcodeNode* node)
{
    UNUSED(func); 

    const auto& opcode = node->value;

    switch(opcode.group)
    {
        case op_group::x86_fixed:
        {
            node = lower_x86_fixed(alloc,block,node); 
            break;
        }

        case op_group::directive:
        {
            node = lower_directive_reg_pass(itl,alloc,block,node);
            break;   
        }

        default:
        {
            allocate_and_rewrite_opcode(alloc,block,node);
            node = node->next;
            break;
        }
    }

    return node;
}

OpcodeNode* allocate_opcode_addr_pass(Interloper& itl,Function &func, GraphAlloc& alloc, Block& block, OpcodeNode* node, const Opcode& stack_clean)
{
    UNUSED(func); UNUSED(itl); UNUSED(alloc); UNUSED(stack_clean);

    const auto& opcode = node->value;

    switch(opcode.group)
    {
        case op_group::unary_reg2:
        {
            auto& unary = opcode.unary_reg2;

            switch(unary.type)
            {
                case unary_reg2_op::mov_gpr_reg:
                case unary_reg2_op::mov_fpr_reg:
                {
                    if(unary.dst.reg == unary.src.reg)
                    {
                        return remove(block.list,node);
                    }
                }

                default: break;
            }

            return node->next;
        }

        case op_group::implicit:
        {
            const auto& implicit = opcode.implicit;
            if(implicit.type != implicit_type::ret)
            {
                return node->next;
            }

            // Normal sub emit before pops
            if(alloc.stack_alloc.stack_size)
            {
                insert_at(block.list,node,stack_clean);
            }

            // make sure callee restore comes after stack clean

            // NOTE: as floats were last thing saved, they are the first to restore
            OpcodeNode* float_node = emit_popm_float(itl,block,node,alloc.fpr.saved_set);
            emit_popm(itl,block,float_node,alloc.gpr.saved_set);


            if(itl.debug)
            {
                insert_at(block.list,node,make_lowered_implicit_instr(implicit_type::leave));
            }

            return node->next;
        }

        case op_group::addrof:
        {
            return lower_struct_addr_pass2<Lea>(itl,alloc,node,opcode.addrof);
        }


        case op_group::load_struct:
        {
            return lower_struct_addr_pass2<Load>(itl,alloc,node,opcode.load_struct);
        }

        case op_group::store_struct:
        {
            return lower_struct_addr_pass2<Store>(itl,alloc,node,opcode.store_struct);
        }

        case op_group::directive:
        {
            return lower_directive_addr_pass(itl,alloc,block,node);
        }

        default:
        {
            node = node->next;
            break;
        }
    }

    return node;
}


void allocation_reg_pass(Interloper& itl,Function &func, GraphAlloc& alloc)
{
    
    for(u32 b = 0; b < count(func.emitter.program); b++)
    {
        auto& block = func.emitter.program[b];

        log(alloc.print,"\nprocessing L%d:\n\n",block.label_slot.handle);


        OpcodeNode *node = block.list.start;
        
        while(node)
        {
            node = allocate_opcode_reg_pass(itl,func,alloc,block,node);

            // In a stack alloc we are actively using the allocation sets
            // and we need to reset them every instruction
            if(alloc.stack_only)
            {
                reset_register_files(alloc);
            }
        }
    }
}

void allocation_addr_pass(Interloper& itl,Function &func, GraphAlloc& alloc)
{
    // Figure out how large a stack we need and put everything on it
    finish_stack_alloc(alloc);

    log(alloc.stack_alloc.print,"calling stack size: %d\n",func.sig.call_stack_size + GPR_SIZE);

    auto& entry = func.emitter.program[0];
    const u32 SP = arch_sp(itl.arch);
    const u32 FP = arch_fp(itl.arch);

    // iterate over the function by here and add callee cleanup at every ret
    // and insert the stack offsets and load and spill directives

    // RA is callee saved
    const u32 CALLEE_GPR_SAVED_MASK = (
        1 << arch_rv(alloc.arch) | 
        1 << special_reg_to_reg(alloc.arch,spec_reg::a1) |
        1 << special_reg_to_reg(alloc.arch,spec_reg::a2)
    );

    // RA is callee saved
    const u32 CALLEE_FPR_SAVED_MASK = (1 << arch_frv(alloc.arch));

    // we dont want to save these on start
    if(func.name != "start")
    {
        // Return address
        u32 frame_offset = 1;

        // make sure callee saved regs are not saved inside the func
        alloc.gpr.saved_set = alloc.gpr.used_set & ~(CALLEE_GPR_SAVED_MASK | (1 << SP));
        if(itl.debug)
        {
            alloc.gpr.saved_set = deset_bit(alloc.gpr.saved_set,FP);
            // Push fp
            frame_offset += 1;
        }

        alloc.fpr.saved_set = alloc.fpr.used_set & ~(CALLEE_FPR_SAVED_MASK);

        // return addr + saved regs + call stack
        const u32 call_align = frame_offset + popcount(alloc.gpr.saved_set) + popcount(alloc.fpr.saved_set) + (func.sig.call_stack_size / GPR_SIZE);

        // add pad to align the stack on the correct boundary
        if(call_align & 1 && !func.leaf_func)
        {
            log(alloc.stack_alloc.print,"adding + GPR_SIZE padding to align stack\n");
            alloc.stack_alloc.stack_size += GPR_SIZE;
        }
    }


    const u32 save_count = popcount(alloc.gpr.saved_set) + popcount(alloc.fpr.saved_set);

    log(alloc.print,"saved registers: %d (0x%x) (0x%x)\n",save_count,alloc.gpr.saved_set,alloc.fpr.saved_set);


    alloc_args(func,alloc,itl.symbol_table,GPR_SIZE * save_count);

    // entry point does not need to preserve regs
    auto& start_block = func.emitter.program[0];

    auto float_node = emit_pushm(itl,start_block,start_block.list.start,alloc.gpr.saved_set);
    auto alloc_node = emit_pushm_float(itl,start_block,float_node,alloc.fpr.saved_set);

    // only allocate a stack if we need it
    if(alloc.stack_alloc.stack_size)
    {
        insert_at(entry.list,alloc_node,make_lowered_arith_imm2_instr(SP,alloc.stack_alloc.stack_size,arith_bin_op::sub_t));
    }


    // Insert the frame pointer options at the front
    if(itl.debug)
    {
        auto frame_node = insert_front(entry.list,make_lowered_reg1_src_instr(FP,reg1_src_type::push));
        insert_after(entry.list,frame_node,make_mov_gpr_lowered_instr(FP,SP));
    }


    const auto stack_clean = make_lowered_arith_imm2_instr(SP,alloc.stack_alloc.stack_size,arith_bin_op::add_t);

    for(u32 b = 0; b < count(func.emitter.program); b++)
    {
        auto& block = func.emitter.program[b];

        auto node = block.list.start;

        while(node)
        {
            node = allocate_opcode_addr_pass(itl,func,alloc,block,node,stack_clean);
        }
    }

    destroy_graph_alloc(alloc);
}

void setup_passing_constraints(Function& func)
{
    if(!func.sig.locked_regs)
    {
        return;
    }

    auto &entry = func.emitter.program[0];
    const auto lock_set = make_directive_one(directive_type::lock_reg_set, make_reg_set_operand(func.sig.locked_regs));
    
    OpcodeNode* node = insert_at(entry.list,entry.list.start,lock_set);

    // Setup calling convention
    for(auto& fixed : func.sig.fixed_args)
    {
        const auto mov_unlock = make_mov_unlock(fixed.slot,fixed.spec);
        node = insert_after(entry.list,node,mov_unlock);
    }
}

void allocate_registers(Interloper& itl,Function &func)
{
    auto alloc = make_graph_alloc(itl.print_reg_allocation,itl.stack_alloc,itl.debug,
        func.local,&itl.symbol_table,itl.arch);


    log(alloc.print,"allocating registers for %s\n",func.name.buf);

    graph_allocate(alloc,itl,func);

    // override with function stack alloc
    alloc.stack_only |= func.stack_alloc;

    // Done after allocation pass to ensure these instructions are first!
    setup_passing_constraints(func);

    if(itl.print_ir)
    {
        putchar('\n');
        dump_ir(itl,func,itl.symbol_table);
    }

    allocation_reg_pass(itl,func,alloc);
    allocation_addr_pass(itl,func,alloc);

    if(itl.print_ir)
    {
        dump_ir(itl,func,itl.symbol_table);
    }
}