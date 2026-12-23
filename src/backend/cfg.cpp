#include <math.h>

Block make_block(LabelSlot label_slot,BlockSlot block_slot,ArenaAllocator* list_allocator)
{
    Block block;

    block.list = make_list<Opcode>(list_allocator);
    block.label_slot = label_slot;
    block.block_slot = block_slot;

    return block;
}

BlockSlot new_block(ArenaAllocator* list_allocator,Function& func,LabelSlot label_slot)
{
    const u32 handle = count(func.emitter.program);
    const BlockSlot block_slot = block_from_idx(handle);

    push_var(func.emitter.program,make_block(label_slot,block_slot,list_allocator));
    
    const auto new_size = count(func.emitter.program);
    grow_bit_set(func.emitter.has_func_exit,new_size);

    return block_slot; 
}

String label_name(SymbolTable& table,u32 slot)
{
    // NOLINTNEXTLINE
    char name[40];
    const u32 len = sprintf(name,"L%d",slot);

    return make_string(*table.string_allocator,name,len);
}

BlockSlot new_basic_block(Function& func, SymbolTable& table, ArenaAllocator* list_allocator)
{
    const u32 label_count = count(table.label_lookup);

    const LabelSlot label_slot = add_label(table,label_name(table,label_count));
    const BlockSlot block_slot = new_block(list_allocator,func,label_slot);

    // offset is the block slot until full resolution
    table.label_lookup[label_slot.handle].offset = block_slot.handle;

    return block_slot;   
}

BlockSlot new_basic_block(Interloper &itl,Function &func)
{
    return new_basic_block(func,itl.symbol_table,&itl.list_allocator);
}


BlockSlot block_from_idx(u32 v)
{
    BlockSlot slot;

    slot.handle = v;

    return slot;
}

BlockSlot cur_block(Function& func)
{
    return block_from_idx(count(func.emitter.program) - 1);
}

Block& block_from_slot(Function& func, BlockSlot slot)
{
    return func.emitter.program[slot.handle];
}

BlockSlot block_from_label(Interloper& itl, LabelSlot slot)
{
    const auto label = label_from_slot(itl.symbol_table.label_lookup,slot);

    return block_from_idx(label.offset);
}



bool test_block_set(const BitSet& bit_set,BlockSlot slot)
{
    return test_bit_set(bit_set,slot.handle);
}

void add_block_exit(Function& func,BlockSlot slot, BlockSlot exit)
{
    // once we have exited the func everything else is unreachable
    if(test_block_set(func.emitter.has_func_exit,slot))
    {
        return;
    }

    auto& block = block_from_slot(func,slot);
    push_var(block.exit,exit);

    // add entry to our target block
    auto& exit_block = block_from_slot(func,exit);
    push_var(exit_block.entry,slot);
}

void remove_block_exit(Function& func, BlockSlot slot, BlockSlot exit)
{
    auto& block = block_from_slot(func,slot);

    // remove exit
    remove_unordered_key(block.exit,exit);


    // remove entry as well
    auto& exit_block = block_from_slot(func,exit);
    remove_unordered_key(exit_block.entry,slot);
}

void add_func_exit(Function& func, BlockSlot slot)
{
    auto& block = block_from_slot(func,slot);

    // if this block exits then we cant actually reach any other blocks
    for(auto& exit : block.exit)
    {
        remove_block_exit(func,slot,exit);
    }

    set_bit_set(func.emitter.has_func_exit,slot.handle);
    block.flags |= REACH_FUNC_EXIT | HAS_FUNC_EXIT;
}

b32 has_func_exit(Function& func, BlockSlot slot)
{
    return test_block_set(func.emitter.has_func_exit,slot);
}

b32 can_reach_exit(Function& func, BlockSlot slot)
{
    return test_block_set(func.emitter.reach_func_exit,slot);
}

void add_branch_exit(Function& func, BlockSlot slot)
{
    auto& block = block_from_slot(func,slot);
    block.flags |= BRANCH_EXIT;
}

void add_cond_exit(Function& func,BlockSlot slot, BlockSlot target, BlockSlot fall)
{
    add_branch_exit(func,slot);
    add_block_exit(func,slot,target);
    add_block_exit(func,slot,fall);
}


BlockSlot add_fall(Interloper& itl,Function& func)
{
    const auto cur = cur_block(func);

    const BlockSlot exit = new_basic_block(itl,func);
    add_block_exit(func,cur,exit);

    return exit;
}

void check_block_branch(Function& func, BlockSlot& block_slot)
{
    auto& block = block_from_slot(func,block_slot);
    block.branch_count += 1;

    if(block.branch_count > 1)
    {
        crash_and_burn("Basic block has too many branches: at L%d\n",block.label_slot.handle);
    }
}

void emit_cond_branch(Interloper& itl,Function& func, BlockSlot block,BlockSlot target,BlockSlot fall, RegSlot reg_slot, branch_cond_type type)
{
    const auto& target_block = block_from_slot(func,target);

    const Opcode opcode = make_branch_cond(reg_slot,target_block.label_slot,type);
    emit_block_internal(itl,func,block,opcode);

    // build links into the cfg 
    add_cond_exit(func,block,target,fall);

    check_block_branch(func,block);
}

void branch_nez(Interloper& itl,Function& func, BlockSlot block,BlockSlot target,BlockSlot fall, RegSlot reg_slot)
{
    emit_cond_branch(itl,func,block,target,fall,reg_slot,branch_cond_type::nez);
}

void branch_eqz(Interloper& itl,Function& func, BlockSlot block,BlockSlot target,BlockSlot fall, RegSlot reg_slot)
{
    emit_cond_branch(itl,func,block,target,fall,reg_slot,branch_cond_type::eqz);
}

void emit_branch(Function& func, BlockSlot block_slot,BlockSlot target)
{
    const auto& target_block = block_from_slot(func,target);

    const Opcode opcode = make_branch_label(branch_type::branch,target_block.label_slot);

    auto& block = block_from_slot(func,block_slot);
    append(block.list,opcode);
    add_block_exit(func,block_slot,target);
    add_branch_exit(func,block_slot);

    check_block_branch(func,block_slot);
}

struct BlockWorkList
{
    Array<BlockSlot> to_visit;
    BitSet seen;
};

void destroy_block_worklist(BlockWorkList& work_list)
{
    destroy_arr(work_list.to_visit);
    destroy_bit_set(work_list.seen);
}


bool push_worklist(BlockWorkList& work_list, BlockSlot slot)
{
    if(!set_bit_set(work_list.seen,slot.handle))
    {
        return false;
    }

    push_var(work_list.to_visit,slot);
    return true;
}


void reset_block_worklist(BlockWorkList& work_list, BlockSlot slot)
{
    clear_arr(work_list.to_visit);
    clear_bit_set(work_list.seen);

    push_worklist(work_list,slot);
}


BlockWorkList make_block_worklist(const Function& func)
{
    BlockWorkList work_list;

    work_list.seen = make_bit_set(count(func.emitter.program));
    return work_list;
}

BlockWorkList make_block_worklist(const Function& func, BlockSlot entry)
{
    BlockWorkList work_list = make_block_worklist(func);
    push_worklist(work_list,entry);

    return work_list;
}


void append_worklist(BlockWorkList& work_list, const Array<BlockSlot>& list)
{
    for(const BlockSlot slot : list)
    {
        push_worklist(work_list,slot);
    }
}

void connect_node(Function& func,BlockWorkList& work_list, BlockSlot slot)
{
    // Reset the worklist with our current block entry
    // We do this to avoid making extra allocations.
    reset_block_worklist(work_list,slot);
    auto& block = block_from_slot(func,slot);
    
    // Destroy any existing links
    destroy_bit_set(block.links);
    block.links = make_bit_set(count(func.emitter.program));

    // while we still have unseen nodes
    while(work_list.to_visit)
    {
        // get next scan
        const BlockSlot cur = pop(work_list.to_visit);
        const auto& scan_block = block_from_slot(func,cur);

        // Propagate existing information
        bit_set_union(work_list.seen,scan_block.links);

        // iter over edges add any unseen
        for(const auto& edge_slot : scan_block.exit)
        {
            push_worklist(work_list,edge_slot);
        }
    }

    // If our links have any blocks that can reach an exit then assume we can
    // We will check this is true for all links later.
    if(test_bit_set_intersection(block.links,func.emitter.reach_func_exit))
    {
        set_bit_set(func.emitter.reach_func_exit,slot.handle);
        block.flags |= REACH_FUNC_EXIT;
    }

    // If we have ourself as a link then we are in a loop
    if(test_block_set(block.links,slot))
    {
        set_bit_set(func.emitter.in_loop,slot.handle);
        block.flags |= IN_LOOP;
    }

    bit_set_union(block.links,work_list.seen);
}


void print_ir_set(Interloper& itl, Function& func, const LocalRegSet& reg_set, const char* tag)
{
    printf("%s: {",tag);

    for(const auto& slot : reg_set)
    {
        const auto &reg = reg_from_local(func.local,slot);
        print_reg_name_internal(reg,itl.symbol_table);
        printf(",");
    }

    printf("}\n");
}

void print_block_connection(Function& func, const Array<BlockSlot> con, const char* tag)
{
    printf("%s: {",tag);

    for(const BlockSlot block_slot : con)
    {
        auto& block = block_from_slot(func, block_slot);
        printf("L%d,",block.label_slot.handle);
    }

    printf("}\n");
}

void dump_cfg(Interloper& itl, Function& func)
{
    // empty function we are done!!
    if(!count(func.emitter.program))
    {
        return;
    }

    printf("\ncfg for function %s:\n",func.name.buf);

    BlockSlot start = block_from_idx(0);
    BlockWorkList work_list = make_block_worklist(func,start);
    
    while(work_list.to_visit)
    {
        const BlockSlot cur = pop(work_list.to_visit);
        const auto& block = block_from_slot(func,cur); 

        // print cur
        printf("\nL%d:\n",block.label_slot.handle);
        printf("flags: %x\n",block.flags);

        print_block_connection(func,block.entry,"entry: ");

        print_ir_set(itl,func,block.use,"use: ");
        print_ir_set(itl,func,block.def,"def: ");
        print_ir_set(itl,func,block.live_in,"live in: ");
        print_ir_set(itl,func,block.live_out,"live out: ");

        print_block_connection(func,block.exit,"exit: ");

        // add any we haven't seen for a print
        append_worklist(work_list,block.exit);     
    }

    destroy_block_worklist(work_list);
}


// after we have finished emitting the IR we need to mark which nodes can be reached
// from any one node
void connect_flow_graph(Function& func)
{
    // We are about to compute these grow the sets.
    const u32 new_size = count(func.emitter.program);
    grow_bit_set(func.emitter.reach_func_exit,new_size);
    grow_bit_set(func.emitter.in_loop,new_size);

    // Any block that has an exit can reach one.
    bit_set_union(func.emitter.reach_func_exit,func.emitter.has_func_exit);

    BlockWorkList work_list = make_block_worklist(func);

    for(s32 b = count_s32(func.emitter.program) - 1; b >= 0; b--)
    {
        const BlockSlot slot = block_from_idx(b);
        connect_node(func,work_list,slot);
    }

    destroy_block_worklist(work_list);
}


Array<Block> ordered_cfg(Function& func)
{
    Array<Block> in_order = copy_array(func.emitter.program);

    // // Emit blocks in terms of increasing PC
    // heap_sort(in_order,[](const Block& v1, const Block& v2)
    // {
    //     return v1.pc_start > v2.pc_start;
    // });

    return in_order;
}