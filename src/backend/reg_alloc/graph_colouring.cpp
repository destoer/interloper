// https://www.lighterra.com/papers/graphcoloring/
// https://www.epfl.ch/labs/lamp/wp-content/uploads/2019/01/acc14_10_register-allocation_4.pdf

#include "backend/reg_alloc/reg_allocator.cpp"
#include "backend/reg_alloc/stack_only_alloc.cpp"
#include "backend/reg_alloc/liveness.cpp"

void init_regs(GraphAlloc& alloc);


GraphAlloc make_graph_alloc(b32 print,b32 stack_only, b32 debug, RegTable local, SymbolTable* table,arch_target arch)
{
    GraphAlloc alloc;

    alloc.print = print;
    alloc.stack_alloc = make_stack_alloc(print);

    alloc.arch = arch;
    alloc.local = local;
    alloc.table = table;
    alloc.stack_only = stack_only;
    alloc.debug = debug;

    init_regs(alloc);

    alloc.fpr.free_set_full = alloc.fpr.local.free_set;
    alloc.fpr.type = reg_type::fpr;

    alloc.gpr.free_set_full = alloc.gpr.local.free_set;
    alloc.gpr.type = reg_type::gpr;

    return alloc;
}

void destroy_graph_alloc(GraphAlloc& alloc)
{
    destroy_stack_alloc(alloc.stack_alloc);
}


LoweredReg graph_allocate_var(GraphAlloc& alloc,Block& block,OpcodeNode* node, RegSlot slot, reg_arg_kind arg_kind)
{
    if(alloc.stack_only)
    {
        return stack_allocate_and_rewrite_var(alloc,block,node,slot,arg_kind);
    }

    const auto& reg = reg_from_slot(alloc,slot);
    return LoweredReg(find_allocation(alloc,reg,node),ir_rtype(reg));
}


LoweredReg graph_allocate_reg(GraphAlloc& alloc,Block& block,OpcodeNode* node, RegSlot reg, reg_arg_kind arg_kind)
{
    switch(reg.kind)
    {
        case reg_kind::local:
        case reg_kind::global:
        {
            return graph_allocate_var(alloc,block,node,reg,arg_kind);
        }

        // Just resolve the register the upper level allocator
        // should have handled the constraints for us.
        case reg_kind::spec:
        {
            return LoweredReg(special_reg_to_reg(alloc.arch,reg.spec),spec_rtype(reg.spec));
        }
    }

    unreachable();
}

void graph_allocate_reg_span(GraphAlloc& alloc,Block& block,OpcodeNode* node, const ConstSpan<RegSlot>& regs, 
    reg_arg_kind arg_kind, Span<LoweredReg>& lowered)
{
    for(auto& reg : regs)
    {
        lowered[lowered.size++] = graph_allocate_reg(alloc,block,node,reg,arg_kind);
    }
}


ConstLoweredRegSpan graph_allocate_registers(GraphAlloc& alloc,Block& block,OpcodeNode* node, const ConstIrRegSpan& ir_reg)
{
    blank_lowered_reg_span(alloc.lowered_reg);

    graph_allocate_reg_span(alloc,block,node,ir_reg.src,reg_arg_kind::src,alloc.lowered_reg.src);
    graph_allocate_reg_span(alloc,block,node,ir_reg.dst_src,reg_arg_kind::dst_src,alloc.lowered_reg.dst_src);
    graph_allocate_reg_span(alloc,block,node,ir_reg.dst,reg_arg_kind::dst,alloc.lowered_reg.dst);

    return ConstLoweredRegSpan(alloc.lowered_reg);
}


struct VariableGraphNode
{
    b32 unallocated = false;
    lowered_reg_t colour = REG_FREE;
    LocalRegSet adjacent_set;
    Array<LocalSlot> adjacent_list; 
    LocalSlot slot{};
    u64 fixed_set = 0;
    u64 held_set = 0;
};

struct SpillCost
{
    LocalSlot slot = {INVALID_HANDLE};
    u32 cost = 0;
};

struct VariableGraph
{
    Array<VariableGraphNode> node;

    // Nodes we are currently ignoring and need to color later
    LocalRegSet to_colour_set;
    Array<LocalSlot> to_colour_list;

    LocalRegSet to_spill_set;
    Array<LocalSlot> to_spill_list;

    Array<SpillCost> spill_cost;
    u32 spilled_registers = 0;
    u32 in_memory = 0;
};

VariableGraph make_variable_graph(GraphAlloc& alloc)
{
    auto& local = alloc.local;

    VariableGraph graph;
    resize(graph.node,count(local.registers));
    resize(graph.spill_cost,count(local.registers));

    for(u32 n = 0; n < count(graph.node); n++)
    {
        auto& node = graph.node[n];
        node.adjacent_set = make_local_reg_set(local);
        node.slot = {n};
    }

    graph.to_colour_set = make_local_reg_set(local);
    graph.to_spill_set = make_local_reg_set(local);

    return graph;
}

void destroy_variable_graph(VariableGraph& graph)
{
    for(auto& node : graph.node)
    {
        destroy_local_reg_set(node.adjacent_set);
        destroy_arr(node.adjacent_list);
    }

    destroy_arr(graph.node);
    destroy_arr(graph.spill_cost);

    destroy_local_reg_set(graph.to_colour_set);
    destroy_arr(graph.to_colour_list);

    destroy_local_reg_set(graph.to_spill_set);
    destroy_arr(graph.to_spill_list);
}


void build_interference_graph(VariableGraph& graph,GraphAlloc& alloc, ProgramRange& program)
{
    for(auto& node : graph.node)
    {
        auto& var = program.var[node.slot.handle];

        // This node was never updated ignore it.
        if(!var.range)
        {
            graph.in_memory += 1;
            node.unallocated = true;
            continue;
        }

        for(auto& other : program.var)
        {
            if(other.slot == var.slot)
            {
                continue;
            }

            // TODO: Can add a edge to the other node here for speed
            if(live_ranges_overlap(var.range,other.range))
            {
                add(node.adjacent_set,other.slot);
                push_var(node.adjacent_list,other.slot);
            }
        }

        auto& file = get_register_file(alloc,node.slot);

        // If this variable overlaps with a point where a register is restricted
        // then it cannot use it.
        for(u32 i = 0; i < MACHINE_REG_SIZE; i++)
        {
            if(live_ranges_overlap(var.range,file.held_range[i]))
            {
                node.held_set |= (1ULL << i);
            }
        }

        // Cache fixed set now we have run liveness analysis
        auto& ir_reg = reg_from_local(alloc.local,node.slot);
        node.fixed_set = ir_reg.fixed_set;
    }
}

void calc_spill_costs(VariableGraph& graph, GraphAlloc& alloc)
{
    for(u32 v = 0; v < count(graph.node); v++)
    {
        graph.spill_cost[v].slot = {v};
        const auto& ir_reg = reg_from_local(alloc.local,graph.node[v].slot);
        // Cost is maximum if already spilled
        if(is_spilled(ir_reg))
        {
            graph.spill_cost[v].cost = U32_MAX;
            continue;
        }

        // Total access according to loop depth / degree of node
        const u32 degree = count(graph.node[v].adjacent_list);
        graph.spill_cost[v].cost = ir_reg.spill_cost;

        if(degree > 1)
        {
            graph.spill_cost[v].cost /= degree;
        }
    }

    heap_sort(graph.spill_cost,[](const SpillCost& v1, const SpillCost& v2)
    {
        return v1.cost > v2.cost;
    });
}

u32 get_filtered_degree(VariableGraph& graph, VariableGraphNode& node)
{
    u32 count = 0;

    for(const auto& adjacent : node.adjacent_list)
    {
        if(!contains(graph.to_colour_set,adjacent))
        {
            count += 1;
        }
    }

    return count;
}

void push_slot_to_colour(VariableGraph& graph, LocalSlot slot)
{
    add(graph.to_colour_set,slot);
    push_var(graph.to_colour_list,slot);
}

void simplify_prune_nodes(VariableGraph& graph, GraphAlloc& alloc)
{
    // Prune the graph so the nodes with the highest level of interference are colored first.
    // this is done by pushing the nodes with the lowest level of interference first.
    // so that when we come to colour the graph nodes that at most have k-1 colours are colored last.
    // where we will have a free colour to use.

    b32 modified = true;
    
    // Remove all nodes with less than k colors.
    
    // TODO: Probably better doing this selectively against nodes we have just modified.
    // but this will be foolproof for now.
    while(modified)
    {
        modified = false;
        for(auto& node : graph.node)
        {
            if(contains(graph.to_colour_set,node.slot) || node.unallocated)
            {
                continue;
            }

            auto& file = get_register_file(alloc,RegSlot(node.slot));

            // Add to list of nodes that are ignored if it has a degree less than max
            // this means that when we re add it, we should have a colour spare.
            if(get_filtered_degree(graph,node) < file.max_colours)
            {
                push_slot_to_colour(graph,node.slot);
                modified = true;
            }
        }
    }
}

void simplify(VariableGraph& graph, GraphAlloc& alloc)
{
    b32 done = false;

    while(!done)
    {
        done = true;
        simplify_prune_nodes(graph,alloc);

        // If the there are variables still unqueued for colouring if means one has a higher degree than our available colours
        // and we may have to spill it, pick one and add it as a candidate.
        // we will not spill it yet as it may turn out some of its incident nodes share the same colour and we can colour it anyways.
        if((count(graph.node) - graph.in_memory) != count(graph.to_colour_list))
        {
            for(u32 v = 0; v < count(graph.spill_cost); v++)
            {
                const auto& spill_cost = graph.spill_cost[v];
                auto& node = graph.node[spill_cost.slot.handle];

                if(contains(graph.to_colour_set,node.slot) || node.unallocated)
                {
                    continue;
                }

                push_slot_to_colour(graph,node.slot);
                break;
            }
            done = false;
        }
    }
}

bool select_colours(VariableGraph& graph, GraphAlloc& alloc)
{
    while(graph.to_colour_list)
    {
        const auto slot = pop(graph.to_colour_list);

        auto& ir_reg = reg_from_local(alloc.local,slot);
        auto& file = get_register_file(alloc,ir_reg);

        LocalRegisterFile local = make_local_reg_file(file);

        auto& node = graph.node[slot.handle];

        u64 restricted_set = node.held_set;

        logln_reg(alloc,"Attempting to allocate {} with register constraints {}",slot,RegSet(node.fixed_set,file.type));

        // Look at all its adjacent nodes deallocate any used colours
        for(auto& adjacent_slot : node.adjacent_list)
        {
            const auto& adjacent = graph.node[adjacent_slot.handle];

            // If we need fixed registers in any adjacent node then none of them get it
            restricted_set |= adjacent.fixed_set;

            if(adjacent.colour != REG_FREE && !contains(graph.to_spill_set,slot))
            {
                remove_reg(local,adjacent.colour);
            }
        }

        logln_reg(alloc,"{} free {} restricted {}",slot,RegSet(local.free_set,file.type),RegSet(restricted_set,file.type));

        // Remove restricted registers from allocation.
        // Any that are fixed at this PC should not be allocated.
        local.free_set &= ~restricted_set;


        // Finally allocate and colour this node.
        // TODO: There is probably a more clever way of coloring this.
        // Have a look at clique colouring.
        const auto lower = alloc_reg(file,local,node.fixed_set);

        // If we cant colour the node mark it as one we need to spill.
        if(lower.reg == FFS_EMPTY)
        {
            logln_reg(alloc,"{} is being spilled",node.slot);
            node.colour = REG_FREE;

            add(graph.to_spill_set,slot);
            push_var(graph.to_spill_list,slot);
        }

        else
        {
            node.colour = lower.reg;
            logln_reg(alloc,"{} allocated to {}",node.slot,reg_name(alloc.arch,file.type,node.colour));
        }
    }

    // If there is nothing left to colour we are good to go
    return count(graph.to_spill_list) == 0;
}

void setup_passing_constraints(GraphAlloc& alloc, Function& func)
{
    insertion_type insert_type = insertion_type::before;

    auto &entry = func.emitter.program[0];

    OpcodeNode* node = entry.list.start;

    // Deal with fixed registers
    if(func.sig.locked_regs)
    {
        // TODO: Deal with locks for fpr
        const auto set = RegSet(func.sig.locked_regs,reg_type::gpr);

        const auto lock_set = make_directive_one(directive_type::lock_reg_set, make_reg_set_operand(set));
        node = insert_at(entry.list,node,lock_set);

        for(auto& fixed : func.sig.fixed_args)
        {
            auto& reg = reg_from_slot(alloc,fixed.slot);
            
            // Ensure this is spilled instantly to the stack
            if(reg.flags & ALIASED && !alloc.stack_only)
            {
                const auto spill = make_spill_slot_to(RegSlot(fixed.spec),fixed.slot);
                node = insert_after(entry.list,node,spill);
                continue;
            }

            const auto mov_unlock = make_mov_unlock(fixed.slot,fixed.spec);
            node = insert_after(entry.list,node,mov_unlock);
        }

        insert_type = insertion_type::after;
    }

    if(alloc.stack_only)
    {
        return;
    }

    // Deal with loading any args off the stack into its register
    // Run through the function args and deal with any live vars on the stack
    // TODO: Is there a better way of avoiding a load if we are going to split the ranges?
    for(u32 a = 0; a < count(func.sig.args_reg); a++)
    {
        if(is_set(func.sig.locked_args,a))
        {
            continue;
        }

        const auto reg = func.sig.args_reg[a];
        auto& ir_reg = reg_from_slot(alloc,reg);

        if(!stored_in_mem(ir_reg))
        {
            const auto reload = make_reload_slot_to(reg,reg);
            node = insert_node(entry.list,node,reload,insert_type);
        }
    }
}


void graph_allocate(GraphAlloc& alloc,Interloper& itl, Function& func)
{
    setup_passing_constraints(alloc,func);

    // Don't need to do pre computation for stack allocation
    if(alloc.stack_only)
    {
        return;
    }

    bool done = false;

    while(!done)
    {
        // First we need a flat view of the program, so we can build variable ranges.
        // TODO: Do this once by adding spill code on odd boundaries.
        number_cfg(func);

        VariableGraph graph = make_variable_graph(alloc);
        ProgramRange program = make_linear_program(alloc);

        // Run liveness analysis and actually build the ranges
        find_program_ranges(itl,func,alloc,program);

        build_interference_graph(graph,alloc,program);
        calc_spill_costs(graph,alloc);

        simplify(graph,alloc);

        done = select_colours(graph,alloc);

        if(!done)
        {
            // TODO: Do we have to spill everything?
            for(auto& spill : graph.to_spill_list)
            {
                auto& ir_reg = reg_from_local(alloc.local,spill);
                ir_reg.flags |= SPILLED;
                logln_reg(alloc,"Rewriting as spill {}",spill);
            }

            correct_aliased_regs(itl,func);
            // This has been invalidated recopy it
            alloc.local = func.local;

            // Now we have spilled rerun the entire process.
            // TODO: Look at preserving and extending these arrays
            destroy_variable_graph(graph);
            destroy_linear_program(program);

            continue;
        }

        else
        {
            // Run through and assign the registers
            for(const auto& node : graph.node)
            {
                if(node.colour != REG_FREE)
                {
                    auto& reg = reg_from_local(alloc.local,node.slot);
                    // TODO: For now we are always allocating for the entire range.
                    RegAllocation alloc = {.reg=node.colour,.start=0x0,.end=U32_MAX};
                    push_var(reg.global_alloc,alloc);
                }
            }

            destroy_linear_program(program);
            destroy_variable_graph(graph);
        }
    }
}
