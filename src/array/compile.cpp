

void compile_struct_decl_default(Interloper& itl, Function& func, const Struct& structure,AddrSlot addr_slot);


void default_construct_array(Interloper& itl, Function& func,ArrayType* type, AddrSlot addr_slot)
{
    // VLA just setup the struct
    if(is_runtime_size(type))
    {
        const auto zero = mov_imm_res(itl,func,0);

        store_addr_slot(itl,func,zero,addr_slot,GPR_SIZE,false);
        addr_slot.addr.offset += GPR_SIZE;

        store_addr_slot(itl,func,zero,addr_slot,GPR_SIZE,false);
        addr_slot.addr.offset += GPR_SIZE;
        return;
    }

    switch(type->contained_type->kind)
    {
        // We have arrays, just nest this
        case type_class::array_t:
        {
            auto* next_type = reinterpret_cast<ArrayType*>(type->contained_type);

            for(u32 i = 0; i < type->size; i++)
            {
                auto sub_addr = addr_slot;
                sub_addr.addr.offset += (i * next_type->sub_size);

                default_construct_array(itl,func,next_type,sub_addr);
            }

            break;
        }

        case type_class::struct_t:
        {
            // TODO: replace this with a zero_mem primitive
            // if the struct has no initializers
            const auto structure = struct_from_type(itl.struct_table,reinterpret_cast<StructType*>(type->contained_type));

            auto struct_addr = addr_slot;

            for(u32 i = 0; i < type->size; i++)
            {
                compile_struct_decl_default(itl,func,structure,struct_addr);
                struct_addr.addr.offset += structure.size;
            }

            break;
        }

        // Final plain values
        default:
        {
            const RegSlot ptr = collapse_struct_addr_res(itl,func,addr_slot);
            ir_zero(itl,func,ptr,type->size * type->sub_size);
            break;
        }
    }
}

void compile_array_init(Interloper& itl, Function& func, AstNode* node,ArrayType* type, AddrSlot *addr_slot);
void compile_struct_init(Interloper& itl, Function& func,AstNode* expr, StructType* struct_type,  AddrSlot* addr_slot);

void compile_array_initializer_list(Interloper& itl, Function& func, InitializerListNode* init_list,ArrayType* type, AddrSlot *addr_slot)
{
    if(is_runtime_size(type))
    {
        const auto data = compile_oper(itl,func,init_list->list[0]);

        store_addr_slot(itl,func,data.slot,*addr_slot,GPR_SIZE,false);
        addr_slot->addr.offset += GPR_SIZE;

        const auto len = compile_oper(itl,func,init_list->list[1]);

        store_addr_slot(itl,func,len.slot,*addr_slot,GPR_SIZE,false);
        addr_slot->addr.offset += GPR_SIZE;
        return;        
    }

    switch(type->contained_type->kind)
    {
        // Handle sub array
        case type_class::array_t:
        {
            // normal types
            for(AstNode* node : init_list->list)
            {
                compile_array_init(itl,func,node,reinterpret_cast<ArrayType*>(type)->contained_type,addr_slot);
            }
            break;
        }

        case type_class::struct_t:
        {
            // normal types
            for(AstNode* node : init_list->list)
            {
                compile_struct_init(itl,func,node,reinterpret_cast<StructType*>(type)->contained_type,addr_slot);
            }

            break;
        }

        default:
        {
            const u32 size = type_size(itl,type->contained_type);

            // normal types
            for(AstNode* node : init_list->list)
            {
                auto reg = compile_oper(itl,func,node);

                const TypedAddr dst_addr = {.addr_slot=*addr_slot,.type=type->contained_type};
                do_addr_store(itl,func,reg,dst_addr);
                addr_slot->addr.offset += size;
            }

            break;
        }
    }
}

void compile_array_init(Interloper& itl, Function& func, AstNode* node,ArrayType* type, AddrSlot *addr_slot)
{
    const u32 size = type_memory_size(itl,reinterpret_cast<Type*>(type));

    switch(node->type)
    {
        case ast_type::initializer_list:
        {
            compile_array_initializer_list(itl,func,reinterpret_cast<InitializerListNode*>(node),type,addr_slot);
            break;
        } 

        case ast_type::string:
        {
            auto* string_node = reinterpret_cast<StringNode*>(node);
            store_const_string(itl,func,string_node->string,addr_slot);
            break;
        }

        // Leave memory uninitialized
        case ast_type::no_init:
        {
            addr_slot->addr.offset += size;
            break;
        }

        default:
        {
            auto reg = compile_oper(itl,func,node);

            const TypedAddr dst_addr = {.addr_slot=*addr_slot,.type=reinterpret_cast<Type*>(type)};
            do_addr_store(itl,func,reg,dst_addr);
            addr_slot->addr.offset += size;
            break;
        }
    }
}


void compile_array_decl(Interloper& itl, Function& func, const DeclNode* decl_node, const Symbol& array)
{
    auto& reg = reg_from_slot(itl,func,array.reg_slot);

    // allocate fixed array if needed, and initialize it to its data pointer
    if(is_fixed_array(array.type))
    {
        const auto [arr_size,arr_count] = calc_arr_allocation(itl,array.type);

        // we have the allocation information now complete it
        switch(reg.segment)
        {
            case reg_segment::local:
            {
                alloc_local_array(itl,func,reg.reg_slot,arr_size,arr_count);
                break;
            }

            // just dump addr
            case reg_segment::global:
            {
                const u32 alloc_idx = allocate_global_array(itl.global_alloc,itl.symbol_table,reg.reg_slot,arr_size,arr_count);
                alloc_global_array(itl,func,reg.reg_slot,alloc_idx);
                break;
            }

            // constants should not go through this function!
            case reg_segment::constant:
            {
                assert(false);
                break;
            }
        }
    }

    // VLA allocate the struct
    else
    {
        alloc_slot(itl,func,reg.reg_slot,true);
    }

    auto addr_slot = is_runtime_size(array.type)? make_struct_addr(reg.reg_slot,0) : make_pointer_addr(reg.reg_slot,0);

    // Default init
    if(!decl_node->expr)
    {
        // VLA is a struct on the stack and must be treated as such
        default_construct_array(itl,func,reinterpret_cast<ArrayType*>(array.type),addr_slot);
        return;  
    }

    compile_array_init(itl,func,decl_node->expr,reinterpret_cast<ArrayType*>(array.type),&addr_slot);
}

TypedAddr compile_pointer_index(Interloper& itl, Function& func, IndexNode* index, RegSlot ptr_slot)
{
    AstNode* subscript_expr = index->indexes[0];

    Type* indexed_type = index->node.expr_type;

    const u32 size = type_size(itl,indexed_type);

    if(known_gpr_node(subscript_expr))
    {
        const u32 offset = subscript_expr->known_value.gpr * size;
        return TypedAddr {.addr_slot=make_pointer_addr(ptr_slot,offset),.type=indexed_type};        
    }

    const auto subscript = compile_oper(itl,func,subscript_expr);
    const AddrSlot addr = generate_indexed_pointer(itl,func,ptr_slot,subscript.slot,size,0);

    return TypedAddr {.addr_slot=addr,.type=indexed_type};    
}

AddrSlot make_addr_from_pointer(const PointerAddr pointer)
{
    return AddrSlot {.addr=pointer.addr,.struct_addr=false};
}


PointerAddr collapse_array_addr(Interloper& itl, Function& func, AddrSlot addr_slot)
{
    addr_slot = rescale_addr(itl,func,addr_slot);

    const RegSlot base = collapse_struct_addr_res(itl,func,addr_slot);
    return PointerAddr{ make_addr(base,0) };
}


// This takes a AddrSlot so that fixed size arrays are quick to access in sub indexed structs
TypedAddr compile_array_index(Interloper& itl, Function& func, IndexNode* index, ArrayType* array_type, const AddrSlot& addr_base)
{
    const u32 indexes = count(index->indexes);
    auto addr_slot = addr_base;

    for(u32 i = 0; i < indexes; i++)
    {
        const bool last_index = i == indexes - 1;
        
        // perform the indexing operation
        const u32 size = array_type->sub_size;

        AstNode* subscript = index->indexes[i];

        if(known_gpr_node(subscript))
        {
            addr_slot.addr.offset += subscript->known_value.gpr * size;

        }

        else
        {
            if(!is_null_reg(addr_slot.addr.index))
            {
                addr_slot = make_addr_from_pointer(collapse_array_addr(itl,func,addr_slot));
            }

            const auto src = compile_oper(itl,func,index->indexes[i]);
            addr_slot.addr.index = src.slot;
            addr_slot.addr.scale = size;
        }


        const bool contains_arr = is_array(array_type->contained_type);

        // vla and indexing is not finished need to load data ptr
        if(is_runtime_size(array_type))
        {
            // this is not the last index
            if(contains_arr && !last_index)
            {
                const auto tmp = new_tmp_ptr(func);

                PointerAddr pointer = collapse_array_addr(itl,func,addr_slot);
                load_ptr_addr(itl,func,tmp,pointer,GPR_SIZE,false,false);

                addr_slot = make_pointer_addr(tmp,0);
            }
        }

        // goto next subscript
        if(contains_arr)
        {
            array_type = reinterpret_cast<ArrayType*>(index_arr(array_type));
        }
    }

    // Final crush of the scale
    AddrSlot indexed_pointer = rescale_addr(itl,func,addr_slot);

    // return pointer to accessed type
    // NOTE: this can give out a fixed array pointer.
    // this needs conversion by the host into a VLA, this is not obtainable by
    // taking a pointer to an array,
    return TypedAddr{.addr_slot=indexed_pointer,.type=index->node.expr_type};     
}

TypedAddr index_arr(Interloper& itl, Function& func, IndexNode* index)
{
    auto& array = sym_from_slot(itl.symbol_table,index->sym_slot);

    switch(index->type)
    {
        case index_type::pointer:
        {
            return compile_pointer_index(itl,func,index,array.reg_slot);
        }

        case index_type::array:
        {
            const auto ptr_slot = load_arr_data(itl,func,array);
            const auto pointer_addr = make_pointer_addr(ptr_slot,0);
            return compile_array_index(itl,func,index,reinterpret_cast<ArrayType*>(array.type),pointer_addr);
        }
    }

    assert(false);
}

void compile_index(Interloper& itl, Function& func, AstNode* expr, RegSlot dst_slot)
{
    const auto index = index_arr(itl,func,reinterpret_cast<IndexNode*>(expr));

    // fixed array needs conversion by host
    if(is_fixed_array(index.type))
    {
        collapse_struct_addr(itl,func,dst_slot,index.addr_slot);
        return;
    }
    
    do_addr_load(itl,func,dst_slot,index);
}


enum class opt_reg_type
{
    reg_t,
    known_t,
    none_t,
};

struct OptReg
{
    union
    {
        RegSlot slot{};
        u64 value;
    };

    opt_reg_type type = opt_reg_type::none_t;
};

OptReg collapse_opt_node(Interloper& itl, Function& func, AstNode* node)
{
    if(!node)
    {
        return OptReg {};
    }

    if(known_gpr_node(node))
    {
        OptReg reg;
        reg.value = node->known_value.gpr;
        reg.type = opt_reg_type::known_t;
        return reg;
    }

    OptReg reg;
    reg.slot = compile_oper(itl,func,node).slot;
    reg.type = opt_reg_type::reg_t;

    return reg;
}

RegSlot sub_opt_reg(Interloper& itl, Function& func, RegSlot slot, const OptReg& reg)
{
    switch(reg.type)
    {
        case opt_reg_type::none_t: break;
        case opt_reg_type::known_t: slot = sub_imm_res(itl,func,slot,reg.value); break;
        case opt_reg_type::reg_t: slot = sub_res(itl,func,slot,reg.slot); break;
    }

    return slot;
}

RegSlot sub_u64_opt(Interloper& itl, Function& func, u64 value, const OptReg& reg)
{
    switch(reg.type)
    {
        case opt_reg_type::reg_t:
        {
            // I think there is something more clever we can do with a known value but leave it for now.
            const auto upper = mov_imm_res(itl,func,value);
            return sub_res(itl,func,upper,reg.slot);
        }

        case opt_reg_type::known_t:
        {
            return mov_imm_res(itl,func,value - reg.value);
        }

        case opt_reg_type::none_t: break;
    }
    
    // none (because of compiler bugs)
    return mov_imm_res(itl,func,value);
}

void compile_array_slice(Interloper& itl, Function& func, SliceNode* slice, const TypedAddr& addr, RegSlot dst_slot)
{
    const u32 data_size = type_size(itl,index_arr(addr.type));
    const auto lower = collapse_opt_node(itl,func,slice->lower);

    AddrSlot array_addr = addr.addr_slot;

    switch(lower.type)
    {
        case opt_reg_type::reg_t:
        {
            if(is_fixed_array(addr.type) && is_null_reg(array_addr.addr.index))
            {            
                array_addr.addr.index = lower.slot;
                array_addr.addr.scale = data_size;

                array_addr = rescale_addr(itl,func,array_addr);
            }

            else
            {
                RegSlot data_slot = load_arr_data(itl,func,addr);
                array_addr = generate_indexed_pointer(itl,func,data_slot,lower.slot,data_size,0);
            }


            const auto data_slot = collapse_struct_addr_res(itl,func,array_addr);
            store_arr_data(itl,func,dst_slot,data_slot);
            break;
        }
        
        case opt_reg_type::known_t:
        {
            const u32 offset = lower.value * data_size;

            if(is_fixed_array(addr.type))
            {
                array_addr.addr.offset += offset;
                const auto data_slot = collapse_struct_addr_res(itl,func,array_addr);
                store_arr_data(itl,func,dst_slot,data_slot);
            }

            else
            {
                auto data_slot = load_arr_data(itl,func,addr);
                data_slot = add_imm_res(itl,func,data_slot,offset);

                store_arr_data(itl,func,dst_slot,data_slot);
            }
            break;
        }

        case opt_reg_type::none_t:
        {
            const RegSlot data_slot = load_arr_data(itl,func,addr);
            store_arr_data(itl,func,dst_slot,data_slot);
            break;
        }
    }
    

    const auto upper = collapse_opt_node(itl,func,slice->upper);
    switch(upper.type)
    {
        case opt_reg_type::reg_t:
        {
            const auto data_len = sub_opt_reg(itl,func,upper.slot,lower);
            store_arr_len(itl,func,dst_slot,data_len);
            break; 
        }

        case opt_reg_type::known_t:
        {
            const auto data_len = sub_u64_opt(itl,func,upper.value,lower);
            store_arr_len(itl,func,dst_slot,data_len);
            break;
        }

        case opt_reg_type::none_t:
        {
            if(is_fixed_array(addr.type))
            {
                auto* array_type = reinterpret_cast<ArrayType*>(addr.type);
                const auto size = array_type->size;

                const auto data_len = sub_u64_opt(itl,func,size,lower);
                store_arr_len(itl,func,dst_slot,data_len);
            }

            else
            {
                auto data_len = load_arr_len(itl,func,addr);
                data_len = sub_opt_reg(itl,func,data_len,lower);
                store_arr_len(itl,func,dst_slot,data_len); 
            }

            break;
        }
    }
}

void compile_array_slice_expr(Interloper& itl, Function& func, AstNode* expr, RegSlot dst_slot)
{
    auto* slice = reinterpret_cast<SliceNode*>(expr);
    auto& arr = sym_from_slot(itl.symbol_table,slice->sym.slot.sym);

    compile_array_slice(itl,func,slice,typed_addr(arr),dst_slot);
}