Option<itl_error> access_struct_member(Interloper& itl, Type* ltype, AccessMember& member_access, const String& name)
{
    const auto member_opt = get_member(itl.struct_table,ltype,name);

    if(!member_opt)
    {
        return compile_error2(itl,itl_error::undeclared,"No such member {} for type %t",name,ltype);
    }

    const auto member = member_opt.value();
    member_access.member = member.index;
    member_access.expr_type = member.type;

    return option::none;
}

TypeResult type_check_access_struct_member(Interloper& itl, StructAccessNode* access, Type* ltype, AccessMember& member_access)
{
    switch(ltype->kind)
    {
        case type_class::struct_t:
        {
            member_access.type = member_access_type::struct_t;

            const auto access_err = access_struct_member(itl,ltype,member_access,member_access.name);
            if(access_err)
            {
                return *access_err;
            }
            
            return member_access.expr_type;
        }

        case type_class::array_t:
        {
            member_access.type = member_access_type::array_t;

            auto* array_type = reinterpret_cast<ArrayType*>(ltype);

            const auto old = member_access.type;

            const bool is_fixed = is_fixed_array(array_type);

            if(is_fixed && access->flags & STRUCT_TAKE_ADDR_FLAG)
            {
                return compile_error2(itl,itl_error::array_type_error,"Cannot take pointers on fixed array members");
            }

            if(member_access.name == "len")
            {
                if(is_fixed)
                {
                    access->node.known_value = KnownValue(array_type->size);
                }

                member_access.member = static_cast<u32>(array_member_access::len);
                return member_access.expr_type = is_fixed? itl.const_usize_type : itl.usize_type;
            }

            else if(member_access.name == "data")
            {
                if(old >= member_access_type::slice_t)
                {
                    return compile_error2(itl,itl_error::out_of_bounds,"Array data field is not indexable",member_access.name);
                }

                // Note a flag to prevent an illegal load in read_struct
                if(is_fixed)
                {
                    access->flags |= FIXED_ARRAY_ACCESS_DATA_FLAG;
                }

                member_access.member = static_cast<u32>(array_member_access::data);

                const u32 flags = is_fixed? TYPE_CONST_FLAG : 0;

                // This is never considered nullable. Arrays should be checked by size
                return member_access.expr_type = make_reference(itl,array_type->contained_type,flags);
            }

            return compile_error2(itl,itl_error::undeclared,"unknown array member {}",member_access.name);
        }

        case type_class::enum_t:
        {
            member_access.type = member_access_type::enum_t;
            
            auto enumeration = enum_from_type(itl.enum_table,reinterpret_cast<EnumType*>(ltype));
            if(!is_struct(enumeration.underlying_type))
            {
                return compile_error2(itl,itl_error::undeclared,"Enum {} is not an enum struct {}",ltype,enumeration.underlying_type);
            }

            const auto access_err = access_struct_member(itl,enumeration.underlying_type,member_access,member_access.name);
            if(access_err)
            {
                return *access_err;
            }
            
            return member_access.expr_type;            
        }


        default:
        {
            return compile_error2(itl,itl_error::struct_error,"{} is not a struct, enum or array",ltype);
        }
    }
}

TypeResult type_check_struct_initializer(Interloper& itl, StructInitializerNode* init)
{
    // Get structure
    auto struct_res = lookup_struct(itl,init->type_info);
    if(!struct_res)
    {
        return struct_res.error();
    }

    auto struct_type = *struct_res;
    auto& structure = struct_from_type(itl.struct_table,struct_type);

    switch(init->initializer->type)
    {
        case ast_type::initializer_list:
        {
            const auto init_err = type_check_struct_initializer_list(itl,reinterpret_cast<InitializerListNode*>(init->initializer),structure);
            if(init_err)
            {
                return *init_err;
            }
            break;
        }

            
        case ast_type::designated_initializer_list:
        {
            const auto init_err = type_check_struct_designated_initializer_list(itl,reinterpret_cast<Type*>(struct_type),reinterpret_cast<DesignatedListNode*>(init->initializer));
            if(init_err)
            {
                return *init_err;
            }
            break;
        }


        default:
        {
            compile_panic2(itl,itl_error::invalid_expr,"{} is not a valid expr for struct init",AST_INFO[static_cast<u32>(init->initializer->type)].name);
            break;
        }
    }

    // This may be used in a stmt needs an explicit assign
    return init->node.expr_type = reinterpret_cast<Type*>(struct_type);
}

TypeResult type_check_struct_initializer_expr(Interloper& itl, AstNode* expr)
{
    return type_check_struct_initializer(itl,reinterpret_cast<StructInitializerNode*>(expr));
}


Option<itl_error> type_check_struct_initializer_stmt(Interloper& itl,Function& func, AstNode* stmt)
{
    auto* struct_init = reinterpret_cast<StructInitializerNode*>(stmt);

    if(!struct_init->is_return)
    {
        return compile_error2(itl,itl_error::invalid_statement,"Struct initializer stmt must be for a return");
    }

    if(count(func.sig.return_type) != 1)
    {
        return compile_error2(itl,itl_error::invalid_statement,"Struct initializer stmt must be for a single return");
    }

    auto res = type_check_struct_initializer(itl,struct_init);
    if(!res)
    {
        return res.error();
    }

    // Type check against return
    return check_assign_init(itl,func.sig.return_type[0],*res);
}




TypeResult type_check_access_index_member(Interloper& itl, Type* ltype, AccessMember& member_access)
{
    auto* index = reinterpret_cast<IndexNode*>(member_access.expr);

    const auto access_err = access_struct_member(itl,ltype,member_access,index->name);
    if(access_err)
    {
        return *access_err;
    }

    const auto index_res = type_check_index_internal(itl,index,member_access.expr_type);
    if(!index_res)
    {
        return index_res;
    }

    member_access.expr_type = *index_res;
    index->node.expr_type = member_access.expr_type;

    return member_access.expr_type;
}

TypeResult type_check_access_slice_member(Interloper& itl, Type* ltype, AccessMember& member_access)
{
    auto* slice = reinterpret_cast<SliceNode*>(member_access.expr);

    const auto name = slice->sym.name;
    const auto access_err = access_struct_member(itl,ltype,member_access,name);
    if(access_err)
    {
        return *access_err;
    }
    
    if(!is_array(member_access.expr_type))
    {
        return compile_error2(itl,itl_error::array_type_error,"Cannot take slice on non array member {} {}",
            name,member_access.expr_type);
    }

    const auto slice_res = type_check_array_slice(itl,reinterpret_cast<ArrayType*>(member_access.expr_type), slice);
    if(!slice_res)
    {
        return slice_res;
    }

    member_access.expr_type = *slice_res;
    slice->node.expr_type = member_access.expr_type;
    slice->sym.slot.sym = {INVALID_HANDLE};
    slice->sym.slot.reg = RegSlot(spec_reg::null);

    return member_access.expr_type;
}


TypeResult type_check_struct_access(Interloper& itl, AstNode* expr)
{
    auto* struct_access = reinterpret_cast<StructAccessNode*>(expr);

    const auto expr_res = type_check_expr(itl,struct_access->expr);
    if(!expr_res)
    {
        return expr_res;
    }

    // currently accessed type
    Type* ltype = *expr_res;

    for(AccessMember& member_access : struct_access->members)
    {
        // Automatically dereference any reference
        if(is_pointer(ltype))
        {
            if(!is_reference(ltype))
            {
                return compile_error2(itl,itl_error::pointer_type_error,"Cannot dereference a nullable pointer for struct access {}",ltype);
            }

            ltype = deref_pointer(ltype);
        }

        switch(member_access.type)
        {
            case member_access_type::index_t:
            {
                // Check we have this member and then update the type
                const auto access_res = type_check_access_index_member(itl,ltype,member_access);
                if(!access_res)
                {
                    return access_res;
                }

                ltype = *access_res;
                break;          
            }

            case member_access_type::slice_t:
            {
                // Check we have this member and then update the type
                const auto access_res = type_check_access_slice_member(itl,ltype,member_access);
                if(!access_res)
                {
                    return access_res;
                }

                ltype = *access_res;
                break;     
            }

            // Simple case just grab the name
            default:
            {
                // Check we have this member and then update the type
                const auto access_res = type_check_access_struct_member(itl,struct_access,ltype,member_access);
                if(!access_res)
                {
                    return access_res;
                }

                ltype = *access_res;
                break;
            }
        }
    }

    return ltype;
}


Option<itl_error> type_check_struct_initializer_list_item(Interloper& itl, Type* ltype, AstNode* node)
{
    switch(node->type)
    {
        case ast_type::initializer_list:
        {
            const auto sub_init_err = type_check_initializer_list(itl,ltype,reinterpret_cast<InitializerListNode*>(node));
            if(sub_init_err)
            {
                return sub_init_err;
            }
            break;
        }

        case ast_type::designated_initializer_list:
        {
            const auto sub_init_err = type_check_struct_designated_initializer_list(itl,ltype,reinterpret_cast<DesignatedListNode*>(node));
            if(sub_init_err)
            {
                return sub_init_err;
            }

            break;
        }

        default: 
        {
            const auto err = type_check_init_expr(itl,ltype,node);
            if(err)
            {
                return err;
            }

            break;
        }
    }
    
    return option::none;
}


Option<itl_error> type_check_struct_designated_initializer_list(Interloper& itl, Type* ltype, DesignatedListNode* init_list)
{
    if(!is_struct(ltype))
    {
        return compile_error2(itl,itl_error::struct_error,"Expected struct for designated list node got {}",ltype);
    }

    auto& structure = struct_from_type(itl.struct_table,reinterpret_cast<StructType*>(ltype));

    const u32 member_size = count(structure.members);
    BitSet set = make_bit_set(member_size);

    for(auto& initializer : init_list->initializer)
    {
        const u32* member_idx = lookup(structure.member_map,initializer.name);
        if(!member_idx)
        {
            destroy_bit_set(set);
            return compile_error2(itl,itl_error::struct_error,"No such member {} in structure {}",initializer.name,structure.name);
        }

        initializer.member = *member_idx;

        // Note that we have seen this member
        set_bit_set(set,initializer.member);
        const auto member = structure.members[initializer.member];

        const auto err = type_check_struct_initializer_list_item(itl,member.type,initializer.expr);
        if(err)
        {
            destroy_bit_set(set);
            return err;
        }
    } 

    if(set.count != member_size)
    {
        destroy_bit_set(set);
        return compile_error2(itl,itl_error::struct_error,"struct designated initializer missing initializer expected {} got {}",member_size,set.count);
    }

    destroy_bit_set(set);
    return option::none;    
}

// This intentionally doesn't take a reference for the struct to prevent UAF bugs when new structures are being added.
Option<itl_error> type_check_struct_initializer_list(Interloper& itl, InitializerListNode* init_list, const Struct structure)
{
    const u32 node_len = count(init_list->list);
    const u32 member_size = count(structure.members);

    if(node_len != member_size)
    {
        return compile_error2(itl,itl_error::undeclared,"Struct initializer missing initializer expected {} got {}",member_size,node_len);
    }

    for(u32 i = 0; i < node_len; i++)
    {
        AstNode* node = init_list->list[i];
        auto& member = structure.members[i];

        const auto err = type_check_struct_initializer_list_item(itl,member.type,node);
        if(err)
        {
            return err;
        }
    }

    return option::none;
}

Option<itl_error> check_struct_init_ref(Interloper& itl, Type* type)
{
    if(!is_struct(type))
    {
        return option::none;
    }

    const auto& structure = struct_from_type(itl.struct_table,reinterpret_cast<StructType*>(type));

    if(structure.holds_refs)
    {
        // TODO: This should list members
        return compile_error2(itl,itl_error::pointer_type_error,"Struct {} holds refences and cannot be default initialized",type);
    }

    return option::none;
}