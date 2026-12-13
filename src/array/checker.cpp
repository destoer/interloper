
#include "interloper.h"
TypeResult type_check_pointer_index(Interloper& itl, IndexNode* index, PointerType* ptr_type)
{
    if(ptr_type->type.flags & TYPE_CONST_STRUCT_ARG_FLAG)
    {
        return compile_error(itl,itl_error::pointer_type_error,"Cannot index struct value reference %t",reinterpret_cast<Type*>(ptr_type));
    }

    if(ptr_type->pointer_kind == pointer_type::nullable)
    {
        return compile_error(itl,itl_error::pointer_type_error,"Cannot index a nullable pointer");
    }

    const u32 indexes = count(index->indexes);

    if(indexes != 1)
    {
        return compile_error(itl,itl_error::pointer_type_error,"Expected single index for pointer");
    }

    const auto index_res = type_check_expr(itl,index->indexes[0]);
    if(!index_res)
    {
        return index_res;
    }

    const Type* subscript_type = *index_res;

    if(!is_integer(subscript_type))
    {
        return compile_error(itl,itl_error::int_type_error,"Expected integral expr for pointer subscript got %t",subscript_type);
    }

    return ptr_type->contained_type;
}

TypeResult type_check_array_index_internal(Interloper& itl, IndexNode* index,ArrayType* array_type)
{
    Type* accessed_type = nullptr;

    const u32 indexes = count(index->indexes);

    for(u32 i = 0; i < indexes; i++)
    {
        AstNode* subscript = index->indexes[i];

        const auto subscript_res = type_check_expr(itl,subscript);
        if(!subscript_res)
        {
            return subscript_res;
        }

        const auto subscript_type = *subscript_res;
        if(!is_integer(subscript_type))
        {
            return compile_error(itl,itl_error::int_type_error,"Expected integral expr for array subscript got %t",subscript_type);
        }

        const bool last_index = i == indexes - 1;
        
        if(known_gpr_node(subscript))
        {
            const auto subscript_value = subscript->known_value.gpr; 

            // We know both the bounds and subscript check the access is in range.
            if(is_fixed_array(array_type))
            {
                if(subscript_value >= array_type->size)
                {
                    return compile_error(itl,itl_error::out_of_bounds,"Array subscript(%d) [%d] is out of bounds for array of size %d",
                        i,subscript_value,array_type->size);
                }
            }
        }


        if(last_index)
        {
            accessed_type = index_arr(array_type);
        }

        // goto next subscript
        else if(!is_array(array_type->contained_type))
        {
            return compile_error(itl,itl_error::out_of_bounds,"Out of bounds indexing for array %S (%d:%d)",index->name,i,indexes);  
        }

        else
        {
            array_type = reinterpret_cast<ArrayType*>(index_arr(array_type));
        }
    }

    return accessed_type;
}

TypeResult type_check_index_internal(Interloper& itl, IndexNode* index, Type* type)
{
    switch(type->kind)
    {
        case type_class::array_t:
        {
            index->type = index_type::array;
            return type_check_array_index_internal(itl,index,reinterpret_cast<ArrayType*>(type));
        }

        case type_class::pointer_t:
        {
            index->type = index_type::pointer;
            return type_check_pointer_index(itl,index,reinterpret_cast<PointerType*>(type));
        }

        default:
        {
            return compile_error(itl,itl_error::array_type_error,"Expected array or pointer for index got %t",type);        
        }
    }
}

TypeResult type_check_array_index(Interloper& itl, AstNode* expr)
{
    auto* index = reinterpret_cast<IndexNode*>(expr);

    const auto arr_ptr = get_sym(itl.symbol_table,index->name);

    if(!arr_ptr)
    {
        return compile_error(itl,itl_error::undeclared,"Array '%S' used before declaration",index->name);     
    }

    const auto arr = *arr_ptr;

    index->sym_slot = arr.sym_slot;

    return type_check_index_internal(itl,index,arr.type);
}

Option<itl_error> type_check_array_initializer(Interloper& itl, InitializerListNode* init_list, ArrayType* type);

Option<itl_error> type_check_nested_array_initializer(Interloper& itl, InitializerListNode* init_list, ArrayType* type)
{
    auto* next_arr = reinterpret_cast<ArrayType*>(type->contained_type);

    const u32 size = type->size;
    const u32 node_len = count(init_list->list);

    if(size != node_len)
    {
        return compile_error(itl,itl_error::missing_initializer,"array %t expects %d initializers got %d",type,size,node_len);
    }        

    for(AstNode* node: init_list->list)
    {
        // descend each sub initializer until we hit one containing values
        // for now we are just gonna print them out, and then we will figure out how to emit the inialzation code
        switch(node->type)
        {
            case ast_type::initializer_list:
            {
                const auto traverse_err = type_check_array_initializer(itl,reinterpret_cast<InitializerListNode*>(node),next_arr);
                if(traverse_err)
                {
                    return traverse_err;
                }
                break;
            }

            // TODO: This should probably just hit the bottom case and have type checking work naturally.
            case ast_type::string:
            {
                unimplemented("Initializer list string");
            }

            // handle an array (this should fufill the current "depth req in its entirety")
            default:
            {
                unimplemented("arr initializer with array");
                break;            
            }
        }
    }
    
    return option::none;
}

Option<itl_error> type_check_array_initializer(Interloper& itl, InitializerListNode* init_list, ArrayType* type)
{
    const u32 node_len = count(init_list->list);

    // this just gets the first node size
    if(type->size == DEDUCE_SIZE)
    {
        type->size = node_len;
    }

    else if(is_runtime_size(type))
    {
        if(count(init_list->list) != 2)
        {
            return compile_error(itl, itl_error::invalid_expr, "Expected 2 initializers for vla in init list");
        }

        const auto data_type = make_reference(itl, type->contained_type);
        const auto data_err = type_check_init_expr(itl,data_type,init_list->list[0]);
        if(data_err)
        {
            return data_err;
        }

        const auto size_err = type_check_init_expr(itl,itl.usize_type,init_list->list[1]);
        if(size_err)
        {
            return size_err;
        }

        return option::none;
    }

    // we are getting to the value assigns!
    Type* base_type = type->contained_type;

    // normal types
    for(AstNode* node : init_list->list)
    {
        if(node->type == ast_type::initializer_list)
        {
            const auto init_err = type_check_initializer_list(itl,base_type,reinterpret_cast<InitializerListNode*>(node));
            if(init_err)
            {
                return init_err;
            }
            continue;
        }

        const auto init_err = type_check_init_expr(itl,base_type,node);
        if(init_err)
        {
            return init_err;
        }
    }

    return option::none;       
}

Option<itl_error> type_check_slice_bound(Interloper& itl, AstNode* bound)
{
    const auto res = type_check_expr(itl,bound);
    if(!res)
    {
        return res.error();
    }

    const auto index = *res;

    if(!is_integer(index))
    {
        return compile_error(itl,itl_error::array_type_error,"Expected integer for slice bound got %t",index);   
    }

    return option::none;
} 

TypeResult type_check_array_slice(Interloper& itl, ArrayType* ltype, SliceNode* slice)
{
    // Lower is populated add to data
    if(slice->lower)
    {
        const auto err = type_check_slice_bound(itl,slice->lower);
        if(err)
        {
            return *err;
        }
    }
    
    // Upper is populated set the length
    if(slice->upper)
    {
        const auto err = type_check_slice_bound(itl,slice->upper);
        if(err)
        {
            return *err;
        }
    }

    // If array type is not runtime size make it!
    if(!is_runtime_size(ltype))
    {
        auto copy_arr_type = reinterpret_cast<ArrayType*>(copy_type(itl,reinterpret_cast<Type*>(ltype)));
        copy_arr_type->size = RUNTIME_SIZE;

        return reinterpret_cast<Type*>(copy_arr_type);
    }

    return reinterpret_cast<Type*>(ltype);
}

TypeResult type_check_array_slice_expr(Interloper& itl, AstNode* expr)
{
    auto* slice = reinterpret_cast<SliceNode*>(expr);

    const auto arr_name = slice->sym.name;
    const auto arr_ptr = get_sym(itl.symbol_table,arr_name);

    if(!arr_ptr)
    {
        return compile_error(itl,itl_error::undeclared,"Array '%S' used before declaration",arr_name);      
    }

    const auto sym = *arr_ptr;
    slice->sym.slot.sym = sym.sym_slot;
    slice->sym.slot.reg = sym.reg_slot;    

    if(!is_array(sym.type))
    {
        return compile_error(itl,itl_error::array_type_error,"Expected array or pointer for slice got %t",sym.type);       
    }

    return type_check_array_slice(itl,reinterpret_cast<ArrayType*>(sym.type),slice);
}

TypeResult type_check_string(Interloper& itl, AstNode* expr)
{
    UNUSED(expr);
    return itl.const_string_type;
}

Option<itl_error> type_check_const_assert(Interloper& itl, Function& func, AstNode* stmt)
{
    UNUSED(func);

    auto* assert_node = reinterpret_cast<ConstAssertNode*>(stmt);
    const auto res = type_check_expr(itl,assert_node->expr);
    if(!res)
    {
        return res.error();
    }


    const auto type = *res;
    if(!is_bool(type) || !known_gpr_node(assert_node->expr))
    {
        return compile_error(itl,itl_error::bool_type_error,"Const assert expression is not a compile time bool %t",type);
    }

    const bool pass = assert_node->expr->known_value.gpr;

    if(!pass)
    {
        return compile_error(itl,itl_error::const_assert,"Compile time assertion failed");
    }

    return option::none;
}