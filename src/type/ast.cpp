Result<Function*,itl_error> check_startup_func(Interloper& itl, const String& name, NameSpace* name_space);
TypeResult type_check_expr(Interloper& itl, AstNode* expr);
void reserve_global_alloc(Interloper& itl, Reg& reg);
TypeResult assign_expr_type(AstNode* node, TypeResult result);
SymbolScopeGuard enter_new_anon_scope(SymbolTable& sym_table);

Option<itl_error> type_check_array_initializer(Interloper& itl, InitializerListNode* init_list, ArrayType* type);
Option<itl_error> type_check_struct_initializer_list(Interloper& itl, InitializerListNode* init_list, const Struct structure);
Option<itl_error> type_check_struct_designated_initializer_list(Interloper& itl, Type* ltype, DesignatedListNode* init_list);

Option<itl_error> cache_rtti_structs(Interloper& itl);

Option<itl_error> declare_compiler_constants(Interloper& itl);

#include "func/checker.cpp"
#include "arith/checker.cpp"

struct StartupFuncReq
{
    Function** func = nullptr;
    String name;
    NameSpace* name_space = nullptr;
};


Option<itl_error> check_startup_defs(Interloper& itl)
{
    itl.std_name_space = find_name_space(itl,"std");

    if(!itl.std_name_space)
    {
        return compile_error(itl,itl_error::undeclared,"std namespace is not declared");
    }

    const auto startup_req = std::to_array<StartupFuncReq>({
        {.func=&itl.memcpy,.name="memcpy",.name_space=itl.std_name_space},
        {.func=&itl.zero_mem,.name="zero_mem",.name_space=itl.std_name_space},
        {.func=&itl.mem_equal,.name="mem_equal",.name_space=itl.std_name_space},
        {.func=&itl.array_equal,.name="array_equal",.name_space=itl.std_name_space},
        {.func=nullptr,.name="main",.name_space=itl.global_namespace},
        {.func=&itl.start,.name="start",.name_space=itl.global_namespace},
    });

    for(const auto& req : startup_req) {
        const auto res = check_startup_func(itl,req.name,req.name_space);
        if(!res)
        {
            return res.error();
        }
        
        if(req.func)
        {
            *req.func = *res;
        }
    }

    return option::none;
}

Option<itl_error> type_check_initializer_list(Interloper& itl,Type* ltype, InitializerListNode* init_list)
{
    switch(ltype->kind)
    {
        case type_class::array_t:
        {
            return type_check_array_initializer(itl,init_list,reinterpret_cast<ArrayType*>(ltype));
        }

        case type_class::struct_t:
        {
            auto& structure = struct_from_type(itl.struct_table,reinterpret_cast<StructType*>(ltype));
            return type_check_struct_initializer_list(itl,init_list,structure);
        }

        default:
        {
            return compile_error(itl,itl_error::invalid_expr,"Initializer lists are only valid on arrays and structs");
        }
    }
}

TypeResult type_check_type_operator(Interloper& itl, AstNode* expr)
{
    auto* type_oper = reinterpret_cast<TypeOperatorNode*>(expr);
    const auto type_res = get_type(itl,type_oper->type);
    if(!type_res)
    {
        return type_res;
    }

    Type* type = *type_res;

    // Pretend this is the actual type for sizing purposes
    type = strip_const_struct_arg(type);

    switch(type_oper->oper)
    {
        case type_operator::sizeof_type_t:
        {
            type_oper->node.known_value = KnownValue(type_size(itl,type));
            break;
        }

        case type_operator::sizeof_data_t:
        {
            type_oper->node.known_value = KnownValue(data_size(itl,type));
            break;
        }
    }

    return itl.usize_type;
}

Option<itl_error> check_struct_init_ref(Interloper& itl, Type* type);

// NOTE: This will be bound to the global scope without a func
Option<itl_error> type_check_decl(Interloper &itl,Function* func, DeclNode* decl)
{
    auto type_res = get_type(itl,decl->type);
    if(!type_res)
    {
        return type_res.error();
    }

    Type* ltype = *type_res;
    decl->node.expr_type = ltype;

    // Have to add this before checking the init expr or it may fail for globals
    if(!func)
    {
        auto sym_res = add_global(itl,decl->sym.name,ltype,false);
        if(!sym_res)
        {
            return sym_res.error();
        }

        auto& sym = sym_from_slot(itl.symbol_table,*sym_res);
        decl->sym.slot.reg = sym.reg_slot;
        decl->sym.slot.sym = sym.sym_slot;
    }

    
    if(decl->expr)
    {
        const auto expr_err = type_check_init_expr(itl,ltype,decl->expr);
        if(expr_err)
        {
            return expr_err;
        }
    }

    else
    {
        const auto err = check_struct_init_ref(itl,ltype);
        if(err)
        {
            return err;
        }
    }


    if(func)
    {
        auto sym_res = add_local_symbol(itl,*func,decl->sym.name,ltype);
        if(!sym_res)
        {
            return sym_res.error();
        }

        auto& sym = sym_from_slot(itl.symbol_table,*sym_res);
        decl->sym.slot.reg = sym.reg_slot;
        decl->sym.slot.sym = sym.sym_slot;
    }


    // Now any initializers have been parsed handle any array auto sizing.
    if(is_fixed_array(ltype))
    {
        init_arr_sub_sizes(itl,ltype);
        
        auto* array_type = reinterpret_cast<ArrayType*>(ltype);


        // this has not been initialized by traverse_arr_initializer
        if(array_type->size == DEDUCE_SIZE)
        {
            return compile_error(itl,itl_error::missing_initializer,"auto sized array does not have an initializer");
        }
    }

    if(!decl->expr && is_reference(ltype))
    {
        return compile_error(itl,itl_error::pointer_type_error,"References must have an explicit initializer: {}",ltype);
    }

    return option::none;
}

Option<itl_error> type_check_decl_stmt(Interloper &itl,Function& func, AstNode* node)
{
    return type_check_decl(itl,&func,reinterpret_cast<DeclNode*>(node));
}

Option<itl_error> type_check_auto_decl(Interloper &itl,Function& func, AstNode* stmt)
{
    auto* decl = reinterpret_cast<AutoDeclNode*>(stmt);

    const auto decl_res = type_check_expr(itl,decl->expr);
    if(!decl_res)
    {
        return decl_res.error();
    }

    auto rtype = *decl_res;
    decl->node.expr_type = rtype;
   
    // TODO: relax this
    if(rtype->flags & TYPE_CONST_STRUCT_ARG_FLAG)
    {
        return compile_error(itl,itl_error::pointer_type_error,"Cannot auto assign struct value reference {}",rtype);
    }

    const auto sym_res = add_local_symbol(itl,func, decl->sym.name,rtype);
    if(!sym_res)
    {
        return sym_res.error();
    }

    auto& sym = sym_from_slot(itl.symbol_table,*sym_res);
    decl->sym.slot.reg = sym.reg_slot;
    decl->sym.slot.sym = sym.sym_slot;

    return option::none;
}



TypeResult assign_expr_type(AstNode* node, TypeResult result)
{
    if(!result)
    {
        return result;
    }

    return node->expr_type = *result;
}



TypeResult type_check_sym(Interloper& itl, AstNode* expr)
{
    auto* sym_node = reinterpret_cast<SymbolNode*>(expr);

    // We make a copy of this, for oper_eq so it can trip twice on the same node.
    if(sym_node->node.expr_type)
    {
        return sym_node->node.expr_type;
    }

    const auto sym_ptr = get_sym_internal(itl.symbol_table,sym_node->name,sym_node->name_space);
    if(!sym_ptr)
    {
        // Attempt to get a function pointer.
        FunctionDef* func = lookup_func_def(itl,sym_node->name_space,sym_node->name);
        if(!func)
        {
            return compile_error(itl,itl_error::undeclared,"Symbol '{}{}' used before declaration",sym_node->name_space,sym_node->name);
        }


        const auto func_res = finalise_func(itl,*func);
        if(!func_res)
        {
            return func_res.error();
        }

        sym_node->func = *func_res;
        sym_node->type = sym_node_type::func_ptr;


        auto* type = alloc_type_cast<FuncPointerType>(itl,type_class::func_pointer_t,true);
        type->sig = sym_node->func->sig;

        return reinterpret_cast<Type*>(type);
    }


    const auto &sym = *sym_ptr;

    sym_node->slot.sym = sym.sym_slot;
    sym_node->slot.reg = sym.reg_slot;
    sym_node->type = sym_node_type::sym_slot;
    sym_node->node.known_value = sym.known_value;

    return sym.type;
}

Option<itl_error> type_check_assign(Interloper& itl,[[maybe_unused]] Function& func, AstNode* stmt) 
{
    auto* assign = reinterpret_cast<AssignNode*>(stmt);

    if(assign->left->type == ast_type::ignore)
    {
        return type_check_expr(itl,assign->right).remap_to_err();
    }

    const auto left_res = type_check_expr(itl,assign->left);
    if(!left_res) 
    {
        return left_res.error();
    }

    const auto right_res = type_check_expr(itl,assign->right);
    if(!right_res)
    {
        return right_res.error();
    }
    
    auto left = *left_res;
    auto right = *right_res;

    // TODO: Relax this
    if(left->flags & TYPE_CONST_STRUCT_ARG_FLAG)
    {
        return compile_error(itl,itl_error::pointer_type_error,"Cannot assign struct value reference {}",left);
    }

    const auto assign_err = check_assign(itl,left,right);
    if(assign_err)
    {
        return assign_err;
    }

    return option::none;
}

TypeResult type_check_expr_unk(Interloper& itl, AstNode* expr)
{
    compile_panic(itl,itl_error::invalid_expr,"Type checker(expr) unknown node {}",AST_INFO[static_cast<u32>(expr->type)].name);
}

TypeResult type_check_value(Interloper& itl, AstNode* expr)
{
    auto* value_node = reinterpret_cast<ValueNode*>(expr);
    expr->known_value = KnownValue(value_node->value);

    return make_builtin(itl,value_node->type);
}

TypeResult type_check_float(Interloper& itl, AstNode* expr)
{
    auto* float_node = reinterpret_cast<FloatNode*>(expr);
    expr->known_value = KnownValue(float_node->value);

    return make_builtin(itl,builtin_type::f64_t);
}


TypeResult type_check_expr(Interloper& itl, AstNode* expr)
{
    itl.ctx.expr = expr;
    const auto& ast_info = AST_INFO[static_cast<u32>(expr->type)];
    // NOTE: This is an expensive check to run everywhere.
    // But tagging the ast is too error prone without it.
    return assign_expr_type(expr,ast_info.type_check_expr(itl,expr));
}


Option<itl_error> type_check_stmt_unk(Interloper& itl, [[maybe_unused]] Function& func, AstNode* stmt)
{
    compile_panic(itl,itl_error::invalid_expr,"Type checker(stmt) unknown node {}",AST_INFO[static_cast<u32>(stmt->type)].name);
}

Option<itl_error> type_check_block(Interloper& itl,Function& func, AstBlock& block)
{
    // We now have a new scope.
    auto scope_guard = enter_new_anon_scope(itl.symbol_table);

    push_var(itl.defer_stack,itl.cur_defer_node);
    block.defer_start = itl.cur_defer_node;

    for(AstNode* stmt : block.statement)
    {
        itl.ctx.expr = stmt;
        const auto& ast_info = AST_INFO[static_cast<u32>(stmt->type)];
        const auto stmt_err = ast_info.type_check_stmt(itl,func,stmt);

        if(stmt_err)
        {
            if(itl.error_count >= itl.max_error_count)
            {
                return stmt_err;
            }
        }

        if(!stmt->expr_type)
        {
            stmt->expr_type = itl.void_type;
        }
    }

    block.defer_end = itl.cur_defer_node;
    itl.cur_defer_node = pop(itl.defer_stack);

    return option::none;
}

Option<itl_error> type_check_block_stmt(Interloper& itl, Function& func, AstNode* stmt)
{
    auto* nested_block = reinterpret_cast<BlockNode*>(stmt);

    return type_check_block(itl,func,nested_block->block);
}


Function* create_dummy_func(Interloper& itl, const String& name);


Option<itl_error> type_check_globals(Interloper& itl)
{
    // create a dummy void func called init_global
    // that we can compile all our global inits into!
    // this needs to be created here even though we don't emit into it yet.
    // otherwise the type checker wont be able to find it
    itl.global_func = create_dummy_func(itl,"init_global");

    for(GlobalDeclNode* decl_node : itl.global_decl)
    {
        auto context_guard = switch_context(itl,decl_node->filename,decl_node->name_space,reinterpret_cast<AstNode*>(decl_node));
        const auto decl_err = type_check_decl(itl,nullptr,decl_node->decl);
        if(decl_err)
        {
            return decl_err;
        }
    }

    finalise_global_offset(itl);
    return option::none;
}

Option<itl_error> type_check_ast(Interloper& itl)
{
    auto start = std::chrono::high_resolution_clock::now();

    if(itl.rtti_enable)
    {
        const auto cache_err = cache_rtti_structs(itl);
        if(cache_err)
        {
            return cache_err;
        }
    }

    const auto comp_err = declare_compiler_constants(itl);
    if(comp_err)
    {
        return comp_err;
    }

    const auto const_err = compile_constants(itl);
    if(const_err)
    {
        return const_err;
    }

    // Type check globals
    const auto global_err = type_check_globals(itl);
    if(global_err)
    {
        return global_err;
    }

    // Forcibly check startup funcs
    // This will trigger type checking of further functions
    const auto startup_err = check_startup_defs(itl);
    if(startup_err)
    {
        return startup_err;
    }

    
    // Type check every func even if we don't compile it.
    for(auto& func_def : itl.func_table.table)
    {
        itl.forced_func_check = true;
        const auto res = finalise_func(itl, func_def, nullptr);
        itl.forced_func_check = false;
        
        if(!res)
        {
            return res.error();
        }
    }

    // Check all declared symbols are used.
    for(auto& sym : itl.symbol_table.sym_lookup)
    {
        if(sym.references == 0 && sym.reg_slot.kind == reg_kind::local && sym.name[0] != '_')
        {
            trash_context(itl,sym.ctx);
            return compile_error(itl,itl_error::unused_symbol,"Symbol {} is never used",sym.name);
        }
    }

    auto end = std::chrono::high_resolution_clock::now();
    itl.type_checking_time = std::chrono::duration<double, std::milli>(end-start).count();

    // Ensure if we have had atleast one error we fail
    if(itl.error_count != 0)
    {
        return itl.first_error_code;
    }

    return option::none;
}

Option<itl_error> type_check_init_expr(Interloper& itl, Type* ltype, AstNode* expr)
{
    switch(expr->type)
    {
        // Don't care
        case ast_type::no_init:
        {
            return option::none;
        }

        case ast_type::initializer_list:
        {
            return type_check_initializer_list(itl,ltype,reinterpret_cast<InitializerListNode*>(expr));
        }

        case ast_type::designated_initializer_list:
        {
            return type_check_struct_designated_initializer_list(itl,ltype,reinterpret_cast<DesignatedListNode*>(expr));
        }

        default:
        {
            auto expr_res = type_check_expr(itl,expr);

            if(!expr_res)
            {
                return expr_res.error();
            }

            return check_assign_init(itl,ltype,*expr_res);
        }
    }
}