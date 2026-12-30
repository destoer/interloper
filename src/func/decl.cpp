#include "destoer/destoer.h"
#include "ir.h"
#include "parser.h"
#include "sym.h"
void print_func_decl(Interloper& itl,const Function &func);
Option<itl_error> type_check_block(Interloper& itl,Function& func, AstBlock &block);

GenericScopeGuard switch_generic_context(Interloper& itl, const GenericOverload& overload);
Result<Array<Generic>,itl_error> deduce_generic_func(Interloper& itl, FuncNode& node, NameSpace* name_space, FuncCallNode* func_call);
Function* find_func_overload(const FuncOverloadTable& overload, const Array<Generic>& generic_overload);

FunctionTable make_func_table()
{
    FunctionTable func_table;
    // NOLINTNEXTLINE
    func_table.arena = make_allocator(16 * BYTES_IN_KB);

    return func_table;
}

void destroy_func_table(FunctionTable& func_table)
{
    for(auto& def : func_table.table)
    {
        destroy_arr(def.generic_overload);
    }

    for(auto& func_ptr : func_table.used)
    {
        auto& func = *func_ptr;
        destroy_func(func);
    }

    for(auto& func_ptr : func_table.unused)
    {
        auto& func = *func_ptr;
        destroy_func(func);
    }

    destroy_arr(func_table.table);
    destroy_arr(func_table.used);
    destroy_arr(func_table.unused);
    destroy_allocator(func_table.arena);
}

void add_func(Interloper& itl, const String& name, NameSpace* name_space, const Option<TopLevelDefinition>& parser_def)
{
    FunctionDef func_def;

    // Make sure our function is not allocated on the
    // same string allocator as the AST
    func_def.name = alloc_name_space_name(itl.string_allocator,name_space->full_name,name);
    if(parser_def)
    {
        func_def.parser_def = *parser_def;
    }
    
    func_def.root = nullptr;
    func_def.func = nullptr;
    func_def.name_space = name_space;
    
    const auto handle = count(itl.func_table.table);
    push_var(itl.func_table.table,func_def);

    const DefInfo info = {definition_type::function,{handle}};
    add(name_space->table,copy_string(itl.string_allocator,name), info);  
}

Option<itl_error> type_check_function(Interloper& itl, Function& func)
{
    const auto context_guard = switch_context(itl,func.root->filename,func.name_space,reinterpret_cast<AstNode*>(func.root));
    const auto scope_guard = enter_new_anon_scope(itl.symbol_table);
    const auto generic_guard = switch_generic_context(itl,func.root->generic);

    push_var(itl.defer_stack,itl.cur_defer_node);
    itl.cur_defer_node = nullptr;

    // put each arg into scope
    for(u32 a = 0; a < count(func.sig.args_sym); a++)
    {
        const SymSlot slot = func.sig.args_sym[a];
        auto &sym = sym_from_slot(itl.symbol_table,slot);
        add_sym_to_scope(itl.symbol_table,sym);
    }

    const u32 error_count = itl.error_count;

    const auto result = type_check_block(itl,func,func.root->block);

    if(itl.error_count != error_count && func.from_generic)
    {
        println_itl(itl,"Error in generic function {} with substitution from:",func.root->name);

        const auto caller_filename = func.root->generic_call_filename;

        // Print line we are setup from
        const auto [line,col] = get_line_info(caller_filename,func.root->generic_call->node.idx);
        print_line(caller_filename,line);

        print_generic_overload(itl,make_const_span(func.root->generic,0,count(func.root->generic)));
    }

    itl.cur_defer_node = pop(itl.defer_stack);

    return result;
}


Result<Function*,itl_error> finalise_func(Interloper& itl, FunctionDef& func_def, FuncCallNode* func_call)
{
    // have finalised this func
    if(func_def.func)
    {
        return func_def.func;
    }

    // If we have a generic function deduce its arguments and check if it exists
    Array<Generic> generic_overload;

    if(func_def.root && func_def.root->generic)
    {
        // This is a forced type check as we have no calling context we do actually have an instantiation of the function.
        if(itl.forced_func_check && !func_call)
        {
            return nullptr;
        }

        if(!func_call)
        {
            return compile_error(itl,itl_error::invalid_statement,"Generic function call {} has no calling context.",func_def.name);
        }

        const auto res = deduce_generic_func(itl,*func_def.root,func_def.name_space,func_call);
        if(!res)
        {
            return res.error();
        }
    
        generic_overload = *res;

        // Scan and see if overload already exists
        if(func_def.generic_overload)
        {
            Function* func = find_func_overload(func_def.generic_overload,generic_overload);

            if(func)
            {
                destroy_arr(generic_overload);
                return func;
            }
        }
    }

    auto* func_ptr = reinterpret_cast<Function*>(allocate(itl.func_table.arena,sizeof(Function)));
    auto& func = *func_ptr;
    func = {};
        
    if(!itl.forced_func_check)
    {
        // mark it used
        push_var(itl.func_table.used,func_ptr);
    }

    // Type checked only delete later after checking done
    else
    {
        push_var(itl.func_table.unused,func_ptr);
    }

    func.name = func_def.name;
    func.root = func_def.root;
    func.name_space = func_def.name_space;

    // Handle generic functions.
    if(generic_overload)
    {
        func.from_generic = true;
        func.root = reinterpret_cast<FuncNode*>(copy_ast(itl,reinterpret_cast<AstNode*>(func.root)));

        func.root->generic = generic_overload;
        func.call_info.generic = make_const_span(func.root->generic,0,count(func.root->generic));
        add_copy_data_pointer(itl,&func.root->generic.data);

        func.root->generic_call = func_call;
        func.root->generic_call_filename = itl.ctx.filename;


        const auto sig_err = parse_func_sig(itl,&func.local,func_def.name_space,func.sig,*func.root,func_sig_kind::generic);
        if(sig_err)
        {
            destroy_func(func);
            return *sig_err;
        } 

        func.root->attr = func.sig.attribute;

        // NOLINTNEXTLINE
        char overload_name[64] = {0};
        sprintf(overload_name,"__generic_0x%x",count(func_def.generic_overload));

        // TODO: Generate a full generic name
        func.name = cat_string(itl.string_allocator,func.name,overload_name); 

        // Mark this overload as instanced
        push_var(func_def.generic_overload,func_ptr);
    }

    // concrete function
    else 
    {
        func_def.func = func_ptr;

        if(func.root)
        {
            const auto sig_err = parse_func_sig(itl,&func.local,func_def.name_space,func.sig,*func.root,func_sig_kind::function);
            if(sig_err)
            {
                return *sig_err;
            }

            func.root->attr = func.sig.attribute;
        }

        // Dummy function
        else
        {
            push_var(func.sig.return_type,make_builtin(itl,builtin_type::void_t));

            // create a dummy basic block
            new_basic_block(itl,func);
        }
    }

    // add as a label as it this will be need to referenced by call instrs
    // in the ir to get the name back
    func.label_slot = add_label(itl.symbol_table,func.name);

    // Cache the call information for the func
    func.call_info.label_slot = func.label_slot;
    func.call_info.sig = func.sig;
    func.call_info.name = func.name;
    func.call_info.flags = 0;

    if(func.root)
    {
        const auto block_err = type_check_function(itl,func);
        if(block_err)
        {
            return *block_err;
        }
    }

    return func_ptr;   
}
 
Function* create_dummy_func(Interloper& itl, const String& name)
{
    add_func(itl,name,itl.global_namespace,option::none);

    FunctionDef& func_def = *lookup_func_def_global(itl,name);
    
    if(!finalise_func(itl,func_def))
    {
        crash_and_burn("Could not create internal function %s",name.buf);
    }

    // get its new home
    return lookup_internal_function(itl,name);
}

b32 func_exists(Interloper& itl, const String& name, NameSpace* name_space)
{
    return lookup_func_def_scope(itl,name_space,name) != nullptr;
}

Result<Function*,itl_error> check_startup_func(Interloper& itl, const String& name, NameSpace* name_space)
{
    auto def_opt = lookup_func_def_scope(itl,name_space,name);

    // ensure the entry functions are defined
    if(!def_opt)
    {
        return compile_error(itl,itl_error::undeclared,"Startup function {} is not defined!",name);
    }

    return finalise_func(itl,*def_opt);
}

Function* lookup_opt_scoped_function(Interloper& itl, NameSpace* name_space, const String& name)
{
    FunctionDef* func_def_opt = lookup_func_def_scope(itl,name_space, name);

    if(!func_def_opt)
    {
        return nullptr;
    }

    auto& func_def = *func_def_opt;

    return func_def.func;
}

Function* lookup_opt_global_function(Interloper& itl, const String& name)
{
    FunctionDef* func_def_opt = lookup_func_def_global(itl,name);

    if(!func_def_opt)
    {
        return nullptr;
    }

    auto& func_def = *func_def_opt;

    return func_def.func;
}

Function* lookup_internal_function(Interloper& itl, const String& name)
{
    Function* func_opt = lookup_opt_scoped_function(itl,itl.global_namespace,name);

    // assert this just for safety
    // functions looked up by this should never be missing due to startup checks
    assert(func_opt);

    return func_opt;
}



void print_func_sig(Interloper& itl, const FuncSig& sig)
{
    printf("arg count: %d\n",count(sig.args_sym));
    printf("hidden args: %d\n",sig.hidden_args);
    printf("va args: %s\n",sig.va_args? "true" : "false");

    for(u32 a = 0; a < count(sig.args_sym); a++)
    {
        const SymSlot slot = sig.args_sym[a];
        auto &sym = sym_from_slot(itl.symbol_table,slot);

        print(itl,sym); 
        putchar('\n');
    }

    for(u32 r = 0; r < count(sig.return_type); r++)
    {
        printf("return type %s\n",type_name(itl,sig.return_type[r]).buf);
    }

    printf("\n\n");
}

void print_func_decl(Interloper& itl,const Function &func)
{
    printf("func: %s\n\n",func.name.buf);
    print_func_sig(itl,func.sig);
}


void add_var(SymbolTable& table, Symbol& sym)
{
    sym.sym_slot = {count(table.sym_lookup)};

    push_var(table.sym_lookup,sym);
}

// NOTE: If local is non null add the register otherwise this is just a function pointer and we don't need to.
void add_sig_arg(Interloper& itl, RegTable* local, FuncSig& sig, const String& name, Type* type, u32* arg_offset)
{
    // Automatically make a const reference under the hood.
    if(is_struct(type))
    {
        // Always mark const for consistency
        type->flags |= TYPE_CONST_FLAG;

        // If its Any or it is more optimal just to copy then don't optimize
        if(!is_any(itl,type) && type_size(itl,type) > GPR_SIZE)
        {
            type = make_reference(itl,type,TYPE_CONST_STRUCT_ARG_FLAG | TYPE_CONST_FLAG);
        }
    }

    Symbol sym = make_sym_arg(itl,name,type,*arg_offset);


    // This is for a func sig just add a symbol for reference
    // It needs no reg.
    if(!local)
    {
        add_var(itl.symbol_table,sym);
    }

    const auto& abi = get_abi_info(itl.arch);

    if(is_trivial_copy(type) && !is_float(type) && count(sig.pass_as_reg) < abi.gpr_arg_count)
    {
        const auto spec = spec_reg(SPECIAL_REG_ARG_START + sig.max_reg_pass);
        const u32 location = special_reg_to_reg(itl.arch,spec);

        sig.locked_regs = set_bit(sig.locked_regs,location);
        sig.locked_args = set_bit(sig.locked_args,count(sig.pass_as_reg));


        if(local)
        {
            add_symbol_reg(itl,local,sym,reg_segment::local);
            push_var(sig.args_reg,sym.reg_slot);

            // Make symbol likely to be directly allocated
            auto& ir_reg = reg_from_local(*local,sym.reg_slot.local);
            ir_reg.hint = (1 << location);
        }

        // Note which args are fixed
        const FixedArg fixed = {.spec=spec,.slot=sym.reg_slot};
        push_var(sig.fixed_args,fixed);

        // Reverse lookup to fixed_args
        push_var(sig.pass_as_reg,sig.max_reg_pass);
        sig.max_reg_pass += 1;
    }   

    else
    {
        if(local)
        {
            const auto reg = add_function_stack_arg_reg(itl,local,sym);
            push_var(sig.args_reg,reg);
        }

        *arg_offset += promote_size(type_size(itl,type));

        push_var(sig.pass_as_reg,NON_ARG);
    }

    push_var(sig.args_sym,sym.sym_slot);
}

// add hidden arg pointers for return
void add_hidden_return(Interloper& itl, RegTable* local, FuncSig& sig, const String& name, Type* return_type, u32* arg_offset)
{
    Type* ptr_type = make_reference(itl,return_type);

    add_sig_arg(itl,local,sig,name,ptr_type,arg_offset);
    sig.hidden_args++;
}

Option<itl_error> parse_func_sig(Interloper& itl,RegTable* local, NameSpace* name_space,FuncSig& sig,const FuncNode& node, func_sig_kind kind)
{
    // about to move to a different context
    const auto context_guard = switch_context(itl,node.filename,name_space,reinterpret_cast<const AstNode*>(&node));
    const auto generic_guard = switch_generic_context(itl,node.generic);
    sig.attribute = node.attr;

    u32 arg_offset = 0;

    // NOTE: void return's will have a void type
    if(count(node.return_type) == 1)
    {
        itl.ctx.expr = reinterpret_cast<AstNode*>(node.return_type[0].type);
        auto type_res = get_complete_type(itl,node.return_type[0].type);
        if(!type_res)
        {
            return type_res.error();
        }

        push_var(sig.return_type,*type_res);

        // we are returning a struct add a hidden pointer as first arg
        // TODO: if the struct is small enough we should not return it in this manner
        if(type_size(itl,sig.return_type[0]) > GPR_SIZE || is_struct(sig.return_type[0]))
        {
            add_hidden_return(itl,local,sig,"_struct_ret_ptr",sig.return_type[0],&arg_offset);
        }   
    }

    // tuple return
    else if(count(node.return_type) > 1)
    {
        for(u32 a = 0; a < count(node.return_type); a++)
        {
            itl.ctx.expr = reinterpret_cast<AstNode*>(node.return_type[a].type);
            auto type_res = get_complete_type(itl,node.return_type[a].type);
            if(!type_res)
            {
                return type_res.error();    
            }

            push_var(sig.return_type,*type_res);

            // NOLINTNEXTLINE
            char name[40] = {0};
            sprintf(name,"_tuple_ret_0x%x",a);

            add_hidden_return(itl,local,sig,name,sig.return_type[a],&arg_offset);
        }
    }

    const auto decl = node.args;
    HashTable<String,u32> name_to_arg = make_table<String,u32>();

    // rip every arg
    for(u32 i = 0; i < count(decl); i++)
    {
        const auto a = decl[i];
        itl.ctx.expr = reinterpret_cast<AstNode*>(a);

        const auto name = a->sym.name;
        if(contains(name_to_arg,name))
        {
            destroy_table(name_to_arg);
            return compile_error(itl,itl_error::redeclaration,"Arg {} has been declared twice",name);
        }

        add(name_to_arg,name,i);


        const auto type_res = get_complete_type(itl,a->type);
        if(!type_res)
        {
            destroy_table(name_to_arg);
            return type_res.error();
        }

        add_sig_arg(itl,local,sig,name,*type_res,&arg_offset);
    }

    for(auto& attr : sig.attribute.attr)
    {
        switch(attr.type)
        {
            case attr_type::fmt_t:
            {
                const auto arg_opt = lookup(name_to_arg,attr.var_name);
                if(!arg_opt)
                {
                    destroy_table(name_to_arg);
                    return compile_error(itl,itl_error::invalid_statement,"Could not find attr name in sig {}",attr.var_name);
                }

                attr.resolved_idx = *arg_opt;
                break;
            }
        }
    }

    destroy_table(name_to_arg);


    // add va args
    if(node.va_args && itl.rtti_enable)
    {
        Type* type = make_struct(itl,itl.rtti_cache.any_idx,true);
        Type* array_type = make_array(itl,type,RUNTIME_SIZE);

        add_sig_arg(itl,local,sig,node.args_name,array_type,&arg_offset);
        sig.va_args = true;
    }

    // If this is just a function pointer definition we need
    // To make sure these are referenced.
    if(kind == func_sig_kind::function_pointer)
    {
        for(auto& slot : sig.args_sym)
        {
            auto& sym = sym_from_slot(itl.symbol_table,slot);
            sym.references += 1;
        }
    }

    sig.call_stack_size = arg_offset;

    return option::none;
}

ConstSpan<SymSlot> sig_user_span(const FuncSig& sig)
{
    const u32 user_arg_len = count(sig.args_sym) - (static_cast<u32>(sig.va_args) + sig.hidden_args);
    return make_const_span(sig.args_sym, sig.hidden_args, user_arg_len);    
}

ConstSpan<AstNode*> sig_any_span(const FuncSig& sig, const Array<AstNode*>& args)
{
    const u32 any_arg_len = count(sig.args_sym) - (static_cast<u32>(sig.va_args) + sig.hidden_args);
    return make_const_span(args, any_arg_len, count(args) - any_arg_len);      
}