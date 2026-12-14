void add_func(Interloper& itl, const String& name, NameSpace* name_space, const Option<TopLevelDefinition>& parser_def);

ParserResult func_call(Parser& parser,AstNode *expr, const Token& t)
{
    const auto left_paren_err = consume(parser,token_type::left_paren);
    if(left_paren_err)
    {
        return *left_paren_err;
    }

    auto* func_call = reinterpret_cast<FuncCallNode*>(ast_call(parser,expr,t));

    // empty call we are done
    b32 done = consume_match(parser,token_type::right_paren);

    // keep reading args till we run out of commas
    while(!done)
    {
        auto list_res = expr_list(parser,"function call",token_type::right_paren,&done);
        if(!list_res)
        {
            return list_res.error();
        }

        push_var(func_call->args,*list_res);
    }

    return reinterpret_cast<AstNode*>(func_call);
}


// Many uses of a block ast are actually in an array where we cannot pin the ast pointer.
// so we need a wrapper to throw it on the heap.
Result<AstBlock*,parse_error> block_ast_unpinned(Parser &parser)
{
    auto block = static_cast<AstBlock*>(allocate(parser.alloc->ast_allocator,sizeof(AstBlock)));
    *block = {};

    auto block_err = block_ast(parser,block);
    if(block_err)
    {
        return *block_err;
    }

    return block;
}

// NOTE: AstBlock should be a pinned memory location that cannot move!
Option<parse_error> block_ast(Parser &parser, AstBlock* block)
{
    // Track the block array for freeing
    add_ast_pointer(parser,&block->statement.data);

    // block = '{' statement... '}'
    const auto tok = peek(parser,0);
    const auto lc_brace_err = consume(parser,token_type::left_c_brace);
    if(lc_brace_err)
    {
        return *lc_brace_err;
    }

    // parse out all our statements
    while(!consume_match(parser,token_type::right_c_brace))
    {
        if(match(parser,token_type::eof))
        {
            return parser_error(parser,parse_error::malformed_stmt,tok,"unterminated block!");
        }

        auto stmt_res = statement(parser);

        if(!stmt_res)
        {
            return stmt_res.error();
        }

        push_var(block->statement,*stmt_res);
    }
    
    return option::none;
}

// parse just the function signature
// NOTE: this is used to parse signatures for function pointers
Result<FuncNode*,parse_error> parse_func_sig(Parser& parser,const String& func_name, const Token& token)
{
    auto *f = ast_func(parser,func_name,parser.ctx.cur_file,token);

    const auto paren = peek(parser,0);

    // Generic
    if(paren.type == token_type::logical_lt)
    {
        const auto err = parse_generic(parser,f->generic);
        if(err)
        {
            return *err;
        }
    }

    const auto l_paren_err = consume(parser,token_type::left_paren);
    if(l_paren_err)
    {
        return *l_paren_err;
    }

    // parse out the function args
    // if  token is eof then we have a problem 
    while(!consume_match(parser,token_type::right_paren))
    {
        if(match(parser,token_type::eof))
        {
            return parser_error(parser,parse_error::invalid_terminator,paren,"unterminated function declaration!");
        }

        // for each arg pull type, name
        const auto lit_tok = next_token(parser);

        if(lit_tok.type != token_type::symbol)
        {
            return parser_error(parser,parse_error::unexpected_token,lit_tok,"expected name for function arg got %s",
                tok_name(lit_tok.type));
        }
        

        const auto colon_err = consume(parser,token_type::colon);
        if(colon_err)
        {
            return *colon_err;
        }

        // va_args
        if(consume_match(parser,token_type::va_args))
        {
            f->va_args = true;
            f->args_name = lit_tok.literal;

            // by definition this must be the last arg!
            if(!match(parser,token_type::right_paren))
            {
                return parser_error(parser,parse_error::malformed_stmt,lit_tok,"va_args can only be placed as the last arg : got %s",
                    tok_name(peek(parser,0).type));
            }
        }

        else
        {
            auto type_res = parse_type(parser);

            if(!type_res)
            {
                return type_res.error();
            }

            // add each declaration
            auto* decl = ast_decl(parser,lit_tok.literal,*type_res,false,lit_tok);
            
            push_var(f->args,decl);

            // if the declaration isnt closed get the next arg
            if(!match(parser,token_type::right_paren))
            {
                const auto comma_err = consume(parser,token_type::comma);
                if(comma_err)
                {
                    return *comma_err;
                }
            }
        }
    }


    b32 named_return = false;

    // tuple type
    if(consume_match(parser,token_type::sl_brace))
    {
        while(!consume_match(parser,token_type::sr_brace))
        {
            if(match(parser,token_type::eof))
            {
                return parser_error(parser,parse_error::invalid_terminator,paren,"unterminated function declaration!");
            }

            FuncReturnVar var = {.name="",.type=nullptr};

            const bool cur_named_return = match(parser,token_type::colon,1);
            if(named_return && !cur_named_return)
            {
                return parser_error(parser,parse_error::malformed_stmt,paren,"All return types must have a name or none");
            }

            if(cur_named_return)
            {
                if(!named_return && f->return_type)
                {
                    return parser_error(parser,parse_error::malformed_stmt,paren,"All return types must have a name or none");
                }

                named_return = true;                
                if(!match(parser,token_type::symbol))
                {
                    return parser_error(parser,parse_error::malformed_stmt,paren,"Expected name in named return value");
                }

                const auto sym = next_token(parser);
                var.name = sym.literal;

                (void)consume(parser,token_type::colon);
            }

            auto return_type_res = parse_type(parser);

            if(!return_type_res)
            {
                return return_type_res.error();
            }

            var.type = *return_type_res;
            push_var(f->return_type,var);

            if(!match(parser,token_type::sr_brace))
            {
                const auto sr_brace_err = consume(parser,token_type::comma);
                if(sr_brace_err)
                {
                    return *sr_brace_err;
                }
            }
        }
    }

    // single type
    else if(!match(parser,token_type::left_c_brace) && !match(parser,token_type::semi_colon))
    {
        FuncReturnVar var = {.name="",.type=nullptr};

        if(match(parser,token_type::colon,1))
        {
            if(!match(parser,token_type::symbol))
            {
                return parser_error(parser,parse_error::malformed_stmt,paren,"Expected name in named return value");
            }

            const auto sym = next_token(parser);
            var.name = sym.literal;

            (void)consume(parser,token_type::colon);
        }

        auto return_type_res = parse_type(parser);

        if(!return_type_res)
        {
            return return_type_res.error();
        }

        var.type = *return_type_res;
        push_var(f->return_type,var);
    }

    // void
    else
    {
        auto* return_type = ast_type_decl(parser,nullptr,"void",token); 
        return_type->builtin = builtin_type::void_t;
        return_type->kind = type_node_kind::builtin;

        const FuncReturnVar var = {.name="",.type=return_type};
        push_var(f->return_type,var);
    }

    return f;
}

// NOTE: This may return complete with only the signature parsed.
Option<parse_error> parse_func_decl(Parser &parser, FunctionDef& func_def)
{
    if(func_def.root)
    {
        return option::none;
    }

    // what is the name of our function?
    const auto func_name = next_token(parser);

    // func_dec = func ident<T: constraint...>(arg...) return_type 
    // arg = ident : type,
    auto func_res = parse_func_sig(parser,func_name.literal,func_name);

    if(!func_res)
    {
        return func_res.error();
    }

    FuncNode* func = *func_res;
    func->attr = func_def.parser_def.attr;
    func_def.root = func;

    auto block_err = block_ast(parser,&func->block);
    if(block_err)
    {
        return block_err;
    }

    // finally add the function def
    return option::none;
}

Option<parse_error> func_decl(Interloper& itl, Parser &parser, const ParsedAttr &attr)
{
    const auto start_span = make_const_span(parser.ctx.tokens,parser.ctx.tok_idx, parser.ctx.tokens.size - parser.ctx.tok_idx);

    // what is the name of our function?
    const auto func_name = next_token(parser);

    if(func_name.type != token_type::symbol)
    {
        return parser_error(parser,parse_error::unexpected_token,func_name,"Expected function name got: %s!",tok_name(func_name.type));  
    }

    if(check_redeclaration(itl,parser.ctx.cur_namespace,func_name.literal,"function"))
    {
        return parse_error::itl_error;
    }

    const auto res = scan_brace_stmt(parser,"Function",func_name.literal,start_span);
    if(!res)
    {
        return res.error();
    }

    const auto func_def = *res;

    const auto def = make_top_level_def(parser,func_def,attr);
    add_func(itl,func_name.literal,parser.ctx.cur_namespace,def);

    return option::none;
}