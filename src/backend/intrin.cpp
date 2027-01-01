void load_addr_slot(Interloper &itl,Function &func,RegSlot dst_slot,AddrSlot addr_slot, u32 size, b32 sign, b32 is_float);
void store_addr_slot(Interloper &itl,Function &func,RegSlot src_slot,AddrSlot addr_slot, u32 size,b32 is_float);
RegSlot collapse_struct_addr_oper(Interloper& itl, Function& func, const AddrSlot struct_slot);

Type* compile_expression(Interloper &itl,Function &func,AstNode *node,RegSlot dst_slot);
ConstValueResult type_check_const_int_expression(Interloper& itl, AstNode* node);

void store_ptr(Interloper &itl,Function& func,RegSlot src_slot,RegSlot ptr,u32 offset,u32 size, b32 is_float);
void compile_move(Interloper &itl, Function &func, const TypedReg& dst, const TypedReg& src);


void lock_return_register(Interloper& itl, Function& func, const FuncSig& sig);

// NOTE: This only handles gpr sized returns, and does not handle hidden args
void call_intrin_func(Interloper& itl, Function& func, const Function& func_call, const std::span<const TypedReg>& regs, RegSlot dst_slot)
{
    const auto user_args = sig_user_span(func_call.sig);

    ArgPass pass = make_arg_pass(func_call.sig);
    for(s32 arg_idx = static_cast<s32>(regs.size()) - 1; arg_idx >= 0; arg_idx--)
    {
        const auto& reg = regs[arg_idx];
        auto& arg = sym_from_slot(itl.symbol_table,user_args[arg_idx]);

        switch(reg.type->kind)
        {
            case type_class::struct_t:
            {
                unimplemented("Pass struct");
                break;
            }

            case type_class::array_t:
            {
                if(is_runtime_size(arg.type))
                {
                    // push in reverse order let our internal functions handle vla conversion
                    const RegSlot len_slot = load_arr_len(itl,func,reg);
                    push_arg(itl,func,pass,len_slot);

                    const RegSlot data_slot = load_arr_data(itl,func,reg);
                    push_arg(itl,func,pass,data_slot);
                }

                // fixed sized array
                else
                {
                    pass_arg(itl,func,pass,reg,arg_idx);
                }                   
                break;
            }

            default:
            {
                pass_arg(itl,func,pass,regs[arg_idx],arg_idx);
                break;
            }
        }        
    }

    const u32 arg_clean = pass_args(itl,func,pass);

    lock_return_register(itl,func,func_call.sig);

    call(itl,func,func_call.label_slot);
    clean_args(itl,func,arg_clean); 

    auto& sig = func_call.sig;
    const bool returns_value = count(sig.return_type) >= 1;

    // store the return value back into a reg (if its actually bound)
    if(returns_value && !is_special_reg(dst_slot,spec_reg::null))
    {
        const auto rv = RegSlot(return_reg_from_type(sig.return_type[0]));
        const TypedReg dst = {.slot=dst_slot,.type=sig.return_type[0]};
        const TypedReg src = {.slot=rv,.type=sig.return_type[0]};
        compile_move(itl,func,dst,src);
    }

    // TODO: Deal with floating point args
    const auto set = RegSet(func_call.sig.locked_regs,reg_type::gpr);
    unlock_reg_set(itl,func,set);
}

void call_intrin_func_no_return(Interloper& itl, Function& func, const Function& func_call, const std::span<const TypedReg>& regs)
{
    call_intrin_func(itl,func,func_call,regs,RegSlot(spec_reg::null));
}

void ir_mem_equal(Interloper& itl, Function& func, AddrSlot v1_addr, AddrSlot v2_addr, u32 size, RegSlot dst_slot)
{
    const RegSlot imm_slot = mov_imm_res(itl,func,size);

    const TypedReg v1 = {.slot=collapse_struct_addr_oper(itl,func,v1_addr),.type=make_reference(itl,make_builtin(itl,builtin_type::byte_t))};
    const TypedReg v2 = {.slot=collapse_struct_addr_oper(itl,func,v2_addr),.type=make_reference(itl,make_builtin(itl,builtin_type::byte_t))};
    const TypedReg imm = {.slot=imm_slot,.type=itl.usize_type};

    const std::array regs = {v1,v2,imm};    

    call_intrin_func(itl,func,*itl.mem_equal,regs,dst_slot);
}

void ir_array_equal(Interloper& itl, Function& func, TypedReg v1, TypedReg v2, RegSlot dst_slot)
{
    const auto size = type_size(itl,index_arr(v1.type));

    // Already bytes we can just pass this directly with no conversion
    if(size == sizeof(u8))
    {
        const std::array regs = {v1,v2};    
        call_intrin_func(itl,func,*itl.array_equal,regs,dst_slot);
        return;
    }

    // Convert both arrays to byte vla
    const TypedReg v1_bytes = new_typed_tmp(itl,func,itl.const_byte_type);
    const TypedReg v2_bytes = new_typed_tmp(itl,func,itl.const_byte_type);

    recast_array(itl,func,reinterpret_cast<ArrayType*>(itl.const_byte_type),v1,v1_bytes.slot);
    recast_array(itl,func,reinterpret_cast<ArrayType*>(itl.const_byte_type),v2,v2_bytes.slot);

    const std::array regs = {v1_bytes,v2_bytes};    

    call_intrin_func(itl,func,*itl.array_equal,regs,dst_slot);
}


void ir_memcpy(Interloper&itl, Function& func, AddrSlot dst_addr, AddrSlot src_addr, u32 size)
{
    static constexpr u32 COPY_LIMIT = 32;

    // multiple of 8 and under the copy limit (don't do this when stack only, as it generates awful code)
    if(size < COPY_LIMIT && (size & (GPR_SIZE - 1)) == 0 && !itl.stack_alloc) 
    {
        const auto tmp = new_tmp(func, GPR_SIZE);

        const u32 count = size / GPR_SIZE;

        for(u32 i = 0; i < count; i++)
        {
            load_addr_slot(itl,func,tmp,src_addr,GPR_SIZE,false,false);
            store_addr_slot(itl,func,tmp,dst_addr,GPR_SIZE,false);

            src_addr.addr.offset += GPR_SIZE;
            dst_addr.addr.offset += GPR_SIZE;
        } 
        
        return;
    }

    const RegSlot imm_slot = mov_imm_res(itl,func,size);

    const RegSlot src_ptr = collapse_struct_addr_oper(itl,func,src_addr);
    const RegSlot dst_ptr = collapse_struct_addr_oper(itl,func,dst_addr);

    const TypedReg imm = {.slot=imm_slot,.type=itl.usize_type};
    const TypedReg src = {.slot=src_ptr,.type=make_reference(itl,make_builtin(itl,builtin_type::byte_t))};
    const TypedReg dst = {.slot=dst_ptr,.type=make_reference(itl,make_builtin(itl,builtin_type::byte_t))};

    const std::array regs = {dst,src,imm};    

    call_intrin_func_no_return(itl,func,*itl.memcpy,regs);
}



void ir_zero(Interloper&itl, Function& func, RegSlot dst_ptr, u32 size)
{
    static constexpr u32 INLINE_LIMIT = 256;

    // multiple of 8 and under the copy limit
    if(size < INLINE_LIMIT && (size & (GPR_SIZE - 1)) == 0 && !itl.stack_alloc) 
    {
        const auto zero = imm_zero(itl,func);

        const u32 count = size / GPR_SIZE;

        for(u32 i = 0; i < count; i++)
        {
            store_ptr(itl,func,zero,dst_ptr,i * GPR_SIZE,GPR_SIZE,false);
        }
        
        return;
    }


    const RegSlot imm_slot = mov_imm_res(itl,func,size);
    const TypedReg imm = {.slot=imm_slot,.type=itl.usize_type};
    const TypedReg dst = {.slot=dst_ptr,.type=make_reference(itl,make_builtin(itl,builtin_type::byte_t))};
    const std::array regs = {dst,imm};
    
    call_intrin_func_no_return(itl,func,*itl.zero_mem,regs);
}


TypeResult type_check_syscall(Interloper &itl,FuncCallNode *func_call)
{
    assert(itl.arch == arch_target::x86_64_t);

    const u32 arg_size = count(func_call->args);

    if(arg_size < 1)
    {
        return compile_error(itl,itl_error::mismatched_args,"expected 3 args for intrin_syscall got {}",arg_size);
    }

    // TODO: Should probably just replace this with a value.
    auto syscall_num_res = type_check_const_int_expression(itl,func_call->args[0]);
    if(!syscall_num_res)
    {
        return syscall_num_res.error();
    }

    for(u32 arg = 1; arg < arg_size; arg++)
    {
        const auto type_res = type_check_expr(itl,func_call->args[arg]);
        if(!type_res)
        {
            return type_res;
        }

        const Type* type = *type_res;

        if(!is_trivial_copy(type))
        {
            return compile_error(itl,itl_error::mismatched_args,"Arg {} of type {} does not fit inside a gpr",arg,type);
        }
    }

   return make_builtin(itl,builtin_type::s64_t);    
}

void compile_syscall(Interloper &itl,Function &func,FuncCallNode *func_call, RegSlot dst_slot)
{
    const u32 arg_size = count(func_call->args);

    // make sure this register doesn't get reused
    lock_reg(itl,func,spec_reg::rax);
    lock_reg(itl,func,spec_reg::rcx);
    lock_reg(itl,func,spec_reg::r11);
    
    const auto syscall_value = func_call->args[0]->known_value.gpr;

    mov_imm(itl,func,RegSlot(spec_reg::rax),syscall_value);

    // rcx and r11 are trashed and rax is the return value
    u64 unlock_set = (1 << x86_gpr::rax) | (1 << x86_gpr::rcx) | (1 << x86_gpr::r11);
    
    const std::array REG_ARGS = {spec_reg::rdi,spec_reg::rsi,spec_reg::rdx,spec_reg::r10,spec_reg::r8,spec_reg::r9};

    for(u32 arg = 1; arg <= REG_ARGS.size(); arg++)
    {
        if(arg_size >= arg + 1)
        {
            const spec_reg locked_reg = REG_ARGS[arg-1];
            lock_reg(itl,func,locked_reg);
            unlock_set = set_bit(unlock_set,special_reg_to_reg(itl.arch,locked_reg));

            compile_expression(itl,func,func_call->args[arg],RegSlot(locked_reg));
        }
    }

    syscall(itl,func);

    if(!is_special_reg(dst_slot,spec_reg::null))
    {
        // move result
        mov_reg(itl,func,dst_slot,RegSlot(spec_reg::rax));
    }
    
    unlock_reg_set(itl,func,RegSet(unlock_set,reg_type::gpr));    
}

const std::array<HashNode<String,IntrinHandler>,INTRIN_TABLE_SIZE> INTRIN_TABLE = std::to_array<HashNode<String,IntrinHandler>>( 
{
    {.key="",.v={.emit=nullptr,.type_check=nullptr}},
    {.key="intrin_syscall",.v={.emit=compile_syscall,.type_check=type_check_syscall}},
});
