#include <interloper.h>
#include "type.cpp"

SymbolScopeGuard enter_new_anon_scope(SymbolTable& sym_table)
{
    sym_table.ctx->name_space = new_anon_scope(*sym_table.namespace_allocator,sym_table.ctx->name_space);
    return SymbolScopeGuard(sym_table);
}

void destroy_scope(SymbolTable &sym_table)
{
    if(sym_table.ctx->name_space)
    {
        sym_table.ctx->name_space = sym_table.ctx->name_space->parent;
    }
}


// NOTE: reference may move, hold the slot if needed for extended periods
Symbol& sym_from_slot(SymbolTable &table, SymSlot slot)
{
    return table.sym_lookup[slot.handle]; 
}

const Symbol& sym_from_slot(const SymbolTable &table, SymSlot slot)
{
    return table.sym_lookup[slot.handle]; 
}

const char* spec_reg_name(spec_reg reg);

Reg& reg_from_slot(SymbolTable &table,RegTable& local, const RegSlot& slot)
{
    switch(slot.kind)
    {
        case reg_kind::local:
        {
            return local.registers[slot.local.handle];
        }

        case reg_kind::global:
        {
            return table.global.registers[slot.global.handle];
        }

        // These don't have registers backing them
        default:
        {
            crash_and_burn("Attempt to access special register as slot %s",spec_reg_name(slot.spec));
        }
    }
}

Reg& reg_from_slot(SymbolTable &table,Function& func, const RegSlot& slot)
{
    return reg_from_slot(table,func.local,slot);
}

Reg& reg_from_slot(Interloper& itl,Function& func, const RegSlot& slot)
{
    return reg_from_slot(itl.symbol_table,func,slot);
}

Symbol* get_sym_internal(SymbolTable &sym_table,const String &sym, NameSpace* name_space)
{
    const DefInfo* def_info = lookup_typed_definition(name_space? name_space : sym_table.ctx->name_space,sym,definition_type::variable);

    if(def_info)
    {
        const auto slot = sym_from_idx(def_info->handle);
        Symbol& sym = sym_from_slot(sym_table,slot);
        sym.references += 1;

        return &sym;
    }

    return nullptr;
}

Symbol* get_sym(SymbolTable &sym_table,const String &sym)
{
    return get_sym_internal(sym_table,sym,nullptr);
}

Symbol* get_sym_scoped(SymbolTable &sym_table,const String &sym, NameSpace* name_space)
{
    return get_sym_internal(sym_table,sym,name_space);
}


b32 symbol_exists(SymbolTable &sym_table,const String &sym)
{
    return get_sym(sym_table,sym) != nullptr;
}


Reg make_reg_sym(Interloper& itl, RegSlot reg_slot, Symbol& sym, u32 flags)
{
    auto reg = make_reg(itl,reg_slot,sym.type);
    reg.flags |= flags;

    reg.sym_slot = sym.sym_slot;
    reg.reg_slot = reg_slot;

    sym.reg_slot = reg_slot;


    return reg;
}

// NOTE: This must be a global reg segment if local is not passed
SymSlot add_symbol_reg(Interloper& itl,RegTable* local, Symbol& sym, reg_segment segment, u32 flags = 0)
{
    auto& table = itl.symbol_table;
    sym.sym_slot  = {count(table.sym_lookup)};
    
    switch(segment)
    {
        case reg_segment::local:
        {
            LocalSlot local_slot = {count(local->registers)};
            push_var(local->registers,make_reg_sym(itl,RegSlot(local_slot),sym,flags));
            sym.local = local;
            break;
        }

        case reg_segment::global:
        case reg_segment::constant:
        {
            GlobalSlot global = {count(table.global.registers)};

            auto reg = make_reg_sym(itl,RegSlot(global),sym,flags);
            reserve_global_alloc(itl,reg);
            reg.segment = segment;
            
            // Treat globals as aliased
            reg.flags |= ALIASED;

            push_var(table.global.registers,reg);
            break;
        }
    }

    push_var(table.sym_lookup,sym);

    return sym.sym_slot;
}

RegSlot add_function_stack_arg_reg(Interloper& itl, RegTable* local, Symbol& sym)
{
    add_symbol_reg(itl,local,sym,reg_segment::local,STACK_ARG | STACK_ALLOCATED);

    return sym.reg_slot;
}


Symbol make_sym(Interloper& itl, const String& name, Type* type)
{
    auto& table = itl.symbol_table;

    Symbol symbol = {};
    symbol.name = copy_string(*table.string_allocator,name);
    symbol.type = type;

    symbol.ctx = itl.ctx;
    symbol.arg_offset = NON_ARG;

    return symbol;
}

Symbol make_sym_arg(Interloper& itl,const String& name, Type* type, u32 arg_offset)
{
    auto sym = make_sym(itl,name,type);
    sym.arg_offset = arg_offset;
    
    return sym;
}

// add symbol to the scope table
void add_sym_to_scope(SymbolTable &sym_table, Symbol &sym)
{
    const DefInfo info = {definition_type::variable,{sym.sym_slot.handle}};
    add(sym_table.ctx->name_space->table,sym.name, info);
}    

Result<SymSlot,itl_error> add_symbol(Interloper &itl,RegTable* local,reg_segment segment,const String &name, Type *type)
{
    auto& sym_table = itl.symbol_table;
    if(symbol_exists(itl.symbol_table,name))
    {
        return compile_error(itl,itl_error::redeclaration,"symbol '{}' is already declared",name);
    }

    auto sym = make_sym(itl,name,type);
    add_symbol_reg(itl,local,sym,segment);

    add_sym_to_scope(sym_table,sym);

    return sym.sym_slot;
}

Result<SymSlot,itl_error> add_local_symbol(Interloper &itl,Function& func,const String &name, Type *type)
{
    return add_symbol(itl,&func.local,reg_segment::local,name,type);
}

Result<SymSlot,itl_error> add_global(Interloper& itl,const String &name, Type *type, b32 constant)
{
    if(symbol_exists(itl.symbol_table,name))
    {
        return compile_error(itl,itl_error::redeclaration,"symbol '{}' is already declared",name);
    }

    auto sym = make_sym(itl,name,type);
    const auto slot = add_symbol_reg(itl,nullptr,sym,constant? reg_segment::constant : reg_segment::global);

    // add this into the top level scope
    const DefInfo info = {definition_type::variable,{slot.handle}};
    add(itl.global_namespace->table,sym.name, info);    

    return slot;
}

LabelSlot label_from_idx(u32 handle)
{
    LabelSlot slot;
    slot.handle = handle;

    return slot;
}

LabelSlot add_label(SymbolTable &sym_table,const String &name)
{
    Label label;
    label.name = copy_string(*sym_table.string_allocator,name);
    label.offset = U32_MAX;

    const u32 handle = count(sym_table.label_lookup);

    push_var(sym_table.label_lookup,label);

    return label_from_idx(handle);
}

void destroy_register_table(RegTable& table)
{
    for(auto& reg : table.registers)
    {
        destroy_reg(reg);
    }

    destroy_arr(table.registers);
}

void destroy_sym_table(SymbolTable &sym_table)
{
    destroy_register_table(sym_table.global);
    destroy_arr(sym_table.sym_lookup);
    destroy_arr(sym_table.label_lookup);
}

void print(Interloper& itl,const Symbol& sym)
{
    printf("name: %s\n",sym.name.buf);
    printf("type: %s\n",type_name(itl,sym.type).buf);
    printf("arg_offset: %x\n",sym.arg_offset);
}

void dump_slots(Interloper& itl,SymLookup &sym_lookup)
{
    for(u32 i = 0; i < count(sym_lookup); i++)
    {
        print(itl,sym_lookup[i]);
    }
}

Label& label_from_slot(LabelLookup& lookup, LabelSlot slot)
{
    return lookup[slot.handle];
}

const Label& label_from_slot(const LabelLookup& lookup, LabelSlot slot)
{
    return lookup[slot.handle];
}


String alloc_name_space_name(ArenaAllocator& allocator,const String& name_space, const String& name)
{
    // just as is
    if(name_space == "")
    {
        return copy_string(allocator,name);
    }

    // name_space + "::" + name;
    StringBuffer buffer;

    push_string(allocator,buffer,name_space);
    push_string(allocator,buffer,"::");
    push_string(allocator,buffer,name);

    // null term the buffer
    push_char(allocator,buffer,'\0');

    return make_string(buffer);
}

TypedReg typed_reg(const Symbol& sym)
{
    return TypedReg{.slot=sym.reg_slot,.type=sym.type};
}

TypedAddr typed_addr_from_reg(const TypedReg& reg, u32 offset)
{
    return TypedAddr{.addr_slot=make_pointer_addr(reg.slot,offset),.type=reg.type};
}

TypedAddr typed_addr(const Symbol& sym)
{
    // A fixed array is not a real struct so we have to lie.
    if(is_fixed_array(sym.type))
    {
        return TypedAddr{.addr_slot=make_pointer_addr(sym.reg_slot,0),.type=sym.type};
    }

    return TypedAddr{.addr_slot=make_struct_addr(sym.reg_slot,0),.type=sym.type};
}

Reg& reg_from_global(SymbolTable& symbol_table, GlobalSlot slot)
{
    return symbol_table.global.registers[slot.handle];
}


Reg& reg_from_global(Interloper& itl, GlobalSlot slot)
{
    return reg_from_global(itl.symbol_table,slot);
}

Reg& reg_from_local(RegTable& local, LocalSlot slot)
{
    return local.registers[slot.handle];
}

Reg& reg_from_local(Function& func, LocalSlot slot)
{
    return reg_from_local(func.local,slot);
}

Reg& local_reg_from_sym(const Symbol& sym)
{
    return reg_from_local(*sym.local,sym.reg_slot.local);
}

Reg& global_reg_from_sym(Interloper& itl, const Symbol& sym)
{
    return reg_from_global(itl,sym.reg_slot.global);
}


RegResult symbol(Interloper &itl, SymbolNode* sym_node)
{
    const auto sym_ptr = get_sym_internal(itl.symbol_table,sym_node->name,sym_node->name_space);
    if(!sym_ptr)
    {
        return compile_error(itl,itl_error::undeclared,"Symbol '{}{}' used before declaration",sym_node->name_space,sym_node->name);
    }

    const auto &sym = *sym_ptr;

    return typed_reg(sym);
}
