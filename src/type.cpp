#include <interloper.h>

DefInfo* lookup_definition(NameSpace* root, const String& name);
void print_namespace_tree(NameSpace* root, u32 depth);
void init_arr_sub_sizes(Interloper&itl,Type* type);
void store_arr_data(Interloper& itl, Function& func, RegSlot slot, RegSlot data);
void store_arr_len(Interloper& itl, Function& func, RegSlot slot,RegSlot len);

RegSlot mul_imm_res(Interloper& itl, Function& func, RegSlot src,u64 imm);
RegSlot udiv_imm_res(Interloper& itl, Function& func, RegSlot src,u64 imm);

const BuiltinTypeInfo builtin_type_info[BUILTIN_TYPE_SIZE] =
{
    {.type=builtin_type::u8_t, .is_integer=true, .is_signed=false, .size=1, .min=0, .max=0xff},
    {.type=builtin_type::u16_t, .is_integer=true, .is_signed=false ,.size=2, .min=0, .max=0xffff},
    {.type=builtin_type::u32_t, .is_integer=true, .is_signed=false ,.size=4, .min=0, .max=0xffffffff},
    {.type=builtin_type::u64_t, .is_integer=true, .is_signed=false ,.size=8,  .min=0, .max=static_cast<u64>(0xffffffff'ffffffff)},

    {.type=builtin_type::s8_t, .is_integer=true, .is_signed=true, .size=1, .min=static_cast<u64>(-static_cast<s64>(0xff / 2)), .max=(0xff / 2)},
    {.type=builtin_type::s16_t, .is_integer=true, .is_signed=true ,.size=2,  .min=static_cast<u64>(-static_cast<s64>(0xffff / 2)), .max=(0xffff / 2)},
    {.type=builtin_type::s32_t, .is_integer=true, .is_signed=true ,.size=4,  .min=static_cast<u64>(-static_cast<s64>(0xffffffff / 2)), .max=(0xffffffff / 2)},
    {.type=builtin_type::s64_t, .is_integer=true, .is_signed=true ,.size=8,  .min=static_cast<u64>(-static_cast<s64>(0xffffffff'ffffffff / 2)), .max=static_cast<u64>(0xffffffff'ffffffff / 2)},

    {.type=builtin_type::c8_t, .is_integer=true, .is_signed=false, .size=1, .min=0, .max=0xff},

    {.type=builtin_type::byte_t, .is_integer=true, .is_signed=false, .size=1, .min=0, .max=0xff},

    {.type=builtin_type::bool_t, .is_integer=false, .is_signed=false ,.size=1,  .min=0, .max=1},

    // note: the range limits on this aren't really integral
    {.type=builtin_type::f64_t, .is_integer=false, .is_signed=false ,.size=8,  .min=0, .max=static_cast<u64>(0xffffffff'ffffffff)},

    {.type=builtin_type::null_t, .is_integer=false,.is_signed=false, .size=GPR_SIZE,.min=0,.max=0},

    // internal

    {.type=builtin_type::void_t, .is_integer=false, .is_signed=false, .size=0, .min=0, .max=0},
};


#include "type/helper.cpp"
#include "type/format.cpp"
#include "type/size.cpp"
#include "type/lookup.cpp"
#include "type/checker.cpp"
#include "type/ast.cpp"
#include "type/cast.cpp"
#include "defer.cpp"

void add_type_to_scope(NameSpace* name_space, TypeDecl* decl)
{
    DefInfo info;
    info.type = definition_type::type;
    info.type_decl = decl;

    add(name_space->table,decl->name,info);
}

void add_internal_type_decl(Interloper& itl, u32 type_idx, const String& name, type_kind kind)
{
    TypeDecl* type_decl = alloc_type_decl<TypeDecl>(itl);

    type_decl->type_idx = type_idx;
    type_decl->name = name;
    type_decl->kind = kind;
    type_decl->name_space = itl.global_namespace;
    type_decl->state = type_def_state::checked;
    
    add_type_to_scope(itl.global_namespace,type_decl);    
}


void add_type_definition(Interloper& itl, type_def_kind kind, const TopLevelDefinition& type_def, const String& name, 
    const String& filename, NameSpace* name_space)
{
    TypeDef* definition = alloc_type_decl<TypeDef>(itl);

    definition->decl.name = name;
    definition->decl.flags = TYPE_DECL_DEF_FLAG;
    definition->decl.name_space = name_space;
    definition->decl.kind = type_kind(kind);
    definition->decl.root = nullptr;

    definition->filename = filename;
    definition->type_def = type_def;
    definition->kind = kind;

    push_var(itl.type_decl,definition);
    add_type_to_scope(name_space,reinterpret_cast<TypeDecl*>(definition));
}


Result<b32, itl_error> is_type_checked(Interloper& itl, const TypeLookupInfo& info)
{
    const auto res = lookup_incomplete_decl(itl,info);
    if(!res)
    {
        return res.error();
    }

    const auto type_decl = *res;
    return type_decl->state == type_def_state::checked;
}


ConstValueResult access_builtin_type_info(Interloper& itl, builtin_type type, const String& member_name)
{
    const BuiltinTypeInfo& info = builtin_type_info[static_cast<u32>(type)];

    if(member_name == "size")
    {
        return ConstValue{.type=make_builtin(itl,builtin_type::u32_t),.value=static_cast<u64>(info.size)};
    }

    else if(member_name == "max")
    {
        return ConstValue{.type=make_builtin(itl,builtin_type::u32_t),.value=info.max};
    }

    else if(member_name == "min")
    {
        return ConstValue{.type=make_builtin(itl,builtin_type::u32_t),.value=info.min};
    }

    return compile_error(itl,itl_error::undefined_type_oper,"unknown type info for builtin type %s.%S",TYPE_NAMES[static_cast<u32>(type)],member_name);
}



TypeResult access_builtin_type_info(Interloper& itl, Function& func, RegSlot dst_slot, builtin_type type, const String& member_name)
{
    auto type_info_res = access_builtin_type_info(itl,type,member_name);

    if(!type_info_res)
    {
        return type_info_res.error();
    }

    auto data = *type_info_res;
    mov_imm(itl,func,dst_slot,data.value);

    return data.type;
}


ConstValueResult access_type_info(Interloper& itl,const TypeDecl& type_decl, const String& member_name)
{
    switch(type_decl.kind)
    {
        case type_kind::builtin:
        {
            auto type = builtin_type(type_decl.type_idx);

            return access_builtin_type_info(itl,type,member_name);
        }

        case type_kind::struct_t:
        {
            if(member_name == "size")
            {
                const auto& structure = itl.struct_table[type_decl.type_idx];
                const u64 size = structure.size;

                return ConstValue{.type=make_builtin(itl,builtin_type::u32_t),.value=size};
            }

            else
            {
                return compile_error(itl,itl_error::enum_type_error,"unknown type info for struct %S",type_decl.name);
            }
        }

        case type_kind::enum_t:
        {
            if(member_name == "len")
            {
                const auto enumeration = itl.enum_table[type_decl.type_idx];

                const u64 enum_len = enumeration.member_map.size;

                return ConstValue{.type=make_builtin(itl,builtin_type::u32_t),.value=enum_len};
            }

            else
            {
                return compile_error(itl,itl_error::enum_type_error,"unknown type info for enum %S",type_decl.name);
            }
        }

        case type_kind::alias_t:
        {
            return compile_error(itl,itl_error::generic_type_error,"cannot access type properties on alias %S",type_decl.name);
        }
    }

    assert(false);
}

TypeResult access_type_info(Interloper& itl, Function& func, RegSlot dst_slot, const TypeDecl& type_decl, const String& member_name)
{
    auto type_info_res = access_type_info(itl,type_decl,member_name);

    if(!type_info_res)
    {
        return type_info_res.error();
    }

    auto [type,ans] = *type_info_res;

    mov_imm(itl,func,dst_slot,ans);

    return type;
}



void add_internal_alias(Interloper& itl, Type* type,const String& name)
{
    const u32 type_idx = count(itl.alias_table);
    add_internal_type_decl(itl,type_idx,name,type_kind::alias_t); 
    push_var(itl.alias_table,type);   
}

void finalise_type(TypeDecl& decl, u32 type_idx)
{
    decl.type_idx = type_idx;
    decl.state = type_def_state::checked;
}

Result<TypeDecl*,itl_error> parse_alias_def(Interloper& itl, TypeDecl& decl)
{
    auto* node = reinterpret_cast<AliasNode*>(decl.root);

    auto type_res = get_complete_type(itl,node->type);

    if(!type_res)
    {
        return type_res.error();
    }

    Type* type = *type_res;

    if(itl.print_types)
    {
        printf("type alias %s = %s\n",node->name.buf,type_name(itl,type).buf);
    }

    const u32 type_idx = count(itl.alias_table);
    finalise_type(decl,type_idx);
    push_var(itl.alias_table,type); 

    return &decl;
}

void declare_compiler_type_aliases(Interloper& itl) 
{
    /// usize
    add_internal_alias(itl,make_builtin(itl,builtin_type::u64_t),"usize");

    // ssize
    add_internal_alias(itl,make_builtin(itl,builtin_type::s64_t),"ssize");

    // string
    add_internal_alias(itl,itl.string_type,"string");
}

Result<TypeDecl*,itl_error> parse_struct_def(Interloper& itl, TypeDecl& decl);
Result<TypeDecl*,itl_error> parse_alias_def(Interloper& itl, TypeDecl& decl);
Result<TypeDecl*,itl_error> parse_enum_def(Interloper& itl, TypeDecl& decl, Set<u64>& set);

Result<TypeDecl*,itl_error> parse_def(Interloper& itl, TypeDecl* decl)
{
    log(itl.itl_log,"Parse type: %s\n",decl->name.buf);
    // this node make be from a different context
    // save the current one
    push_context(itl);

    Result<TypeDecl*, itl_error> res = decl;

    switch(decl->state)
    {
        case type_def_state::not_checked:
        {
            // mark as checking to lock this against recursion!
            decl->state = type_def_state::checking;

            switch(decl->kind)
            {
                case type_kind::struct_t:
                {
                    res = parse_struct_def(itl,*decl);
                    break;
                }

                case type_kind::alias_t:
                {
                    res = parse_alias_def(itl,*decl);
                    break;
                }

                case type_kind::enum_t: 
                {
                    auto set = make_set<u64>();

                    res = parse_enum_def(itl,*decl,set);
                    destroy_set(set);
                    break;
                }

                case type_kind::builtin: break;
            }

            break;
        }

        case type_def_state::checking:
        {
            // TODO: add heuristics to scan for where!
            return compile_error(itl,itl_error::black_hole,"Parse def: type %S is recursively defined",decl->name);
        }

        // already checked we don't care
        case type_def_state::checked:
        {
            break;
        }
    }

    log(itl.itl_log,"Finish parsing type: %s\n",decl->name.buf);

    pop_context(itl);
    return res;
}


void destroy_attribute(ParsedAttr attribute)
{
    destroy_arr(attribute.attr);
}

void destroy_sig(FuncSig& sig)
{
    destroy_arr(sig.return_type);
    destroy_arr(sig.args_sym);
    destroy_arr(sig.args_reg);
    destroy_arr(sig.fixed_args);
    destroy_arr(sig.pass_as_reg);
    destroy_attribute(sig.attribute);
}

void destroy_func(Function& func)
{
    destroy_sig(func.sig);

    for(auto& reg : func.local.registers)
    {
        destroy_reg(reg);
    }

    destroy_arr(func.local.registers);
    destroy_emitter(func.emitter);
}