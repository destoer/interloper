b32 fit_into_s8(s64 v1)
{
    return in_range<s64>(v1,S8_MIN,S8_MAX);
}

b32 fit_into_s32(s64 v1)
{
    return in_range<s64>(v1,S32_MIN,S32_MAX);
}

b32 fit_into_u32(s64 v1)
{
    return in_range<u64>(v1,0,U32_MAX);
}

Option<itl_error> type_check_pointer(Interloper& itl,const Type* ltype, const Type* rtype, assign_type assign_kind);
Result<TypeDecl*,itl_error> parse_def(Interloper& itl, TypeDecl* decl);

b32 is_builtin(const Type* type)
{
    return type->kind == type_class::builtin_t;
}

b32 is_integer(builtin_type type)
{    
    return builtin_type_info[static_cast<u32>(type)].is_integer;
}

b32 is_integer(const Type* type)
{
    if(!is_builtin(type))
    {
        return false;
    }

    const auto* underlying = reinterpret_cast<const BuiltinType*>(type);
    return is_integer(underlying->builtin);
}

bool is_builtin_type(const Type* type,builtin_type builtin)
{
    if(!is_builtin(type))
    {
        return false;
    }

    const auto* underlying = reinterpret_cast<const BuiltinType*>(type);
    return underlying->builtin == builtin;
}


b32 is_float(const Type* type)
{
    return is_builtin_type(type,builtin_type::f64_t);
}

b32 is_signed(builtin_type type)
{
    return builtin_type_info[static_cast<u32>(type)].is_signed;
}

b32 is_signed(const Type *type)
{
    if(!is_builtin(type))
    {
        return false;
    }

    const auto* underlying = reinterpret_cast<const BuiltinType*>(type);
    return is_signed(underlying->builtin);
}

b32 is_signed_integer(const Type *type)
{
    return is_signed(type) && is_integer(type);
}

b32 is_unsigned_integer(const Type *type)
{
    return !is_signed(type) && is_integer(type);
}


b32 is_array(const Type* type)
{
    return type->kind == type_class::array_t;
}

b32 is_struct(const Type* type)
{
    return type->kind == type_class::struct_t;
}

b32 is_struct_index(const Type* type, u32 idx)
{
    return is_struct(type) && (reinterpret_cast<const StructType*>(type))->struct_idx == idx;
}

b32 is_func_pointer(const Type* type)
{
    return type->kind == type_class::func_pointer_t;
}


b32 is_enum(const Type* type)
{
    return type->kind == type_class::enum_t;
}

b32 is_pointer(const Type* type)
{
    return type->kind == type_class::pointer_t;
}

b32 is_reference(const Type* type)
{
    return type->kind == type_class::pointer_t && (reinterpret_cast<const PointerType*>(type))->pointer_kind == pointer_type::reference;
}

b32 is_bool(const Type* type)
{
    return is_builtin_type(type,builtin_type::bool_t);
}

b32 is_void(const Type* type)
{
    return is_builtin_type(type,builtin_type::void_t);
}

// for arrays
b32 is_runtime_size(const ArrayType* type)
{
    return type->size == RUNTIME_SIZE;
}

b32 is_runtime_size(const Type* type)
{
    return is_runtime_size(reinterpret_cast<const ArrayType*>(type));
}

b32 is_fixed_array(const ArrayType* type)
{
    return !is_runtime_size(type);
}

b32 is_fixed_array(const Type* type)
{
    return is_array(type) && !is_runtime_size(type);
}

b32 is_vla(const Type* type)
{
    return is_array(type) && is_runtime_size(type);
}

b32 is_trivial_copy(const Type *type)
{
    return is_builtin(type) || is_pointer(type) || is_enum(type) || is_func_pointer(type) || is_fixed_array(type);
}


b32 is_string(const ArrayType* type)
{
    return is_builtin_type(type->contained_type,builtin_type::c8_t);
}

b32 is_string(const Type* type)
{
    if(is_array(type))
    {
        return is_string(reinterpret_cast<const ArrayType*>(type));
    }

    return false;
}


b32 is_const(const Type* type)
{
    return type->flags & TYPE_CONST_FLAG;
}

b32 is_const_string(const ArrayType* type)
{
    return is_builtin_type(type->contained_type,builtin_type::c8_t) && is_const(type->contained_type);
}

b32 is_const_string(const Type* type)
{
    if(is_array(type))
    {
        return is_const_string(reinterpret_cast<const ArrayType*>(type));
    }

    return false;
}


b32 is_plain(const Type *type)
{
    return !is_pointer(type) && !is_array(type);
}

b32 is_plain_builtin(const Type* type)
{
    return is_plain(type) && is_builtin(type);
}

b32 is_value_type(const Type* type)
{
    return is_plain(type);
}

u32 builtin_size(builtin_type t)
{
    return builtin_type_info[static_cast<u32>(t)].size;
}

u64 builtin_max(builtin_type t)
{
    return builtin_type_info[static_cast<u32>(t)].max;
}

u64 builtin_min(builtin_type t)
{
    return builtin_type_info[static_cast<u32>(t)].min;
}

const char *builtin_type_name(builtin_type t)
{
    return TYPE_NAMES[static_cast<size_t>(t)];
}

builtin_type cast_builtin(const Type *type)
{
    const auto* underlying = reinterpret_cast<const BuiltinType*>(type);
    return underlying->builtin;
}

const Type* deref_pointer(const Type* type)
{
    const auto* pointer_type = reinterpret_cast<const PointerType*>(type);
    return pointer_type->contained_type;
}

Type* deref_pointer(Type* type)
{
    auto* pointer_type = reinterpret_cast<const PointerType*>(type);
    return pointer_type->contained_type;
}

Type* index_arr(ArrayType* array_type)
{
    return array_type->contained_type;
}

const Type* index_arr(const Type* type)
{
    auto* array_type = reinterpret_cast<const ArrayType*>(type);
    return array_type->contained_type;
}

Type* index_arr(Type* type)
{
    auto* array_type = reinterpret_cast<ArrayType*>(type);
    return array_type->contained_type;
}

// gives back first type that isn't an array
Type* contained_arr_type(ArrayType* array_type)
{
    while(is_array(array_type->contained_type))
    {
        array_type = reinterpret_cast<ArrayType*>(array_type->contained_type);
    }

    return array_type->contained_type;
}


// gives back the absolute bottom type
Type* get_plain_type(Type* type)
{
    for(;;)
    {
        switch(type->kind)
        {
            case type_class::array_t:
            {
                type = index_arr(type);
                break;
            }

            case type_class::pointer_t:
            {
                type = deref_pointer(type);
                break;
            }

            default:
            {
                return type; 
            }
        }
    }

    assert(false);
}


// type creation helpers
template<typename T>
Type* alloc_type(Interloper& itl, type_class kind, u32 flags)
{
    Type* type = reinterpret_cast<Type*>(allocate(itl.type_allocator,sizeof(T)));
    type->kind = kind;
    type->flags = flags;

    return type;
}

template<typename T>
T* alloc_type_cast(Interloper& itl, type_class kind, u32 flags)
{
    return reinterpret_cast<T*>(alloc_type<T>(itl,kind,flags));
}



Type* make_builtin(Interloper& itl, builtin_type type, u32 flags = 0)
{
    auto* builtin = alloc_type_cast<BuiltinType>(itl,type_class::builtin_t,flags);
    builtin->builtin = type;

    return reinterpret_cast<Type*>(builtin);
}

Type* make_pointer(Interloper& itl,Type* contained_type, pointer_type pointer_kind, u32 flags = 0)
{
    auto* pointer_type = alloc_type_cast<PointerType>(itl,type_class::pointer_t,flags);

    pointer_type->contained_type = contained_type;
    pointer_type->pointer_kind = pointer_kind;

    return reinterpret_cast<Type*>(pointer_type);
}

Type* make_reference(Interloper& itl,Type* contained_type, u32 flags = 0)
{
    return make_pointer(itl,contained_type,pointer_type::reference,flags);
}

Type* make_nullable_ptr(Interloper& itl,Type* contained_type, u32 flags = 0)
{
    return make_pointer(itl,contained_type,pointer_type::nullable,flags);   
}


Type* make_struct(Interloper& itl, u32 struct_idx, u32 flags = 0)
{
    auto* struct_type = alloc_type_cast<StructType>(itl,type_class::struct_t,flags);

    struct_type->struct_idx = struct_idx;

    return reinterpret_cast<Type*>(struct_type);
}

Type* make_enum(Interloper& itl, u32 enum_idx, u32 flags = 0)
{
    auto* enum_type = alloc_type_cast<EnumType>(itl,type_class::enum_t,flags);

    enum_type->enum_idx = enum_idx;

    return reinterpret_cast<Type*>(enum_type);
}


Type* make_array(Interloper& itl, Type* contained_type, u32 size, u32 flags = 0)
{
    auto* array_type = alloc_type_cast<ArrayType>(itl,type_class::array_t,flags);

    array_type->size = size;
    array_type->contained_type = contained_type;
    init_arr_sub_sizes(itl,reinterpret_cast<Type*>(array_type));

    return reinterpret_cast<Type*>(array_type);
}

u32 promote_size(u32 size)
{
    if(size < GPR_SIZE)
    {
        return GPR_SIZE;
    }

    return size;
}
