#pragma once
#include <destoer/destoer.h>
using namespace destoer;

#include <error.h>
#include <token.h>
#include <lexer.h>
#include <parser.h>
#include <pool.h>
#include <type.h>
#include <sym.h>
#include <ir.h>


struct Interloper
{
    Array<u8> program;

    u32 error_count = 0;
    // NOLINTNEXTLINE
    u32 max_error_count = 15;
    itl_error first_error_code = itl_error::generic;

    u32 arith_depth = 0;

    String stl_path = "";

    Array<FileContext> saved_ctx;
    FileContext ctx;

    Parser parser;

    FunctionTable func_table;

    // Cur scope saved in FileContext
    NameSpace* global_namespace = nullptr;
    NameSpace* std_name_space = nullptr;

    SymbolTable symbol_table;
    GlobalAlloc global_alloc;

    ConstPool const_pool;

    // TODO: do we want a temp string buffer for other things?
    StringBuffer name_space_buffer;

    // Arena's
    ArenaAllocator list_allocator;
    ArenaAllocator namespace_allocator;

    ParserAllocator parser_alloc;
    Array<Array<Token>> file_tokens;
    
    // for longer lived strings, e.g func defs symbol names etc
    ArenaAllocator string_allocator;

    // allocating all things types!
    ArenaAllocator type_allocator;

    Array<Type*> alias_table;

    Type* usize_type = nullptr;
    Type* const_usize_type = nullptr;

    Type* ssize_type = nullptr;
    Type* const_ssize_type = nullptr;
    
    Type* void_type = nullptr;
    Type* byte_ptr_type = nullptr;

    Type* string_type = nullptr;
    Type* const_string_type = nullptr;

    Type* const_byte_type = nullptr;

    Type* bool_type = nullptr;

    // Array copy for debug printing of ast
    Array<TypeDef*> type_decl;

    Array<GlobalDeclNode*> constant_decl;
    Array<GlobalDeclNode*> global_decl;
    Function* global_func = nullptr;

    // memory collection for func pointer types
    Array<FuncSig*> func_pointer;

    StructTable struct_table;
    EnumTable enum_table;
    RttiCache rtti_cache;

    GenericOverloadContext generic_overload;


    DeferNode* cur_defer_node = nullptr;
    Array<DeferNode*> defer_stack;




    // targeting info
    arch_target arch = arch_target::x86_64_t;
    os_target os = os_target::linux_t;

    AsmEmitter asm_emitter;

    // compiler config

    // diagnostic
    b32 print_ast = false;
    b32 print_ir = false;
    b32 print_tokens = false;
    
    b32 print_reg_allocation = false;

    b32 print_types = false;

    // compiler options
    b32 rtti_enable = true;

    b32 optimise = false;
    b32 stack_alloc = false;

    b32 compile_only = false;

    b32 debug = true;

    b32 itl_log = false;

    double backend_time = 0.0;
    double code_gen_time = 0.0;
    double parsing_time = 0.0;
    double optimise_time = 0.0;
    double type_checking_time = 0.0;

    u32 lines = 0;

    // Startup functions
    Function* memcpy = nullptr;
    Function* zero_mem = nullptr;
    Function* mem_equal = nullptr;
    Function* array_equal = nullptr;
    Function* start = nullptr;

    IrRegSpanStorage reg_span_storage{};
    IrRegSpan reg_span = make_ir_reg_span(reg_span_storage);
};

void pop_context(Interloper& itl);

struct [[nodiscard]] FileContextGuard
{
    explicit FileContextGuard(Interloper& itl) : itl(itl) {}
    ~FileContextGuard()
    {
        pop_context(itl);
    }

    FileContextGuard(const FileContextGuard& other) = default;
    FileContextGuard(FileContextGuard&& other) = default;
    FileContextGuard& operator=(const FileContextGuard& other) = delete;
    FileContextGuard& operator=(FileContextGuard&& other) = delete;

    Interloper& itl;
};


#include <bit>

inline u32 log2(u32 idx)
{
    if(idx == 0)
    {
        return 0;
    }

    return std::bit_width(idx) - 1;      
}

inline bool is_pow2(u64 x)
{
    return (x & (x - 1)) == 0 && x != 0;
}


template<typename T, typename Y>
inline T bit_cast(Y v)
{
    static_assert(sizeof(T) == sizeof(Y));

    T out;
    memcpy(&out,&v,sizeof(out));

    return out;
}

inline u64 bit_cast_from_f64(f64 v)
{
    return bit_cast<u64,f64>(v);
}

inline f64 bit_cast_to_f64(u64 v)
{
    return bit_cast<f64,u64>(v);
}

ConstValueResult type_check_const_int_expression(Interloper& itl, AstNode* node);
u32 align_val(u32 v,u32 alignment);

void push_context(Interloper& itl);
void pop_context(Interloper& itl);
void trash_context(Interloper& itl, String filename,NameSpace* cur_scope, const AstNode* expr);
FileContextGuard switch_context(Interloper& itl, String filename,NameSpace* cur_scope, const AstNode* expr);
Option<itl_error> compile_constants(Interloper& itl);
const char* find_itl_install_dir();

// NOTE: We will have to pass an explicit depth here
void print_depth(u32 depth);

struct Depth
{
    explicit Depth(u32 depth)
    {
        this->depth = depth;
    }

    u32 depth = 0;
};


// Base case just print the string
void print_itl([[maybe_unused]] Interloper& itl, const String& fmt)
{
    printf("%s",fmt.buf);
}

String type_name(Interloper& itl,const Type *type);

template <typename Param>
void print_specifier_itl([[maybe_unused]] Interloper& itl, const Param& parameter)
{
    if constexpr(std::is_integral_v<Param>)
    {
        if constexpr(sizeof(Param) > sizeof(u32))
        {
            printf("0x%lx",parameter);
        }

        else
        {
            printf("0x%x",parameter);
        }
    }

    else if constexpr(std::is_same_v<Param,String>)
    {
        printf("%s",parameter.buf);
    }

    else if constexpr(std::is_same_v<Param,const char*> || std::is_same_v<Param,char*>)
    {
        printf("%s",parameter);
    }

    else if constexpr(std::is_same_v<Param,f64>)
    {
        printf("%f",parameter);
    }

    else if constexpr(std::is_same_v<Param,Depth>)
    {
        print_depth(parameter.depth);
    }

    else if constexpr(std::is_same_v<Param,NameSpace*>)
    {
        if(parameter)
        {
            printf("%s::",parameter->full_name.buf);
        }
    }

    // TODO: There must be an easy way to just inner const qualify a type?
    else if constexpr(std::is_same_v<Param,const Type*> ||  std::is_same_v<Param,Type*> ||
        std::is_same_v<Param,const ArrayType*> || std::is_same_v<Param,ArrayType*> ||
        std::is_same_v<Param,const PointerType*> || std::is_same_v<Param,PointerType*> ||
        std::is_same_v<Param,const StructType*> || std::is_same_v<Param,StructType*> ||
        std::is_same_v<Param,const EnumType*> || std::is_same_v<Param,EnumType*> 
    )
    {
        if(parameter)
        {
            printf("(%s)",type_name(itl,reinterpret_cast<const Type*>(parameter)).buf);
        }
    }

    else
    {
        static_assert(false);
    }
}

// NOTE: We are using this because we cannot pass non POD types as va_args (cannot default initialize fields).
// We also cannot use std::format as we need to pass through a context for accessing compiler state.
template <typename Param, typename ...Params>
void print_itl(Interloper& itl, const String& fmt, const Param& parameter, Params... parameters)
{
    size_t i = 0;
    for(i = 0; i < fmt.size; i++)
    {
        // NOTE: We rely on the null term here for peeking to be legal.
        if(fmt[i] == '{' && fmt[i + 1] == '}')
        {
            print_specifier_itl(itl, parameter);
            i += 2;
            break;
        }

        else
        {
            putchar(fmt[i]);
        }
    }

    // Recursive on the next arg
    if(i != fmt.size)
    {
        String copy = string_offset(fmt,i);
        print_itl(itl, copy, parameters...);
    }
}

// NOTE: We are using this because we cannot pass non POD types as va_args (cannot default initialize fields).
// We also cannot use std::format as we need to pass through a context for accessing compiler state.
template <typename ...Params>
void println_itl(Interloper& itl, const String& fmt, Params... parameters)
{
    print_itl(itl,fmt,std::forward<Params>(parameters)...);
}

// TODO: We should rename the bottom level primitives to make sure we have updated the fmt strings
template <typename ...Params>
inline itl_error compile_error2(Interloper &itl,itl_error error,const String& fmt, Params... parameters)
{
    itl.error_count += 1;

    if(itl.error_count == 1)
    {    
        itl.first_error_code = error;
    }

    // Only report the first 15 errors
    else if(itl.error_count > itl.max_error_count)
    {
        return error;
    }

    if(itl.ctx.filename != "")
    {
        const auto [line,col] = get_line_info(itl.ctx.filename,itl.ctx.expr->idx);

        printf("error: %s %d:%d: ",itl.ctx.filename.buf,line,col);


        println_itl(itl,fmt,std::forward<Params>(parameters)...);

        print_line(itl.ctx.filename,line);
    }

    else 
    {
        printf("error: ");

        println_itl(itl,fmt,std::forward<Params>(parameters)...);
    }

    return error;
}

template <typename ...Params>
[[noreturn]]
inline void compile_panic2(Interloper &itl,itl_error error,const String& fmt, Params... parameters)
{
    (void)compile_error2(itl,error,fmt,std::forward<Params>(parameters)...);
    exit(1);
}
