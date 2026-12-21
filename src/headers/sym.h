#pragma once
#include <error.h>
#include <parser.h>

struct FileContext
{
    String filename = "";
    NameSpace *name_space = nullptr;
    const AstNode* expr = nullptr;
};



// NOTE: this may move during expression compilation
// prefer holding a slot to a reference
struct Symbol
{
    String name;
    Type* type = nullptr;

    RegSlot reg_slot;
    SymSlot sym_slot;
    RegTable* local = nullptr;

    u32 arg_offset = NON_ARG;
    u32 references = 0;

    KnownValue known_value;

    FileContext ctx;
};

struct SymbolNode;
RegResult symbol(Interloper &itl, SymbolNode* sym_node);
Result<SymSlot,itl_error> add_local_symbol(Interloper &itl,Function& func,const String &name, Type *type);
Result<SymSlot,itl_error> add_symbol(Interloper &itl,RegTable* local,reg_segment segment,const String &name, Type *type);
Result<SymSlot,itl_error> add_global(Interloper& itl,const String &name, Type *type, b32 constant);

struct Label 
{
    String name;

    // NOTE: holds final label after asm pass
    // before this it holds a block slot associated with it
    u32 offset{};  
};




struct FuncNode;


struct FixedArg
{
    spec_reg spec;
    RegSlot slot;
};


// NOTE: this is everything required to describe an abstract function
// so it can be used for function pointers
struct FuncSig
{
    Array<Type*> return_type;

    // gives slots into the main symbol table
    Array<SymSlot> args_sym;
    Array<RegSlot> args_reg;
    Array<FixedArg> fixed_args; 
    Array<u32> pass_as_reg;
    
    u32 max_reg_pass = 0;
    u32 locked_regs = 0;
    u32 locked_args = 0;

    b32 va_args = false;
    u32 hidden_args = 0;
    u32 call_stack_size = 0;

    ParsedAttr attribute;
};


struct ArgPass
{
    Array<RegSlot> args;
    u32 arg_clean = 0;
    ConstSpan<u32> pass_as_reg;
    ConstSpan<FixedArg> fixed_args;
};

ArgPass make_arg_pass(const FuncSig& sig);
u32 pass_args(Interloper& itl, Function& func, ArgPass& pass);
void pass_arg(Interloper& itl, Function& func, ArgPass& pass,const TypedReg& reg, u32 arg_idx);

// NOTE: a func pointer is not a pointer to this struct
// just this struct  
struct FuncPointerType
{
    Type type;

    FuncSig sig;
};

const u32 FUNC_CALL_FUNC_POINTER_FLAG = (1 << 0);
const u32 FUNC_CALL_FUNC_POINTER_EXPR_FLAG = (1 << 1);


struct FuncCall
{
    FuncSig sig = {};
    String name = {};

    union
    {
        LabelSlot label_slot;
        RegSlot reg_slot = {};
    };

    u32 flags = 0;
    ConstSpan<Generic> generic;
};

struct Function
{
    String name;
    NameSpace* name_space = nullptr;

    FuncSig sig;

    RegTable local;

    // IR code for function
    IrEmitter emitter;

    LabelSlot label_slot = {INVALID_HANDLE};

    FuncNode* root = nullptr;
    b32 used = false;

    b32 leaf_func = true;
    b32 from_generic = false;

    FuncCall call_info;

    b32 stack_alloc = false;
};

using FuncOverloadTable = Array<Function*>;


struct GenericOverloadContext
{
    GenericOverload current_overload;
    Array<GenericOverload> overload;
};

struct GenericScopeGuard
{
    GenericScopeGuard(GenericOverloadContext& ctx, const GenericOverload& overload) : ctx(ctx)  
    {
        ctx.current_overload = overload;
        push_var(ctx.overload,overload);
    }

    ~GenericScopeGuard() 
    {
        pop(ctx.overload);

        if(ctx.overload)
        {
            ctx.current_overload = ctx.overload[count(ctx.overload) - 1];
        }
    }

    GenericScopeGuard(const GenericScopeGuard& other) = default;
    GenericScopeGuard(GenericScopeGuard&& other) = default;
    GenericScopeGuard& operator=(const GenericScopeGuard& other) = delete;
    GenericScopeGuard& operator=(GenericScopeGuard&& other) = delete;

    GenericOverloadContext& ctx;
};


struct FunctionDef
{
    FuncNode* root = nullptr;
    TopLevelDefinition parser_def;

    // NOTE: we may not actually compile the function
    // we also don't want the memory to move when we insert
    // new ones
    Function* func = nullptr;
    NameSpace* name_space = nullptr;
    String name;

    GenericOverload generic_base;
    FuncOverloadTable generic_overload;
};

struct FunctionTable
{
    Array<FunctionDef> table;
    Array<Function*> used;
    Array<Function*> unused;
    ArenaAllocator arena;
};

Result<Function*,itl_error> finalise_func(Interloper& itl, FunctionDef& func_def, FuncCallNode* func_call = nullptr, bool forced = false);

b32 func_exists(Interloper& itl, const String& name, const String& name_space);

Function* lookup_opt_scoped_function(Interloper& itl, NameSpace* name_space, const String& name);
Function* lookup_opt_global_function(Interloper& itl, const String& name);

Function* lookup_internal_function(Interloper& itl, const String& name);

enum class func_sig_kind
{
    function,
    function_pointer,
    generic,
};

Option<itl_error> parse_func_sig(Interloper& itl,RegTable* local,NameSpace* name_space,FuncSig& sig,const FuncNode& node, func_sig_kind kind);

struct Interloper;

void mark_used(Interloper& itl, Function& func);


using LabelLookup = Array<Label>;

enum class definition_type
{
    function,
    variable,
    type,
};


static constexpr std::array DEFINITION_TYPE_NAMES = 
{
    "function",
    "variable",
    "type",
};

struct DefInfo
{
    definition_type type = definition_type::variable;
    union
    {
        u32 handle;
        TypeDecl* type_decl = nullptr;
    };
};

inline const char* definition_type_name(const DefInfo* info)
{
    return DEFINITION_TYPE_NAMES[static_cast<u32>(info->type)];
}

struct NameSpace
{
    NameSpace* parent = nullptr;
    String name_space;
    String full_name;
    HashTable<String,DefInfo> table;
    Array<NameSpace*> nodes;
};

struct FileContext;

using SymLookup = Array<Symbol>;

struct SymbolTable
{
    RegTable global;
    SymLookup sym_lookup;

    // offset is the block slot until full resolution
    // after label resolution this holds the address of the label
    // I.e the address of the block
    LabelLookup label_lookup;

    ArenaAllocator *string_allocator{};
    ArenaAllocator *namespace_allocator{};
    
    FileContext* ctx{};
};

void destroy_scope(SymbolTable &sym_table);

struct [[nodiscard]] SymbolScopeGuard
{
    explicit SymbolScopeGuard(SymbolTable& table) : table(table) {}
    ~SymbolScopeGuard()
    {
        destroy_scope(this->table);
    }

    SymbolScopeGuard(const SymbolScopeGuard& other) = delete;
    SymbolScopeGuard(SymbolScopeGuard&& other) = delete;
    SymbolScopeGuard& operator=(const SymbolScopeGuard& other) = delete;
    SymbolScopeGuard& operator=(SymbolScopeGuard&& other) = delete;

    SymbolTable& table;
};

std::pair<u32,u32> calc_arr_allocation(Interloper& itl, const Type* type);
Symbol* get_sym(SymbolTable &sym_table,const String &sym);
Symbol* get_sym_internal(SymbolTable &sym_table,const String &sym, NameSpace* name_space);
Symbol& sym_from_slot(SymbolTable &table, SymSlot slot);

void default_construct_array(Interloper& itl, Function& func,ArrayType* type, AddrSlot addr_slot);