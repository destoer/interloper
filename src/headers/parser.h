#pragma once
#include <destoer/destoer.h>
#include <token.h>
#include <type.h>
#include <sym.h>

enum class ast_type
{
    assign,
    arith_bin,
    arith_unary,
    shift,
    comparison,
    boolean_logic,
    symbol,
    builtin_access,
    user_type_info,
    type_operator,
    cast,
    cast_ref,
    initializer_list,
    designated_initializer_list,
    struct_initializer,
    sizeof_t,
    no_init,
    ignore,
    value,
    float_t,
    null_t,
    deref,
    addrof,
    string,
    block,
    type,
    type_alias,
    struct_t,
    enum_t,
    enum_member,
    decl,
    global_decl,
    auto_decl,
    tuple_assign,
    function_call,
    struct_access,
    index,
    slice,
    for_iter,
    for_range,
    switch_t,
    if_t,
    while_t,
    const_assert,
    function,
    ret,
    defer,
    generic_var
};

struct AstNode
{
    ast_type type{};
    u32 idx{};

    Type* expr_type = nullptr;

    // Resulting value of this node is known.
    // Stored here to keep consistency with const expressions.
    KnownValue known_value;
};

inline bool known_gpr_node(const AstNode* node)
{
    return node->known_value.type == known_value_type::gpr_t;
}

inline bool known_fpr_node(const AstNode* node)
{
    return node->known_value.type == known_value_type::fpr_t;
}


inline bool known_gpr_expr(const AstNode* v1, const AstNode* v2)
{
    return known_gpr_node(v1) && known_gpr_node(v2);
}

inline bool known_fpr_expr(const AstNode* v1, const AstNode* v2)
{
    return known_fpr_node(v1) && known_fpr_node(v2);
}


using TYPE_CHECK_EXPR_FPTR = TypeResult (*)(Interloper& itl, AstNode* node);
using TYPE_CHECK_STMT_FPTR = Option<itl_error> (*)(Interloper& itl, Function& func, AstNode* node);

using COMPILE_EXPR_FPTR = void (*)(Interloper& itl, Function& func, AstNode* node, RegSlot dst_slot);
using COMPILE_STMT_FPTR = void (*)(Interloper& itl, Function& func, AstNode* node);

struct AstInfo
{
    const char* name = nullptr;
    TYPE_CHECK_EXPR_FPTR type_check_expr = nullptr;
    TYPE_CHECK_STMT_FPTR type_check_stmt = nullptr; 
    COMPILE_EXPR_FPTR compile_expr = nullptr;
    COMPILE_STMT_FPTR compile_stmt = nullptr;
};

extern const std::array<AstInfo> AST_INFO;


// Subtype expr bin oper
template<typename T>
struct ExprBinOperNode
{
    AstNode node;
    T oper;
    AstNode* left = nullptr;
    AstNode* right = nullptr;
};

using ArithBinNode = ExprBinOperNode<arith_bin_type>;
using ShiftNode = ExprBinOperNode<shift_type>;
using CmpNode = ExprBinOperNode<comparison_op>;
using BooleanLogicNode = ExprBinOperNode<boolean_logic_op>;

struct ArithUnaryNode
{
    AstNode node;
    arith_unary_op oper{};
    AstNode* expr = nullptr;
};

// Subtype bin node
template<ast_type type>
struct ExprBinNode
{
    AstNode node;
    AstNode* left = nullptr;
    AstNode* right = nullptr;
};

using AssignNode = ExprBinNode<ast_type::assign>;


struct BuiltinAccessNode
{
    AstNode node;

    builtin_type type = builtin_type::void_t;
    String field;
};

template<ast_type type>
struct UnaryNode
{
    AstNode node;

    AstNode* expr = nullptr;
};

using SizeOfNode = UnaryNode<ast_type::sizeof_t>;
using ConstAssertNode = UnaryNode<ast_type::const_assert>;
using DerefNode = UnaryNode<ast_type::deref>;
using AddrOfNode = UnaryNode<ast_type::addrof>;
using CastRefNode = UnaryNode<ast_type::cast_ref>;

enum class compound_type
{
    nullable_ptr,
    ptr,
    arr_deduce_size,
    arr_var_size,
    arr_fixed_size,
};

static constexpr std::array<const char*> COMPOUND_TYPE_NAMES =
{
    "nullable ptr",
    "ptr",
    "array deduce size",
    "array variable size",
    "array fixed size",
};

struct CompoundType
{ 
    compound_type type = compound_type::ptr;
    // ^ on arr_fixed_sized
    AstNode* array_size = nullptr;
};

CompoundType make_compound_type(compound_type type)
{
    return CompoundType {.type=type,.array_size=nullptr};
}

CompoundType make_compound_type_fixed(AstNode* expr)
{
    return CompoundType {.type=compound_type::arr_fixed_size,.array_size=expr};
}


enum class type_node_kind
{
    builtin,
    func_pointer,
    user,
    generic,
};

// Current type level is constant
static constexpr u32 TYPE_CONST_FLAG = (1 << 0);
// Constant for every part of the type converted to TYPE_CONST_FLAG
static constexpr u32 TYPE_CONSTANT_FLAG = (1 << 1);
// Type must be bound from result
static constexpr u32 TYPE_USE_RESULT_FLAG = (1 << 2);
// Force declare first in type decl
static constexpr u32 FORCED_FIRST_FLAG = (1 << 3);
// Passed internally as a const reference without explicitly taking a pointer.
static constexpr u32 TYPE_CONST_STRUCT_ARG_FLAG = (1 << 4);

struct TypeNode
{
    AstNode node;
    String name;

    u32 flags = 0;
    builtin_type builtin = builtin_type::void_t;
    type_node_kind kind = type_node_kind::builtin;
    
    FuncNode* func_type = nullptr;
    NameSpace* name_space = nullptr;

    Array<AstNode*> generic_args;
    Array<CompoundType> compound;
};

enum class cast_oper
{
    move,
    sign_extend,
    clip,
    compare,
    to_float,
    from_float,
    recast_array,
};

struct CastNode
{
    AstNode node;
    TypeNode* type = nullptr;
    AstNode* expr = nullptr;
    cast_oper oper = cast_oper::move;
};

struct SymRegSlot
{
    SymSlot sym = {INVALID_HANDLE};
    RegSlot reg = spec_reg::null;
};


// TODO: We may want to cache teh reg slot here?
union NamedSymbol 
{
    // Before type checking
    String name = "";
    SymRegSlot slot;
};


enum class sym_node_type
{
    name,
    sym_slot,
    func_ptr
};

struct UserTypeInfoNode
{
    AstNode node;

    NameSpace* name_space = nullptr;
    String type_name;
    String member_name;
};

struct SymbolNode
{
    AstNode node;
    NameSpace* name_space = nullptr;

    sym_node_type type = sym_node_type::name;
    union
    {
        String name;
        SymRegSlot slot;
        Function* func{};
    };
};

enum class type_operator
{
    sizeof_type_t,
    sizeof_data_t,
};

static const std::array<const char*> TYPE_OPER_NAMES =
{
    "sizeof_type",
    "sizeof_data"
};

struct TypeOperatorNode
{
    AstNode node;
    type_operator oper = type_operator::sizeof_type_t;
    TypeNode* type = nullptr;
};

struct InitializerListNode
{
    AstNode node;
    Array<AstNode*> list;
};

struct DesignatedInitializer
{
    AstNode* expr = nullptr;
    String name;
    u32 member = 0;
};

struct DesignatedListNode
{   
    AstNode node;
    Array<DesignatedInitializer> initializer;
};

struct StructInitializerNode
{
    AstNode node;

    NameSpace* name_space = nullptr;
    TypeLookupInfo type_info;

    // Initializer list or designated initializer
    AstNode* initializer = nullptr;
    b32 is_return = false;
};

struct ValueNode
{
    AstNode node;
    u64 value = 0;
    builtin_type type = builtin_type::void_t;
};

struct FloatNode
{
    AstNode node;
    f64 value = 0.0;
};

struct GenericVarNode
{
    AstNode node;
    String name;
};

struct StringNode
{
    AstNode node;
    String string;
};


struct DeferNode;

struct DeferNode
{
    AstNode node;
    AstNode* stmt = nullptr;
    DeferNode* prev = nullptr;
};

struct AstBlock
{
    DeferNode* defer_start = nullptr;
    Array<AstNode*> statement;
    DeferNode* defer_end = nullptr;
};

struct BlockNode
{
    AstNode node;
    AstBlock block;
};

struct AliasNode 
{
    AstNode node;

    String name;
    String filename;

    TypeNode* type = nullptr;
};


struct AutoDeclNode
{
    AstNode node;

    AstNode* expr = nullptr;

    NamedSymbol sym;
};

struct DeclNode
{
    AstNode node;

    TypeNode* type = nullptr;
    AstNode* expr = nullptr;

    u32 flags = 0;

    NamedSymbol sym;
};

struct GlobalDeclNode
{
    AstNode node;

    DeclNode *decl = nullptr;
    String filename;
    NameSpace* name_space{};
};

struct StructNode
{
    AstNode node;

    String name;
    String filename;
    Array<DeclNode*> members;

    Array<Generic> generic;
    u32 attr_flags = 0;
};

enum class member_access_type
{
    // Tagged as name
    struct_t, // <-- initial struct tag
    enum_t,
    array_t,
    // Tagged as expr
    slice_t,
    index_t
};

struct AccessMember
{    
    // What struct member does this access?
    u32 member = 0;
    
    // What type is this member access?
    Type* expr_type = nullptr;

    member_access_type type = member_access_type::struct_t;
    
    // Just tag it with this non null.
    union
    {
        AstNode* expr;
        String name = {};
    };
};

static constexpr u32 STRUCT_TAKE_ADDR_FLAG = (1 << 0);
static constexpr u32 FIXED_ARRAY_ACCESS_DATA_FLAG = (1 << 1);

struct StructAccessNode
{
    AstNode node;
    AstNode* expr{};
    u32 flags = 0;
    Array<AccessMember> members;
};

struct EnumMemberDecl
{
    String name;
    AstNode* initializer = nullptr;
};

struct EnumNode
{
    AstNode node;

    String name;
    String filename;
    Array<EnumMemberDecl> member;

    TypeNode* type = nullptr; 
    u32 attr_flags = 0;
};

struct EnumMemberNode
{
    AstNode node;

    NameSpace* name_space = nullptr;
    String name;
    String member;
};

enum class func_call_type
{
    intrinsic,
    call,
};

struct FuncCallNode
{
    AstNode node;

    AstNode* expr = nullptr;
    func_call_type type = func_call_type::call;

    union
    {
        FuncCall call = {};
        size_t intrinsic_idx;
    };

    Array<AstNode*> generic_args;
    Array<AstNode*> args;
};

struct TupleAssignSymbol
{
    AstNode* expr = nullptr;
    SymSlot new_decl = {INVALID_HANDLE};
};


struct TupleAssignNode
{
    AstNode node;

    Array<TupleAssignSymbol> symbols;
    FuncCallNode* func_call = nullptr;
    b32 auto_decl = false;
};

enum class index_type
{
    array,
    pointer
};

struct IndexNode 
{
    AstNode node;
    
    String name;
    SymSlot sym_slot{};

    index_type type = index_type::array;
    
    Array<AstNode*> indexes;
};

struct SliceNode
{
    AstNode node;

    NamedSymbol sym;
    AstNode* lower = nullptr;
    AstNode* upper = nullptr;
};


struct ForIterNode
{
    AstNode node;

    AstNode* initializer = nullptr;
    AstNode* cond = nullptr;
    AstNode* post = nullptr;

    AstBlock block;
};

// this should have the same order as comparison_op
enum class range_cmp_op
{
    lt,
    le,
    gt,
    ge
};

static constexpr u32 RANGE_FOR_TAKE_POINTER = (1 << 0);
static constexpr u32 RANGE_FOR_INC = (1 << 1);
static constexpr u32 RANGE_FOR_ARRAY = (1 << 2);
static constexpr u32 RANGE_FOR_ARRAY_IDX = (1 << 3);

struct ForRangeNode
{
    AstNode node;

    AstNode* cond = nullptr;
    AstBlock block;

    // encode
    // [@v, i]
    NamedSymbol sym_one;
    NamedSymbol sym_two;
    
    // Initialized properly by type checker.
    range_cmp_op cmp_op = range_cmp_op::lt;
    u32 flags = 0;
};


struct Case
{
    // final value
    u64 value = 0;

    // what label does this statement have
    LabelSlot label = {INVALID_HANDLE};

    // end block of the case
    BlockSlot end_block = {INVALID_HANDLE};

    // Allowed to be blank for a default
    AstNode* statement = nullptr;

    // Cannot get a fixed address on this. So we have to shove it on the heap
    AstBlock* block = nullptr;
};


struct SwitchNode
{
    AstNode node;
    u64 gap = 0;

    AstNode* expr = nullptr;
    Array<Case> statements;
    Option<Case> default_statement = option::none;
};

enum class if_stmt_type
{
    bool_t,
    array_t,
    not_zero_t,
};

struct IfStmt
{
    AstNode* expr = nullptr;
    // Requires a pointer so the cleanup array can pin it
    AstBlock* block = nullptr;
    if_stmt_type type = if_stmt_type::bool_t;
};

struct IfNode
{
    AstNode node;

    IfStmt if_stmt;
    Array<IfStmt> else_if_stmt;
    AstBlock else_stmt;
    // total number of stmts
    u32 count = 0;

    bool else_clause = false;
};

enum class while_cond_type
{
    bool_t,
    not_zero_t
};

struct WhileNode
{
    AstNode node;
    while_cond_type cond_type = while_cond_type::bool_t;
    AstNode* expr = nullptr;
    AstBlock block;
};

struct FuncReturnVar
{
    String name;
    TypeNode* type = nullptr;
};

struct FuncNode
{
    AstNode node;

    String name;
    String filename;

    Array<FuncReturnVar> return_type;
    AstBlock block;
    Array<DeclNode*> args;
    GenericOverload generic;
    const FuncCallNode* generic_call = nullptr;
    String generic_call_filename;

    b32 va_args = false;
    String args_name;
    ParsedAttr attr;
};

struct RetNode
{
    AstNode node;
    DeferNode* defer_end = nullptr;
    Array<AstNode*> expr;
};

enum class [[nodiscard]] parse_error
{
    invalid_consume,
    invalid_lbp,
    unexpected_token,
    invalid_terminator,
    malformed_stmt,
    missing_expr,
    itl_error,
    lexer_error,
};

using ParserResult = Result<AstNode*,parse_error>;


using AstPointers = Array<void**>;

struct ParserAllocator
{
    // Destroy with ast
    ArenaAllocator ast_allocator;
    ArenaAllocator string_allocator;
    AstPointers ast_arrays;

    // Longer lived string allocator that lasts until compilation end
    ArenaAllocator* global_string_allocator = nullptr;
    ArenaAllocator* namespace_allocator = nullptr;
};


enum class parser_mode
{
    scan_top_level,
    parse,
};


struct Parser
{
    ParserAllocator* alloc;
    ParserContext ctx;

    parser_mode mode;

    // itl.func_table.table
    FunctionTable* func_table;

    Array<ParserContext> saved_ctx;
};

struct ParserContextScopeGuard
{
    explicit ParserContextScopeGuard(Parser& parser) : parser(parser)
    {
        push_var(parser.saved_ctx,parser.ctx);
    }

    ~ParserContextScopeGuard() 
    {
        parser.ctx = pop(parser.saved_ctx);
    }

    ParserContextScopeGuard(const ParserContextScopeGuard& other) = default;
    ParserContextScopeGuard(ParserContextScopeGuard&& other) = default;
    ParserContextScopeGuard& operator=(const ParserContextScopeGuard& other) = default;
    ParserContextScopeGuard& operator=(ParserContextScopeGuard&& other) = default;


    Parser& parser;
};

const u32 EXPR_TERMINATED_FLAG_BIT = 0;
const u32 EXPR_HIT_TERMINATOR_FLAG_BIT = 1;
const u32 EXPR_TERMINATED_FLAG = (1 << EXPR_TERMINATED_FLAG_BIT);
// expression may terminate without hitting the terminator due to other flags
const u32 EXPR_HIT_TERMINATOR = (1 << EXPR_HIT_TERMINATOR_FLAG_BIT); 
const u32 EXPR_MUST_TERMINATE_FLAG = (1 << 2);
const u32 EXPR_TERM_LIST_FLAG = (1 << 3);
const u32 EXPR_TERM_ENUM_INIT = (1 << 4);


// Current state of the expression parser
struct ExprCtx
{
    // what kind of expression are we in?
    // NOTE: this is only used for error messaging
    String expression_name = "";

    u32 expr_flags = 0;

    Token term_tok;

    // make pratt parser terminate as soon as it sees
    // this token
    token_type term = token_type::error; 
};

void add_ast_pointer(Parser& parser, void* pointer);

template<typename T>
T* alloc_node(Parser& parser,ast_type type, const Token& token)
{
    auto* node = reinterpret_cast<AstNode*>(allocate(parser.alloc->ast_allocator,sizeof(T)));

    // default init the actual type
    auto* ret_node = reinterpret_cast<T*>(node);
    *ret_node = {};

    node->type = type;
    node->idx = token.idx;

    return ret_node;
}

template<ast_type type, typename T>
ParserResult ast_expr_oper_bin(Parser& parser, T oper, ParserResult left_res, ParserResult right_res, const Token& token)
{
    if(!left_res)
    {
        return left_res;
    }

    if(!right_res)
    {
        return right_res;
    }

    ExprBinOperNode<T>* arith_node  = alloc_node<ExprBinOperNode<T>>(parser,type,token);

    arith_node->oper = oper;
    arith_node->left = *left_res;
    arith_node->right = *right_res;

    return reinterpret_cast<AstNode*>(arith_node);
}


ParserResult ast_bin_arith(Parser& parser, arith_bin_type oper, ParserResult left_res, ParserResult right_res, const Token& token)
{
    return ast_expr_oper_bin<ast_type::arith_bin>(parser,oper,left_res,right_res,token);
}

ParserResult ast_shift(Parser& parser, shift_type oper, ParserResult left_res, ParserResult right_res, const Token& token)
{
    return ast_expr_oper_bin<ast_type::shift>(parser,oper,left_res,right_res,token);
}

ParserResult ast_comparison(Parser& parser, comparison_op oper, ParserResult left_res, ParserResult right_res, const Token& token)
{
    return ast_expr_oper_bin<ast_type::comparison>(parser,oper,left_res,right_res,token);
}

ParserResult ast_logic(Parser& parser, boolean_logic_op oper, ParserResult left_res, ParserResult right_res, const Token& token)
{
    return ast_expr_oper_bin<ast_type::boolean_logic>(parser,oper,left_res,right_res,token);
}


ParserResult ast_unary_arith(Parser& parser, arith_unary_op oper, ParserResult expr_res, const Token& token)
{
    if(!expr_res)
    {
        return expr_res;
    }

    ArithUnaryNode* arith_node  = alloc_node<ArithUnaryNode>(parser,ast_type::arith_unary,token);

    arith_node->oper = oper;
    arith_node->expr = *expr_res;

    return reinterpret_cast<AstNode*>(arith_node);
}

template<ast_type type>
ParserResult ast_expr_bin(Parser& parser, ParserResult left_res, ParserResult right_res, const Token& token)
{
    if(!left_res)
    {
        return left_res;
    }

    if(!right_res)
    {
        return right_res;
    }

    ExprBinNode<type>* bin_node  = alloc_node<ExprBinNode<type>>(parser,type,token);
    bin_node->left = *left_res;
    bin_node->right = *right_res;

    return reinterpret_cast<AstNode*>(bin_node);    
}


ParserResult ast_equal(Parser& parser, ParserResult left_res, ParserResult right_res, const Token& token)
{
    return ast_expr_bin<ast_type::assign>(parser,left_res,right_res,token);
}


AstNode* ast_generic_var(Parser& parser, const String& name, const Token &token)
{
    GenericVarNode* var_node  = alloc_node<GenericVarNode>(parser,ast_type::generic_var,token);
    var_node->name = name;

    return reinterpret_cast<AstNode*>(var_node);        
}

AstNode* ast_symbol(Parser& parser, NameSpace* name_space, const String& name, const Token &token)
{
    SymbolNode* sym_node  = alloc_node<SymbolNode>(parser,ast_type::symbol,token);
    sym_node->name = name;
    sym_node->name_space = name_space;

    return reinterpret_cast<AstNode*>(sym_node);        
}


EnumMemberNode* ast_enum_member(Parser& parser, NameSpace* name_space, const String& enum_name, const String& member_name, const Token& token)
{
    EnumMemberNode* member_node  = alloc_node<EnumMemberNode>(parser,ast_type::enum_member,token);
    member_node->name = enum_name;
    member_node->member = member_name;
    member_node->name_space = name_space;

    return member_node;
}

AstNode *ast_builtin_access(Parser& parser, builtin_type type, const String& field,const Token& token)
{
    BuiltinAccessNode* builtin_access = alloc_node<BuiltinAccessNode>(parser,ast_type::builtin_access,token);

    builtin_access->type = type;
    builtin_access->field = field;

    return reinterpret_cast<AstNode*>(builtin_access);
}

AstNode* ast_user_type_info_access(Parser& parser,NameSpace* name_space,const String& type_name, const String& member_name, const Token& token)
{
    UserTypeInfoNode* type_info = alloc_node<UserTypeInfoNode>(parser,ast_type::user_type_info,token);

    type_info->name_space = name_space;
    type_info->type_name = type_name;
    type_info->member_name = member_name;

    return reinterpret_cast<AstNode*>(type_info);    
}

AstNode* ast_type_operator(Parser& parser, TypeNode* type,type_operator kind, const Token& token)
{
    TypeOperatorNode* type_operator = alloc_node<TypeOperatorNode>(parser,ast_type::type_operator,token);
    type_operator->type = type;
    type_operator->oper = kind;

    return reinterpret_cast<AstNode*>(type_operator);    
}

AstNode* ast_cast(Parser& parser, TypeNode* type, AstNode* expr, const Token& token)
{
    CastNode* cast = alloc_node<CastNode>(parser,ast_type::cast,token);
    cast->type = type;
    cast->expr = expr;

    return reinterpret_cast<AstNode*>(cast);
}

InitializerListNode* ast_initializer_list(Parser& parser, const Token& token)
{
    InitializerListNode* list = alloc_node<InitializerListNode>(parser,ast_type::initializer_list,token);
    add_ast_pointer(parser,&list->list.data);

    return list;
}

DesignatedListNode* ast_designated_initializer_list(Parser& parser, const Token& token)
{
    DesignatedListNode* list = alloc_node<DesignatedListNode>(parser,ast_type::designated_initializer_list,token);
    add_ast_pointer(parser,&list->initializer.data);

    return list;
}

AstNode* ast_struct_initializer(Parser& parser, const TypeLookupInfo& type_info, AstNode* initializer, const Token& token)
{
    StructInitializerNode* struct_initializer_node = alloc_node<StructInitializerNode>(parser,ast_type::struct_initializer,token);

    struct_initializer_node->type_info = type_info;
    struct_initializer_node->initializer = initializer;
    add_ast_pointer(parser,&struct_initializer_node->type_info.generic_args.data);

    return reinterpret_cast<AstNode*>(struct_initializer_node);
}

template<ast_type type>
AstNode* ast_unary(Parser& parser, AstNode* expr, const Token& token)
{
    UnaryNode<type>* unary = alloc_node<UnaryNode<type>>(parser,type,token);
    unary->expr = expr;

    return reinterpret_cast<AstNode*>(unary);
}


template<ast_type type>
ParserResult ast_unary(Parser& parser,ParserResult expr_res, const Token& token)
{
    if(!expr_res)
    {
        return expr_res;
    }

    return ast_unary<type>(parser,*expr_res,token);
}

ParserResult ast_sizeof(Parser& parser,ParserResult expr, const Token& token)
{
    return ast_unary<ast_type::sizeof_t>(parser,expr,token);
}

AstNode* ast_defer(Parser& parser,AstNode *stmt, const Token& token)
{
    DeferNode* defer = alloc_node<DeferNode>(parser,ast_type::defer,token);

    defer->stmt = stmt;

    return reinterpret_cast<AstNode*>(defer);
}


ParserResult ast_deref(Parser& parser, ParserResult expr, const Token& token)
{
    return ast_unary<ast_type::deref>(parser,expr,token);
}

ParserResult ast_addrof(Parser& parser, ParserResult expr, const Token& token)
{
    return ast_unary<ast_type::addrof>(parser,expr,token);
}


ParserResult ast_const_assert(Parser& parser,ParserResult expr, const Token& token)
{
    return ast_unary<ast_type::const_assert>(parser,expr,token);
}

ParserResult ast_cast_ref(Parser& parser,ParserResult expr, const Token& token)
{
    return ast_unary<ast_type::cast_ref>(parser,expr,token);
}

AstNode* ast_plain(Parser& parser, ast_type type, const Token& token)
{
    return alloc_node<AstNode>(parser,type,token);
}

AstNode* ast_value(Parser& parser, builtin_type type,  u64 value, const Token& token)
{
    ValueNode* value_node = alloc_node<ValueNode>(parser,ast_type::value,token);
    value_node->type = type;
    value_node->value = value;

    return reinterpret_cast<AstNode*>(value_node);
}

AstNode *ast_float(Parser& parser, f64 value, const Token& token)
{
    FloatNode* float_node = alloc_node<FloatNode>(parser,ast_type::float_t,token);
    float_node->value = value;

    return reinterpret_cast<AstNode*>(float_node);  
}

AstNode *ast_string(Parser& parser,const String &string, const Token& token)
{
    StringNode* string_node = alloc_node<StringNode>(parser,ast_type::string,token);
    string_node->string = string;

    return reinterpret_cast<AstNode*>(string_node);    
}

TypeNode* ast_type_decl(Parser& parser, NameSpace* name_space, const String& name, const Token& token)
{
    TypeNode* type_node = alloc_node<TypeNode>(parser,ast_type::type,token);

    type_node->name = name;
    type_node->name_space = name_space;

    add_ast_pointer(parser,&type_node->compound.data);
    add_ast_pointer(parser,&type_node->generic_args.data);

    return type_node;   
}


AliasNode *ast_alias(Parser& parser,TypeNode* type,const String &literal, const String& filename, const Token& token)
{
    AliasNode* alias_node = alloc_node<AliasNode>(parser,ast_type::type_alias,token);

    alias_node->filename = filename;
    alias_node->name = literal;
    alias_node->type = type;

    return alias_node;
}

StructNode *ast_struct(Parser& parser,const String &name, const String& filename, const Token& token)
{
    StructNode* struct_node = alloc_node<StructNode>(parser,ast_type::struct_t,token);

    add_ast_pointer(parser,&struct_node->members.data);
    add_ast_pointer(parser,&struct_node->generic.data);

    struct_node->name = name;
    struct_node->filename = filename;


    return struct_node;
}  

GlobalDeclNode *ast_global_decl(Parser& parser,DeclNode* decl_node, const String& filename,NameSpace* name_space, const Token& token)
{
    GlobalDeclNode* global_node = alloc_node<GlobalDeclNode>(parser,ast_type::global_decl,token);

    global_node->filename = filename;
    global_node->name_space = name_space;
    global_node->decl = decl_node;

    return global_node;
}

DeclNode* ast_decl(Parser& parser, const String& name,TypeNode* type, b32 is_const, const Token& token)
{
    DeclNode* decl_node = alloc_node<DeclNode>(parser,ast_type::decl,token);

    decl_node->sym.name = name;
    decl_node->type = type;
    decl_node->flags = is_const? TYPE_CONST_FLAG : 0;

    return decl_node;        
}


AstNode* ast_auto_decl(Parser& parser, const String& name, AstNode* expr, const Token& token)
{
    AutoDeclNode* decl_node = alloc_node<AutoDeclNode>(parser,ast_type::auto_decl,token);

    decl_node->sym.name = name;
    decl_node->expr = expr;

    return reinterpret_cast<AstNode*>(decl_node);        
}

EnumNode* ast_enum(Parser& parser, const String& name,const String& filename,const Token& token)
{
    EnumNode* enum_node = alloc_node<EnumNode>(parser,ast_type::enum_t,token);

    enum_node->name = name;
    enum_node->filename = filename;
    
    add_ast_pointer(parser,&enum_node->member.data);

    return enum_node;   
}


AstNode* ast_tuple_assign(Parser& parser, const Token& token)
{
    TupleAssignNode* tuple_node = alloc_node<TupleAssignNode>(parser,ast_type::tuple_assign,token);

    tuple_node->auto_decl = false;
    add_ast_pointer(parser,&tuple_node->symbols.data);

    return reinterpret_cast<AstNode*>(tuple_node);
}

AstNode* ast_call(Parser& parser, AstNode* expr, const Token& token)
{
    FuncCallNode* func_call = alloc_node<FuncCallNode>(parser,ast_type::function_call,token);

    add_ast_pointer(parser,&func_call->args.data);

    // NOTE: this can encompass just a plain name for a function
    // or it could be for a symbol as part of a function pointer!
    func_call->expr = expr;

    return reinterpret_cast<AstNode*>(func_call);
}

StructAccessNode* ast_struct_access(Parser& parser, AstNode* expr, const Token& token)
{
    StructAccessNode* struct_access = alloc_node<StructAccessNode>(parser,ast_type::struct_access,token);

    add_ast_pointer(parser,&struct_access->members.data);
    // Base access on the struct
    struct_access->expr = expr;

    return struct_access;
}

AstNode* ast_index(Parser& parser,const String &name, const Token& token)
{
    IndexNode* index_node = alloc_node<IndexNode>(parser,ast_type::index,token);
    index_node->name = name;

    add_ast_pointer(parser,&index_node->indexes.data);

    return reinterpret_cast<AstNode*>(index_node);
}


AstNode* ast_slice(Parser& parser,const String &name, const Token& token)
{
    SliceNode* slice_node = alloc_node<SliceNode>(parser,ast_type::slice,token);
    slice_node->sym.name = name;

    return reinterpret_cast<AstNode*>(slice_node);
}

ForIterNode* ast_for_iter(Parser& parser, const Token& token)
{
    ForIterNode* for_iter = alloc_node<ForIterNode>(parser,ast_type::for_iter,token);

    return for_iter;
}

ForRangeNode* ast_for_range(Parser& parser, const Token& token)
{
    ForRangeNode* for_range = alloc_node<ForRangeNode>(parser,ast_type::for_range,token);

    return for_range;
}

SwitchNode* ast_switch(Parser& parser, AstNode* expr, const Token& token)
{
    SwitchNode* switch_node = alloc_node<SwitchNode>(parser,ast_type::switch_t,token);
    switch_node->expr = expr;

    add_ast_pointer(parser,&switch_node->statements.data);

    return switch_node;
}

IfNode* ast_if(Parser& parser, const Token& token)
{
    IfNode* if_node = alloc_node<IfNode>(parser,ast_type::if_t,token);

    add_ast_pointer(parser,&if_node->else_if_stmt.data);
    return if_node;
}

WhileNode* ast_while(Parser& parser,AstNode* expr,const Token& token)
{
    WhileNode* while_node = alloc_node<WhileNode>(parser,ast_type::while_t,token);
    while_node->expr = expr;

    return while_node;   
}

FuncNode* *ast_func(Parser& parser,const String &name, const String& filename, const Token& token)
{
    FuncNode* func_node = alloc_node<FuncNode>(parser,ast_type::function,token);

    add_ast_pointer(parser,&func_node->args.data);
    add_ast_pointer(parser,&func_node->return_type.data);
    add_ast_pointer(parser,&func_node->generic.data);

    func_node->name = name;
    func_node->filename = filename;
    return func_node;
}

RetNode* ast_ret(Parser& parser, const Token& token)
{
    RetNode* ret = alloc_node<RetNode>(parser,ast_type::ret,token);
    add_ast_pointer(parser,&ret->expr.data);

    return ret;
}

BlockNode* ast_block(Parser& parser, const Token& token)
{
    return alloc_node<BlockNode>(parser,ast_type::block,token);
}

// scan file for row and column info
std::pair<u32,u32> get_line_info(const String& filename, u32 idx);


inline parse_error parser_verror(Parser &parser,parse_error error ,const Token &token,const char *fmt, va_list args)
{
    parser.ctx.error_count += 1;

    // further reporting becomes pointless past a single parser error
    if(parser.ctx.error_count > 1)
    {
        return error;
    }

    vprintf(fmt,args);
    putchar('\n');

    const auto [line,col] = get_line_info(parser.ctx.cur_file,token.idx);
    printf("At: %s line %d col %d\n\n",parser.ctx.cur_file.buf,line,col);

    parser.ctx.line = line;
    parser.ctx.col = col;
    parser.ctx.idx = token.idx;
    return error;
}

inline parse_error parser_error(Parser &parser,parse_error error ,const Token &token,const char *fmt, ...)
{
    va_list args; 
    va_start(args, fmt);
    const auto err = parser_verror(parser,error,token,fmt,args);
    va_end(args);
    
    return err;
}

void print_depth(int depth);
bool match(Parser &parser,token_type type, u32 offset = 0);
Option<parse_error> consume(Parser &parser,token_type type);
Token peek(Parser &parser,u32 v);
void prev_token(Parser &parser);
ParserResult func_call(Parser& parser,AstNode *expr, const Token& t);
ParserResult arr_access(Parser& parser, const Token& t);
ParserResult struct_access(Parser& parser, AstNode* expr_node,const Token& t);
ParserResult array_index(Parser& parser,const Token& t);
ParserResult var(Parser& parser, NameSpace* name_space, const Token& sym_tok, b32 allow_call = false);
void print(Interloper& itl, const AstNode *root);