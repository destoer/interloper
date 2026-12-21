#pragma once
#include <destoer/destoer.h>

enum class token_type
{
    value,
    float_t,
    symbol, 
    char_t,
    string,

    true_t,
    false_t,
    null_t,

    semi_colon,
    colon,

    hash,
    dollar,

    left_c_brace,
    right_c_brace,

    left_paren,
    right_paren,

    comma,
    va_args,

    equal,
    plus_eq,
    minus_eq,
    times_eq,
    divide_eq,

    bitwise_or_eq,
    bitwise_and_eq,

    decl,

    const_assert,

    const_t,

    constant_t,
    global_t,

    namespace_t,

    u8,
    u16,
    u32,
    u64,

    s8,
    s16,
    s32,
    s64,

    c8_t,

    byte_t,

    bool_t,

    f64_t,

    cast,
    cast_ref,
    sizeof_t,
    sizeof_type_t,
    sizeof_data_t,
    type_alias,

    import,
    struct_t,
    enum_t,
    scope,

    func,
    extern_t,
    ret,
    defer,

    times,
    plus,
    minus,
    divide,
    mod,
    increment,
    decrement,

    sl_brace,
    sr_brace,

    dot,
    qmark,

    shift_l,
    shift_r,

    deref,

    operator_and,
    bitwise_or,
    bitwise_not,
    bitwise_xor,    

    logical_or,
    logical_and,
    logical_not,
    logical_eq,
    logical_ne,
    logical_lt,
    logical_gt,
    logical_le,
    logical_ge,


    for_t,
    in_t,
    while_t,

    if_t,
    else_t,
    switch_t,
    case_t,
    default_t,

    ignore,

    error,

    eof,

    // make getting enum size easy
    END 
};


struct TokInfo
{
    token_type type = token_type::eof;
    const char *name = nullptr;
    s32 lbp = -1;
    u32 size = 0;
};

static constexpr size_t TOKEN_SIZE = static_cast<size_t>(token_type::END)+1;

// NOLINTBEGIN(cppcoreguidelines-avoid-magic-numbers)
// NOLINTNEXTLINE
static constexpr TokInfo TOKEN_INFO[TOKEN_SIZE] = 
{
    {.type=token_type::value,.name="value",.lbp=0},
    {.type=token_type::float_t,.name="float",.lbp=0},
    {.type=token_type::symbol,.name="symbol",.lbp=0},
    {.type=token_type::char_t,.name="char",.lbp=0},
    {.type=token_type::string,.name="string",.lbp=0},

    {.type=token_type::true_t,.name="true",.lbp=0},
    {.type=token_type::false_t,.name="false",.lbp=0},
    {.type=token_type::null_t,.name="NULL",.lbp=0},

    {.type=token_type::semi_colon,.name=";",.lbp=-1},
    {.type=token_type::colon,.name=":",.lbp=-1,.size=1},

    {.type=token_type::hash,.name="#",.lbp=-1},
    {.type=token_type::dollar,.name="$",.lbp=0},

    {.type=token_type::left_c_brace,.name="{",.lbp=-1},
    {.type=token_type::right_c_brace,.name="}",.lbp=-1},

    {.type=token_type::left_paren,.name="(",.lbp=-1},
    {.type=token_type::right_paren,.name=")",.lbp=-1},

    {.type=token_type::comma,.name=",",.lbp=-1},
    {.type=token_type::va_args,.name="...",.lbp=-1},

    {.type=token_type::equal,.name="=",.lbp=2,.size=1},
    {.type=token_type::plus_eq,.name="+=",.lbp=2,.size=2},
    {.type=token_type::minus_eq,.name="-=",.lbp=2,.size=2},
    {.type=token_type::times_eq,.name="*=",.lbp=2,.size=2},
    {.type=token_type::divide_eq,.name="/=",.lbp=2,.size=2},

    {.type=token_type::bitwise_or_eq,.name="|=",.lbp=2,.size=2},
    {.type=token_type::bitwise_and_eq,.name="&=",.lbp=2,.size=2},

    {.type=token_type::decl,.name=":=",.lbp=-1,.size=2},

    {.type=token_type::const_assert,.name="const_assert",.lbp=-1},

    {.type=token_type::const_t,.name="const",.lbp=-1},

    {.type=token_type::constant_t,.name="constant",.lbp=-1},
    {.type=token_type::global_t,.name="global",.lbp=-1},

    {.type=token_type::namespace_t,.name="namespace",.lbp=-1},

    {.type=token_type::u8,.name="u8",.lbp=-1},
    {.type=token_type::u16,.name="u16",.lbp=-1},
    {.type=token_type::u32,.name="u32",.lbp=-1},
    {.type=token_type::u64,.name="u64",.lbp=-1},

    {.type=token_type::s8,.name="s8",.lbp=-1},
    {.type=token_type::s16,.name="s16",.lbp=-1},
    {.type=token_type::s32,.name="s32",.lbp=-1},
    {.type=token_type::s64,.name="s64",.lbp=-1},

    {.type=token_type::c8_t,.name="c8",.lbp=-1},

    {.type=token_type::byte_t,.name="byte",.lbp=-1},

    {.type=token_type::bool_t,.name="bool",.lbp=-1},

    {.type=token_type::f64_t,.name="f64",.lbp=-1},

    {.type=token_type::cast,.name="cast",.lbp=-1},
    {.type=token_type::cast,.name="cast_ref",.lbp=-1},
    {.type=token_type::sizeof_t,.name="sizeof",.lbp=-1},
    {.type=token_type::sizeof_type_t,.name="sizeof_type",.lbp=-1},
    {.type=token_type::sizeof_data_t,.name="sizeof_data",.lbp=-1},
    {.type=token_type::type_alias,.name="type_alias",.lbp=-1},

    {.type=token_type::import,.name="import",.lbp=-1},
    
    {.type=token_type::struct_t,.name="struct",.lbp=-1},
    {.type=token_type::enum_t,.name="enum",.lbp=-1},
    {.type=token_type::scope,.name="::",.lbp=-1,.size=2},


    {.type=token_type::func,.name="func",.lbp=-1},
    {.type=token_type::extern_t,.name="extern",.lbp=-1},
    {.type=token_type::ret,.name="return",.lbp=-1},
    {.type=token_type::defer,.name="defer",.lbp=-1},

    {.type=token_type::times,.name="*",.lbp=21,.size=1},
    {.type=token_type::plus,.name="+",.lbp=20,.size=1},
    {.type=token_type::minus,.name="-",.lbp=20,.size=1},
    {.type=token_type::divide,.name="/",.lbp=21,.size=1},
    {.type=token_type::mod,.name="%",.lbp=21,.size=1},
    {.type=token_type::increment,.name="++",.lbp=-1,.size=2},
    {.type=token_type::decrement,.name="--",.lbp=-1,.size=2},

    {.type=token_type::sl_brace,.name="[",.lbp=30},
    {.type=token_type::sr_brace,.name="]",.lbp=-1},

    {.type=token_type::dot,.name=".",.lbp=-1},
    {.type=token_type::qmark,.name="?",.lbp=-1},

    {.type=token_type::shift_l,.name="<<",.lbp=13,.size=2},
    {.type=token_type::shift_r,.name=">>",.lbp=13,.size=2},

    {.type=token_type::deref,.name="@",.lbp=30,.size=1},

    {.type=token_type::operator_and,.name="&",.lbp=10,.size=1},
    {.type=token_type::bitwise_or,.name="|",.lbp=9,.size=1},
    {.type=token_type::bitwise_not,.name="~",.lbp=-1}, // unary
    {.type=token_type::bitwise_xor,.name="^",.lbp=8,.size=1},

    {.type=token_type::logical_or,.name="||",.lbp=6,.size=2},
    {.type=token_type::logical_and,.name="&&",.lbp=5,.size=2},
    {.type=token_type::logical_not,.name="!",.lbp=7,.size=1},

    {.type=token_type::logical_eq,.name="==",.lbp=11,.size=2},
    {.type=token_type::logical_ne,.name="!=",.lbp=11,.size=2},

    {.type=token_type::logical_lt,.name="<",.lbp=12,.size=1},
    {.type=token_type::logical_gt,.name=">",.lbp=12,.size=1},
    {.type=token_type::logical_le,.name="<=",.lbp=12,.size=2},
    {.type=token_type::logical_ge,.name=">=",.lbp=12,.size=2},

    {.type=token_type::for_t,.name="for",.lbp=-1},
    {.type=token_type::in_t,.name="in",.lbp=-1},
    {.type=token_type::while_t,.name="while",.lbp=-1},

    {.type=token_type::if_t,.name="if",.lbp=-1},
    {.type=token_type::else_t,.name="else",.lbp=-1},
    {.type=token_type::switch_t,.name="switch",.lbp=-1},
    {.type=token_type::case_t,.name="case",.lbp=-1},
    {.type=token_type::default_t,.name="default",.lbp=-1},

    {.type=token_type::ignore,.name="_",.lbp=-1},

    {.type=token_type::error,.name="error",.lbp=-1},

    {.type=token_type::eof,.name="eof",.lbp=0},

    {.type=token_type::END,.name="end",.lbp=-1}
};
// NOLINTEND(cppcoreguidelines-avoid-magic-numbers)

inline const char *tok_name(token_type t)
{
    return TOKEN_INFO[static_cast<size_t>(t)].name;
}



struct Value
{
    friend bool operator == (const Value &t1, const Value &t2);
    friend bool operator != (const Value &t1, const Value &t2);   

    u64 v = 0;
    b32 sign = false;
};

inline Value make_value(u64 v, b32 sign)
{
    Value value;
    value.v = v;
    value.sign = sign;

    return value;
}



inline bool operator == (const Value &v1, const Value &v2)
{
    return v1.v == v2.v && v1.sign == v2.sign;
}


inline bool operator != (const Value &v1, const Value &v2)
{
    return !operator==(v1,v2);
}


struct Token
{

    Token() {}


    friend bool operator == (const Token &t1, const Token &t2);
    friend bool operator != (const Token &t1, const Token &t2);


    u32 idx = 0;
    token_type type = token_type::eof;


    union 
    {
        String literal;
        Value value;
        char character{};
        f64 fp;
    };
};


Token token_plain(token_type type, u32 idx = 0)
{
    Token token;

    token.type = type;
    token.idx = idx;
    token.literal = {};
    
    return token;
}

Token token_literal(token_type type,const String& literal, u32 idx = 0)
{
    Token token;

    token.type = type;
    token.idx = idx;
    token.literal = literal;
    
    return token;    
}

Token token_char(char c,u32 idx = 0)
{
    Token token;

    token.type = token_type::char_t;
    token.idx = idx;
    token.character = c;

    return token;
}

Token token_value(const Value& value, u32 idx = 0)
{
    Token token;

    token.type = token_type::value;
    token.idx = idx;
    token.value = value;

    return token;
}

Token token_float(f64 v, u32 idx = 0)
{
    Token token;

    token.type = token_type::float_t;
    token.idx = idx;
    token.fp = v;

    return token;
}

inline bool operator == (const Token &t1, const Token &t2)
{
    switch(t1.type)
    {
        case token_type::value:
        {
            return t1.type == t2.type && t1.value == t2.value;
        }

        case token_type::char_t:
        {
            return t1.type == t2.type && t1.character == t2.character;
        }

        default:
        {
            return t1.type == t2.type && t1.literal == t2.literal;
        }
    }
}


inline bool operator != (const Token &t1, const Token &t2)
{
    return !operator==(t1,t2);
}

inline void print_token(const Token& t)
{
    printf("type: '%s' (%d)\n",tok_name(t.type), static_cast<u32>(t.type));

    switch(t.type)
    {
        case token_type::char_t:
        {
            printf("char %c\n",t.character);
            break;
        }

        case token_type::value:
        {
            printf("value: %s%lu\n",t.value.sign? "-"  : "",t.value.v);
            break;
        }

        case token_type::float_t:
        {
            printf("float: %f\n",t.fp);
            break;
        }

        default:
        {
            if(t.literal.buf)
            {
                printf("literal: %s\n",t.literal.buf);
            }
            break;
        }
    }


    printf("loc: %d\n\n",t.idx);    
}

static constexpr u32 UNARY_PREC = 100;