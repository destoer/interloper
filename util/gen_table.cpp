#include <destoer/destoer.h>
using namespace destoer;

#include <lexer.h>
#include <token.h>

struct TableEntry
{
    const char* key = nullptr;
    const char* value = nullptr;
};

static const std::array KEYWORD = std::to_array<TableEntry>(
{

    {.key=tok_name(token_type::for_t),.value="token_type::for_t"},
    {.key=tok_name(token_type::in_t),.value="token_type::in_t"},
    {.key=tok_name(token_type::if_t),.value="token_type::if_t"},
    {.key=tok_name(token_type::else_t),.value="token_type::else_t"},
    {.key=tok_name(token_type::while_t),.value="token_type::while_t"},

    {.key=tok_name(token_type::const_assert),.value="token_type::const_assert"},
    {.key=tok_name(token_type::const_t),.value="token_type::const_t"},
    {.key=tok_name(token_type::constant_t),.value="token_type::constant_t"},
    {.key=tok_name(token_type::global_t),.value="token_type::global_t"},
    
    {.key=tok_name(token_type::namespace_t),.value="token_type::namespace_t"},

    {.key=tok_name(token_type::u8),.value="token_type::u8"},
    {.key=tok_name(token_type::u16),.value="token_type::u16"},
    {.key=tok_name(token_type::u32),.value="token_type::u32"},
    {.key=tok_name(token_type::u64),.value="token_type::u64"},

    {.key=tok_name(token_type::s8),.value="token_type::s8"},
    {.key=tok_name(token_type::s16),.value="token_type::s16"},
    {.key=tok_name(token_type::s32),.value="token_type::s32"},
    {.key=tok_name(token_type::s64),.value="token_type::s64"},

    {.key=tok_name(token_type::c8_t),.value="token_type::c8_t"},
    {.key=tok_name(token_type::byte_t),.value="token_type::byte_t"},
    {.key=tok_name(token_type::bool_t),.value="token_type::bool_t"},

    {.key=tok_name(token_type::f64_t),.value="token_type::f64_t"},

    {.key=tok_name(token_type::false_t),.value="token_type::false_t"},
    {.key=tok_name(token_type::true_t),.value="token_type::true_t"},
    {.key=tok_name(token_type::null_t),.value="token_type::null_t"},

    {.key=tok_name(token_type::import),.value="token_type::import"},
    {.key=tok_name(token_type::struct_t),.value="token_type::struct_t"},

    {.key=tok_name(token_type::cast),.value="token_type::cast"},
    {.key=tok_name(token_type::cast_ref),.value="token_type::cast_ref"},
    {.key=tok_name(token_type::sizeof_t),.value="token_type::sizeof_t"},
    {.key=tok_name(token_type::sizeof_type_t),.value="token_type::sizeof_type_t"},
    {.key=tok_name(token_type::sizeof_data_t),.value="token_type::sizeof_data_t"},
    {.key=tok_name(token_type::func),.value="token_type::func"},
    {.key=tok_name(token_type::ret),.value="token_type::ret"},
    {.key=tok_name(token_type::defer),.value="token_type::defer"},
    {.key=tok_name(token_type::switch_t),.value="token_type::switch_t"},
    {.key=tok_name(token_type::case_t),.value="token_type::case_t"},
    {.key=tok_name(token_type::default_t),.value="token_type::default_t"},
    {.key=tok_name(token_type::enum_t),.value="token_type::enum_t"},
    {.key=tok_name(token_type::type_alias),.value="token_type::type_alias"},
    {.key=tok_name(token_type::ignore),.value="token_type::ignore"},
});


struct Intrin
{
    const char* name = nullptr;
    const char* function = nullptr;
};

static const std::array INTRIN = std::to_array<TableEntry>( 
{
    {.key="intrin_syscall",.value="&intrin_syscall"},
});


void gen_table(std::span<const TableEntry> table,const char* name, const char* type, const char* error)
{
    const u32 table_size = bit_ceil(table.size()) * 4;

    static constexpr u32 SLOT_EMPTY = 0xffffffff;


    Array<u32> hash_table;
    resize(hash_table,table_size);


    for(u32 i = 0; i < table_size; i++)
    {
        hash_table[i] = SLOT_EMPTY;
    }

    u32 collision = 0;

    for(u32 i = 0; i < table.size(); i++)
    {
        u32 slot = hash_slot(table_size,table[i].key);

        if(hash_table[slot] == SLOT_EMPTY)
        {
            hash_table[slot] = i;
        }

        // slot has a collision find another for it
        else
        {
            collision++;

            while(hash_table[slot] != SLOT_EMPTY)
            {
                slot = (slot + 1) & (table_size - 1);
            }

            hash_table[slot] = i;
        }
    }

    printf("collisions: %d\n",collision);

    printf("static constexpr std::array %s = std::to_array<HashNode<String,%s>>( \n{\n",name,type);

    for(u32 i = 0; i < table_size; i++)
    {
        if(hash_table[i] == SLOT_EMPTY)
        {
            printf("    {\"\",%s},\n",error);
        }

        else
        {
            printf("    {\"%s\",%s},\n",table[hash_table[i]].key, table[hash_table[i]].value);
        }
    }

    printf("});\n");    

    destroy_arr(hash_table);
}

int main()
{
    gen_table(KEYWORD,"KEYWORD","token_type","token_type::error");
    gen_table(INTRIN,"INTRIN","INTRIN_FUNC","nullptr");
}