#include <interloper.h>

struct ProgramCorrectTest
{
    const char *name;
    s32 expected;
};

struct ProgramErrorTest
{
    const char *name;
    itl_error error;
};

//TODO:
// tests for void return
// and for no return from non void

static constexpr std::array<ProgramErrorTest> PROGRAM_ERROR_TEST = 
{
    // basic
    {.name="tests/basic/narrow",.error=itl_error::int_type_error},
    {.name="tests/basic/redeclare",.error=itl_error::redeclaration},
    {.name="tests/basic/undeclared",.error=itl_error::undeclared},
    {.name="tests/basic/out_of_scope",.error=itl_error::undeclared}, // TODO: should we add analysis for scope drops on this?
    {.name="tests/basic/void_assign",.error=itl_error::undefined_type_oper},
    {.name="tests/basic/invalid_sign_cmp",.error=itl_error::int_type_error},
    {.name="tests/basic/u32_eq_s32",.error=itl_error::int_type_error},
    {.name="tests/basic/invalid_compare",.error=itl_error::out_of_bounds},
    {.name="tests/basic/invalid_literal",.error=itl_error::lexer_error},
    {.name="tests/basic/const_assert_fail",.error=itl_error::const_assert},
    {.name="tests/basic/auto_void",.error=itl_error::undefined_type_oper},

    // type
    {.name="tests/type/byte_invalid",.error=itl_error::pointer_type_error},
    {.name="tests/type/use_enum_result_fail",.error=itl_error::unused_result},

    // const
    {.name="tests/const/const_invalid_assign",.error=itl_error::const_type_error},
    {.name="tests/const/const_pass_invalid_ptr",.error=itl_error::const_type_error},
    {.name="tests/const/const_invalid_ptr_assign",.error=itl_error::const_type_error},
    {.name="tests/const/const_array_index_invalid",.error=itl_error::const_type_error},

    // func
    {.name="tests/func/no_main",.error=itl_error::undeclared},
    {.name="tests/func/invalid_args",.error=itl_error::missing_args},
    {.name="tests/func/redefine_func",.error=itl_error::redeclaration},
    {.name="tests/func/missing_return",.error=itl_error::missing_return},
    {.name="tests/func/func_must_bind_fail",.error=itl_error::unused_result},
    {.name="tests/func/format_attr_fail",.error=itl_error::invalid_statement},

    // control_flow
    {.name="tests/control_flow/switch_duplicate",.error=itl_error::redeclaration},

    // pointers
    {.name="tests/ptr/deref_plain",.error=itl_error::pointer_type_error},
    {.name="tests/ptr/expected_ptr",.error=itl_error::pointer_type_error},
    {.name="tests/ptr/invalid_ptr_compare",.error=itl_error::pointer_type_error},
    {.name="tests/ptr/null_invalid",.error=itl_error::mismatched_args},
    {.name="tests/ptr/ptr_to_fixed_array",.error=itl_error::array_type_error},
    {.name="tests/ptr/reference_assign_null",.error=itl_error::pointer_type_error},
    {.name="tests/ptr/reference_no_initializer",.error=itl_error::pointer_type_error},
    {.name="tests/ptr/nested_ref_no_init",.error=itl_error::pointer_type_error},

    // arrays
    {.name="tests/array/array_pass_u32",.error=itl_error::array_type_error},
    {.name="tests/array/array_mismatched_type",.error=itl_error::array_type_error},
    {.name="tests/array/deref_array_of_ptr_invalid",.error=itl_error::pointer_type_error},
    {.name="tests/array/array_assign_vla_fixed",.error=itl_error::array_type_error},
    {.name="tests/array/array_assign_vla_multi",.error=itl_error::array_type_error},
    {.name="tests/array/array_out_bounds",.error=itl_error::out_of_bounds},
    {.name="tests/array/array_invalid_assign",.error=itl_error::array_type_error},
    {.name="tests/array/array_conv_multi",.error=itl_error::array_type_error},
    {.name="tests/array/fixed_array_member_pointer",.error=itl_error::array_type_error},
    {.name="tests/array/array_equal_fixed_diff",.error=itl_error::array_type_error},
    {.name="tests/array/array_equal_invalid_type",.error=itl_error::int_type_error},

    // strings

    // structs
    {.name="tests/struct/redeclare_struct",.error=itl_error::redeclaration},
    {.name="tests/struct/redeclare_member",.error=itl_error::redeclaration},
    {.name="tests/struct/recursive_struct_invalid",.error=itl_error::black_hole},
    {.name="tests/struct/designated_missing_initializer",.error=itl_error::struct_error},
    {.name="tests/struct/struct_equal_invalid",.error=itl_error::struct_error},

    // stl


    // enum
    {.name="tests/enum/enum_invalid_member",.error=itl_error::enum_type_error},
    {.name="tests/enum/enum_redeclare_member",.error=itl_error::redeclaration},
    {.name="tests/enum/enum_redeclare",.error=itl_error::redeclaration},
    {.name="tests/enum/switch_enum_missing_cases",.error=itl_error::missing_case},


    // type alias

    // tuple
    {.name="tests/tuple/tuple_invalid_assign",.error=itl_error::undefined_type_oper},
    {.name="tests/tuple/tuple_invalid_return",.error=itl_error::mismatched_args},
    {.name="tests/tuple/tuple_unbound",.error=itl_error::missing_return},

    // generic
    {.name="tests/generic/constraint_fail",.error=itl_error::generic},
    {.name="tests/generic/type_specifier_mismatch",.error=itl_error::generic}
};

static constexpr u32 PROGRAM_ERROR_TEST_SIZE = sizeof(PROGRAM_ERROR_TEST) / sizeof(ProgramErrorTest);

static constexpr std::array<ProgramCorrectTest> PROGRAM_CORRECT_TEST = 
{
    // basic
    {.name="tests/basic/first",.expected=9},
    {.name="tests/basic/arith",.expected=29},
    {.name="tests/basic/single_assign",.expected=1},
    {.name="tests/basic/assign",.expected=0}, // 1190
    {.name="tests/basic/unary",.expected=0},// -11
    {.name="tests/basic/scope",.expected=16},
    {.name="tests/basic/bitwise",.expected=0}, // -713
    {.name="tests/basic/logical",.expected=1},
    {.name="tests/basic/arith_eq",.expected=1}, // 294
    {.name="tests/basic/shift",.expected=1},
    {.name="tests/basic/comment",.expected=0},
    {.name="tests/basic/global",.expected=26},
    {.name="tests/basic/overflow",.expected=1},  // 65286
    {.name="tests/basic/add_u64",.expected=1},

    // func
    {.name="tests/func/func",.expected=9},
    {.name="tests/func/func_return_reg",.expected=30},
    {.name="tests/func/void_no_return",.expected=0},
    {.name="tests/func/recur",.expected=1},

    {.name="tests/basic/arith_non_const",.expected=29},
    {.name="tests/basic/bitwise_non_const",.expected=0},

    {.name="tests/func/func_must_bind",.expected=5},
    {.name="tests/func/func_must_bind_ignore",.expected=0},

    // control flow
    {.name="tests/control_flow/if",.expected=25},
    {.name="tests/control_flow/else_if",.expected=1}, // 45077
    {.name="tests/control_flow/else_if_no_else",.expected=1}, // 94220
    {.name="tests/control_flow/else_empty",.expected=7},
    {.name="tests/control_flow/nested_if",.expected=1}, // 5727
    {.name="tests/control_flow/else_if_empty",.expected=4},
    {.name="tests/control_flow/for",.expected=32},
    {.name="tests/control_flow/for_idx",.expected=10},
    {.name="tests/control_flow/for_outer_decl",.expected=32},
    {.name="tests/control_flow/while",.expected=32},
    {.name="tests/control_flow/for_in_idx",.expected=1},

    {.name="tests/basic/mod",.expected=1}, // 233168

    // pointers
    {.name="tests/ptr/pointer",.expected=1}, // -2
    {.name="tests/ptr/ptr_to_ptr",.expected=1,},
    {.name="tests/ptr/null",.expected=1},
    {.name="tests/ptr/alias",.expected=1},
    {.name="tests/ptr/cast_ref",.expected=5},

    {.name="tests/func/void_return",.expected=255},

    {.name="tests/struct/struct",.expected=1}, // 495

    {.name="tests/control_flow/if_non_bool",.expected=1},

    // arrays
    {.name="tests/array/array",.expected=1}, // 1061
    {.name="tests/array/array_size",.expected=16},
    {.name="tests/array/array_initializer",.expected=16},
    {.name="tests/array/array_conv",.expected=6},
    {.name="tests/array/array_auto_size",.expected=16},
    {.name="tests/array/array_take_pointer",.expected=5},
    {.name="tests/array/array_of_ptr",.expected=6},
    {.name="tests/array/array_multi_fixed_size",.expected=1}, // 7200
    {.name="tests/array/array_vla_from_parts",.expected=11},
    {.name="tests/array/array_assign_vla",.expected=15},
    {.name="tests/array/array_recast",.expected=1},
    {.name="tests/array/array_slice",.expected=1},
    {.name="tests/array/array_slice_vla",.expected=1},
    {.name="tests/array/array_multi_vla",.expected=1},

    {.name="tests/ptr/cast_ptr",.expected=1}, // 1020
    {.name="tests/ptr/ptr_to_array",.expected=3},
    {.name="tests/ptr/memcpy",.expected=55},

    {.name="tests/control_flow/for_in_arr",.expected=1},
    {.name="tests/control_flow/switch_no_default",.expected=73},
    {.name="tests/control_flow/switch",.expected=1}, // 447

    {.name="tests/array/array_vla_init",.expected=15},
    {.name="tests/array/array_equal",.expected=1},

    {.name="tests/basic/short_circuit",.expected=60},

    // structs
    {.name="tests/struct/struct_initializer",.expected=1}, // 495
    {.name="tests/struct/pass_struct",.expected=2},
    {.name="tests/struct/return_struct",.expected=3},
    {.name="tests/struct/return_struct_tmp",.expected=3},
    {.name="tests/struct/point",.expected=5},
    {.name="tests/struct/array_of_struct",.expected=179},
    {.name="tests/struct/nested_struct",.expected=20},
    {.name="tests/struct/struct_of_ptr",.expected=154},
    {.name="tests/struct/struct_of_arrays",.expected=28},
    {.name="tests/struct/struct_assign",.expected=6},
    {.name="tests/struct/reorder",.expected=16},
    {.name="tests/struct/struct_ptr",.expected=10},
    {.name="tests/struct/struct_return",.expected=1},
    {.name="tests/struct/initializer_assign",.expected=14},
    {.name="tests/struct/designated_initializer",.expected=1},
    {.name="tests/struct/no_reorder",.expected=12},
    {.name="tests/struct/struct_equal",.expected=1},

    {.name="tests/array/array_conv_struct",.expected=6},
    {.name="tests/array/array_slice_struct",.expected=1},
    {.name="tests/array/access_fixed_array_data",.expected=1},
    {.name="tests/array/array_index_large",.expected=0},

    {.name="tests/func/func_pointer",.expected=50},
    {.name="tests/func/func_pointer_struct_recur",.expected=21},

    {.name="tests/basic/float",.expected=1},

    // type
    {.name="tests/type/decl",.expected=255},
    {.name="tests/type/builtin_type",.expected=1}, // 271
    {.name="tests/type/sizeof",.expected=1},
    {.name="tests/type/default_initializer",.expected=1},
    {.name="tests/type/byte",.expected=1},
    {.name="tests/type/struct_punning",.expected=11},
    {.name="tests/type/type_query",.expected=1},

    {.name="tests/basic/const_assert_pass",.expected=0},
    {.name="tests/basic/constant",.expected=1},

    // const
    {.name="tests/const/const_pass_copy",.expected=100},
    {.name="tests/const/const_valid",.expected=10},
    {.name="tests/const/const_assign_value",.expected=5},
    {.name="tests/const/const_ptr_ptr",.expected=0},

    // tuple
    {.name="tests/tuple/tuple",.expected=1},
    {.name="tests/tuple/tuple_auto_decl",.expected=15},

    // enum
    {.name="tests/enum/enum",.expected=1},
    {.name="tests/enum/switch_enum",.expected=10},
    {.name="tests/enum/enum_struct",.expected=11},
    {.name="tests/enum/enum_flag",.expected=1},

    // type alias
    {.name="tests/type_alias/type_alias",.expected=65},

    {.name="tests/func/va_args",.expected=120},
    {.name="tests/type/rtti",.expected=1},

    // stl
    {.name="tests/stl/mem",.expected=1},
    {.name="tests/stl/array",.expected=1},
    {.name="tests/stl/alloc",.expected=1},
    {.name="tests/stl/file_str",.expected=6},
    {.name="tests/stl/file_bin",.expected=1},
    {.name="tests/stl/hash_table",.expected=1},
    {.name="tests/stl/math",.expected=0},
    {.name="tests/stl/format",.expected=1},

    {.name="tests/array/array_vla_return",.expected=10},

    // strings
    {.name="tests/string/char_array",.expected=6},
    {.name="tests/string/write_string",.expected=0},
    {.name="tests/string/write_string_static",.expected=0},
    {.name="tests/string/str_conv",.expected=1},
    {.name="tests/string/stl_string",.expected=27},
    {.name="tests/string/string_array",.expected=1},

    // namespace
    // {"tests/namespace/same_name",80}

    // generic
    {.name="tests/generic/deduction",.expected=1},
    {.name="tests/generic/compound",.expected=45},
    {.name="tests/generic/builtin",.expected=2},
    {.name="tests/generic/type",.expected=1},

    // defer
    {.name="tests/control_flow/defer",.expected=1},
};

static constexpr u32 PROGRAM_CORRECT_TEST_SIZE = sizeof(PROGRAM_CORRECT_TEST) / sizeof(ProgramCorrectTest);

void parse_flags(Interloper& itl,const char* flags);

b32 run_correctness_test(const ProgramCorrectTest& test, Interloper& itl, const char* flags, b32 optimized)
{
    destroy_itl(itl);
    
    itl.optimise = optimized;

    parse_flags(itl,flags);

    (void)compile(itl,test.name,"./out");

    printf("%s: ",optimized? "optimized" : "unoptimized");
    
    if(itl.error_count)
    {
        printf("fail %s compilation error: %s\n",test.name,ERROR_NAME[static_cast<u32>(itl.first_error_code)]);
        return true;
    }

    const auto r = WEXITSTATUS(system("./out"));     


    if(test.expected != r)
    {
        printf("Fail %s return code does not match %d != %d\n",test.name,test.expected,r);
        return true;
    }

    printf("Pass: %s\n",test.name);

    return false;
}

void run_tests(const char* flags)
{
    const char* itl_path = find_itl_install_dir();
    if(chdir(itl_path) == -1)
    {
        const int saved_errno = errno;
        crash_and_burn("Could not change to interloper dir %s: %s",itl_path,strerror(saved_errno));
    }

    puts("running tests....");
    auto start = std::chrono::system_clock::now();

    b32 fail = false;

    puts("\nprogram tests\n");

    Interloper itl;

    u32 tests_run = 0;

    for(auto test : PROGRAM_CORRECT_TEST)
    {
        if(run_correctness_test(test,itl,flags,false))
        {
            fail = true;
            break;
        }

        // if(run_correctness_test(test,itl,flags,true))
        // {
        //     fail = true;
        //     break;
        // }
        tests_run += 1;
    }

    if(!fail)
    {
        for(auto test : PROGRAM_ERROR_TEST)
        {
            destroy_itl(itl);
            
            (void)compile(itl,test.name,"./out");

            if(itl.first_error_code != test.error)
            {
                printf("Fail %s expected error code '%s' got '%s'\n",test.name,ERROR_NAME[static_cast<u32>(test.error)],ERROR_NAME[static_cast<u32>(itl.first_error_code)]);
                fail = true;
                break;
            }

            printf("Pass: %s\n",test.name);
            tests_run += 1;
        }
    }

    remove("./out");
    destroy_itl(itl);

    puts("\nfinished testing\n");
    auto current = std::chrono::system_clock::now();

    const char* pass_name = fail? "unsuccessfully" : "successfully";
    const u32 total_tests = PROGRAM_CORRECT_TEST_SIZE + PROGRAM_ERROR_TEST_SIZE;
    const double MILLI_SECONDS_TO_SECONDS = 1000.0;
    auto count = static_cast<double>(std::chrono::duration_cast<std::chrono::milliseconds>(current - start).count()) / MILLI_SECONDS_TO_SECONDS;

    printf("Ran %d of %d tests %s in %f seconds\n",tests_run,total_tests,pass_name, count);
}