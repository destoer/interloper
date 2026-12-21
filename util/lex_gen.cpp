#include <destoer/destoer.h>
using namespace destoer;

#include "parser/lexer_lut.cpp"

// NOLINTNEXTLINE
void dump_state_table(int argc, char* argv[])
{
	const char* transistion = "LEX_CHAR_ERROR";

	if(argc == 2)
	{
		transistion = argv[1];
	}

	printf("{\n");
	for(u32 i = 0; i < LEX_CLASS_SIZE - 1; i++)
	{
		printf("\t%s, //%s\n",transistion,LEX_CLASS_NAMES[i]);
	}
	printf("\tLEX_STATE_INVALID_CHAR,\n");

	printf("},\n");
}

void dump_class_table()
{
	const char* default_state = "lex_class::error";

	const s32 LEX_CLASS_SIZE = 256;

    printf("lex_class LEX_CLASS[%d] = {\n",LEX_CLASS_SIZE);

	for(s32 i = 0; i < LEX_CLASS_SIZE; i++)
	{
        printf("\t");
		if(isalpha(i))
		{
			printf("lex_class::alpha, //'%c'\n",i);
		}

		else if(isdigit(i))
		{
			printf("lex_class::digit, //'%c'\n",i);
		}

		else if(isprint(i))
		{
			printf("%s, //'%c'(%x)\n",default_state,i,i);
		}

		else if(i == '\n')
		{
			printf("%s, // linefeed\n",default_state);
		}		

		else if(i == '\t')
		{
			printf("%s, // tab\n",default_state);
		}		

		
		else if(i == '\r')
		{
			printf("%s, // carrige\n",default_state);
		}		


		else
		{
			printf("%s, //(%x)\n",default_state,i);
		}
	}

    printf("};\n");	
}

void dump_misc_table()
{
	const s32 MISC_TABLE_SIZE = 128;

    printf("token_type LEX_CLASS[%d] = {\n",MISC_TABLE_SIZE);

	for(s32 i = 0; i < MISC_TABLE_SIZE; i++)
	{
        printf("\t");
		if(isprint(i))
		{
			printf("token_type::error, //'%c'\n",i);
		}

		else
		{
			printf("token_type::error, //(%x)\n",i);
		}
	}

    printf("};\n");	
}

int main(int argc, char* argv[])
{
	//dump_misc_table();

	//dump_class_table();

	dump_state_table(argc,argv);
}
