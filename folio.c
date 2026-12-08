#include "lexical_analyzer.h"
#include "syntax_analyzer.h"

int main(){
    const char *input = "inputs/check.fol";

    lexer(input);
    parser("Symbol Table");
    
    return 0;
}