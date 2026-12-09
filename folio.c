#include "lexical_analyzer.h"
#include "syntax_analyzer.h"
#include "semantic_analyzer.h"

int main(void);

int main(void) {
    const char *input = "inputs/check.fol";

    lexer(input);
    parser("Symbol Table");
    semantic_analyze("Parse Tree.txt");
    
    return 0;
}