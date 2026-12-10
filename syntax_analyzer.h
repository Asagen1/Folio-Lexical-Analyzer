#ifndef SYNTAX_ANALYZER_H
#define SYNTAX_ANALYZER_H
#include "lexical_analyzer.h"

// Typed nodes are shared in memory, not serialized in Parse Tree.txt.
typedef enum {
    N_PROGRAM, N_STATEMENT, N_DECLARATION, N_INPUT, N_OUTPUT, N_ASSIGNMENT,
    N_CONDITIONAL, N_ITERATIVE, N_EXPRESSION, N_OR, N_AND, N_REL, N_ADD,
    N_MULT, N_UNARY, N_PRIMARY, N_MEMBER, N_SYNTAX_ERROR, N_ERROR_EXPR,
    N_TERMINAL
} NodeKind;

typedef struct ParseNode {
    NodeKind kind;
    Token token;
    int invalid;
    size_t count;
    size_t capacity;
    struct ParseNode **children;
} ParseNode;

// Returns the syntax error count, or -1 if no complete tree was written.
int parser(const char *symbol_table_file);

// Borrows the current successful parser output until the next parser() call.
const ParseNode *parser_current_tree(void);

#endif