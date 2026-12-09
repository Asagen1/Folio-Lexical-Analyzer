#ifndef SYNTAX_ANALYZER_H
#define SYNTAX_ANALYZER_H
#include "lexical_analyzer.h"

// Returns the syntax error count, or -1 if no complete tree was written.
int parser(const char *symbol_table_file);

#endif