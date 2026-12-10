#ifndef SEMANTIC_ANALYZER_H
#define SEMANTIC_ANALYZER_H

// Reads the supplied parse tree file, writes Semantic Analysis.txt in the working
// directory, and returns the semantic error count, or -1 on input, output, or
// allocation failure.
int semantic_analyze(const char *tree_file);

#endif