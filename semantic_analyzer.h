#ifndef SEMANTIC_ANALYZER_H
#define SEMANTIC_ANALYZER_H

// Analyzes the current in-memory parser result for "Parse Tree.txt" without reading
// or modifying that file. Writes Semantic Analysis.txt in the working directory.
// Returns the semantic error count, or -1 on input, output, or allocation failure.
int semantic_analyze(const char *tree_file);

#endif