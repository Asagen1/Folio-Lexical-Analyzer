#ifndef SEMANTIC_ANALYZER_H
#define SEMANTIC_ANALYZER_H

// Reads the tree file and returns the semantic error count, or -1 on input or allocation failure.
int semantic_analyze(const char *tree_file);

#endif