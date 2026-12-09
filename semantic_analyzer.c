#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <stdint.h>
#include "lexical_analyzer.h"
#include "semantic_analyzer.h"

static const char report_file[] = "Semantic Analysis.txt";

// This tree belongs to the file reader, not to the syntax analyzer.
typedef enum {
    N_PROGRAM, N_STATEMENT, N_DECLARATION, N_INPUT, N_OUTPUT, N_ASSIGNMENT,
    N_CONDITIONAL, N_ITERATIVE, N_EXPRESSION, N_OR, N_AND, N_REL, N_ADD,
    N_MULT, N_UNARY, N_PRIMARY, N_MEMBER, N_SYNTAX_ERROR, N_ERROR_EXPR,
    N_TERMINAL
} NodeKind;

static const char *const node_names[] = {
    "<program>", "<statement>", "<declaration_stmt>", "<input_stmt>",
    "<output_stmt>", "<assignment_stmt>", "<conditional_stmt>",
    "<iterative_stmt>", "<expression>", "<or_expr>", "<and_expr>",
    "<rel_expr>", "<add_expr>", "<mult_expr>", "<unary_expr>",
    "<primary_expr>", "<member_access>", "<syntax_error>", "<error_expr>"
};

typedef struct Node {
    NodeKind kind;
    Token token;
    int invalid;
    size_t count;
    struct Node **children;
} Node;

typedef struct {
    FILE *file;
    unsigned long records;
} Reader;

typedef enum {
    TYPE_UNKNOWN, TYPE_MEASURE, TYPE_FRACTION, TYPE_TRUTH, TYPE_TALE,
    TYPE_LETTER, TYPE_LEGION
} Type;

typedef struct Symbol {
    char name[256];
    Type type;
    Type element_type; // Only set for a legion.
    int declaration_line;
    int used;
    int placeholder;
    struct Symbol *next;
} Symbol;

typedef struct {
    int errors;
    int warnings;
    FILE *report;
    char *diagnostics;
    size_t diagnostics_length;
    size_t diagnostics_capacity;
    int diagnostics_failed;
    Symbol *symbols;
    Symbol **tail;
    int allocation_failed;
} Analysis;

typedef struct {
    Type type;
    const Token *first;
    int literal_zero;
} Value;

// Parse tree file reader and validation
static void free_node(Node *node);
static int read_line(Reader *reader, char *line, size_t size);
static int hex_digit(char c);
static int decode_lexeme(const char *text, char *lexeme);
static int parse_grammar_record(const char *record, Node *node);
static int parse_token_record(const char *record, Node *node);
static int read_children(Reader *reader, Node *node, const char *prefix, int depth, int last);
static Node *read_node(Reader *reader, const char *prefix, int depth, int last);
static int kind_at(const Node *node, size_t i, NodeKind kind);
static int token_at(const Node *node, size_t i, TokenType type);
static Type primitive_type(TokenType type);
static int valid_operator(NodeKind kind, TokenType type);
static int valid_shape(const Node *node);
static int read_tree_footer(Reader *reader);
static Node *read_tree(const char *path);

// Types, diagnostics, and symbol lookup
static const char *type_name(Type type);
static int append_diagnostic(Analysis *analysis, const char *format, va_list args);
static void write_message_args(Analysis *analysis, FILE *console, const char *format, va_list args);
static void write_message(Analysis *analysis, FILE *console, const char *format, ...);
static void report_error(Analysis *analysis, const Token *token, const char *format, ...);
static Symbol *find_symbol(Analysis *analysis, const char *name);
static Symbol *add_symbol(Analysis *analysis, const Token *name);
static const Symbol *resolve_identifier(Analysis *analysis, const Token *name, int is_read);
static int is_numeric(Type type);
static Type resolve_primitive(Analysis *analysis, const Token *name, int is_read);
static const Token *first_token(const Node *node);

// Expression and statement checks
static Value check_member_access(Analysis *analysis, const Node *node, int is_read);
static Type infer_binary_type(Analysis *analysis, const Token *op, Value left, Value right);
static int is_zero_literal(const char *text);
static Value infer_primary(Analysis *analysis, const Node *node);
static Value infer_expression(Analysis *analysis, const Node *node);
static int can_store_value(Type target, Type value);
static void analyze_retained_statements(Analysis *analysis, const Node *node);
static void analyze_declaration(Analysis *analysis, const Node *node);
static void analyze_assignment(Analysis *analysis, const Node *node);
static void analyze_input(Analysis *analysis, const Node *node);
static void analyze_output(Analysis *analysis, const Node *node);
static void check_guard(Analysis *analysis, const Node *expression, const Token *keyword);
static void analyze_control_flow(Analysis *analysis, const Node *node);
static void analyze_node(Analysis *analysis, const Node *node);
static void report_unused_symbols(Analysis *analysis);
static void write_symbol_table(const Analysis *analysis);
static void free_symbols(Symbol *symbol);
static int close_report(FILE *report);

static void free_node(Node *node) {
    if (!node) {
        return;
    }
    if (node->children) {
        for (size_t i = 0; i < node->count; ++i) {
            free_node(node->children[i]);
        }
    }
    free(node->children);
    free(node);
}

static int read_line(Reader *reader, char *line, size_t size) {
    if (!fgets(line, (int)size, reader->file)) {
        return 0;
    }
    size_t length = strlen(line);
    if (length == 0 || line[length - 1] != '\n') {
        return 0;
    }
    line[--length] = '\0';
    if (length > 0 && line[length - 1] == '\r') {
        line[length - 1] = '\0';
    }
    return 1;
}

static int hex_digit(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return -1;
}

// Only \xHH escapes are emitted. Quotes/backslashes/control bytes are escaped.
static int decode_lexeme(const char *text, char *lexeme) {
    size_t used = 0;
    if (*text++ != '"') {
        return 0;
    }
    while (*text && *text != '"') {
        unsigned char c = (unsigned char)*text++;
        if (c == '\\') {
            if (text[0] != 'x' || !text[1] || !text[2]) {
                return 0;
            }
            int high = hex_digit(text[1]);
            int low = hex_digit(text[2]);
            if (high < 0 || low < 0) {
                return 0;
            }
            c = (unsigned char)(high * 16 + low);
            text += 3;
        } else if (c < 32 || c > 126) {
            return 0;
        }
        if (!c || used >= 255) {
            return 0;
        }
        lexeme[used++] = (char)c;
    }
    lexeme[used] = '\0';
    return text[0] == '"' && text[1] == '\0';
}

static int parse_grammar_record(const char *record, Node *node) {
    char name[64];
    int child_count;
    int consumed = 0;
    int fields = sscanf(record, "@N %63s %9d %1d %9d%n", name, &node->token.line,
                        &node->invalid, &child_count, &consumed);
    if (fields != 4 || record[consumed] != '\0' || node->token.line < 1 ||
        child_count < 0 || child_count > 200000 || node->invalid < 0 || node->invalid > 1) {
        return 0;
    }
    for (size_t kind = 0; kind < sizeof(node_names) / sizeof(node_names[0]); ++kind) {
        if (strcmp(name, node_names[kind]) == 0) {
            node->kind = (NodeKind)kind;
            node->count = (size_t)child_count;
            return 1;
        }
    }
    return 0;
}

static int parse_token_record(const char *record, Node *node) {
    int type;
    char name[64];
    int consumed = 0;
    int fields = sscanf(record, "@T %3d %63s %9d %n", &type, name,
                        &node->token.line, &consumed);
    if (fields != 3 || type < TOK_PERIOD || type > TOK_COMMENT_BLOCK_CLOSER ||
        node->token.line < 1) {
        return 0;
    }
    node->kind = N_TERMINAL;
    node->token.type = (TokenType)type;
    if (strcmp(name, token_type_to_string(node->token.type)) != 0 ||
        !decode_lexeme(record + consumed, node->token.lexeme)) {
        return 0;
    }
    // EOF is the only token record with an empty lexeme.
    int empty_lexeme = node->token.lexeme[0] == '\0';
    return empty_lexeme == (type == TOK_EOF);
}

static int read_children(Reader *reader, Node *node, const char *prefix, int depth, int last) {
    if (node->count == 0) {
        return 1;
    }
    node->children = calloc(node->count, sizeof(*node->children));
    if (!node->children) {
        return 0;
    }
    char child_prefix[520];
    const char *indent = depth == 0 ? "" : (last ? "    " : "|   ");
    snprintf(child_prefix, sizeof(child_prefix), "%s%s", prefix, indent);
    for (size_t i = 0; i < node->count; ++i) {
        int last_child = i + 1 == node->count;
        node->children[i] = read_node(reader, child_prefix, depth + 1, last_child);
        if (!node->children[i]) {
            return 0;
        }
    }
    return 1;
}

static Node *read_node(Reader *reader, const char *prefix, int depth, int last) {
    char line[2048];
    if (depth > 128 || reader->records >= 200000 || !read_line(reader, line, sizeof(line))) {
        return NULL;
    }
    char expected_prefix[520];
    const char *branch = depth == 0 ? "" : (last ? "`-- " : "|-- ");
    snprintf(expected_prefix, sizeof(expected_prefix), "%s%s", prefix, branch);
    size_t prefix_length = strlen(expected_prefix);
    if (strncmp(line, expected_prefix, prefix_length) != 0) {
        return NULL;
    }
    Node *node = calloc(1, sizeof(*node));
    if (!node) {
        return NULL;
    }
    const char *record = line + prefix_length;
    int valid_record = 0;
    if (strncmp(record, "@N ", 3) == 0) {
        valid_record = parse_grammar_record(record, node);
    } else if (strncmp(record, "@T ", 3) == 0) {
        valid_record = parse_token_record(record, node);
    }
    if (!valid_record) {
        free_node(node);
        return NULL;
    }
    ++reader->records;
    if (!read_children(reader, node, prefix, depth, last)) {
        free_node(node);
        return NULL;
    }
    return node;
}

static int kind_at(const Node *node, size_t i, NodeKind kind) {
    return i < node->count && node->children[i]->kind == kind;
}

static int token_at(const Node *node, size_t i, TokenType type) {
    return kind_at(node, i, N_TERMINAL) && node->children[i]->token.type == type;
}

static Type primitive_type(TokenType type) {
    switch (type) {
        case TOK_KW_MEASURE: return TYPE_MEASURE;
        case TOK_KW_FRACTION: return TYPE_FRACTION;
        case TOK_KW_TRUTH: return TYPE_TRUTH;
        case TOK_KW_TALE: return TYPE_TALE;
        case TOK_KW_LETTER: return TYPE_LETTER;
        default: return TYPE_UNKNOWN;
    }
}

static int valid_operator(NodeKind kind, TokenType type) {
    switch (kind) {
        case N_OR: return type == TOK_LOG_OR;
        case N_AND: return type == TOK_LOG_AND;
        case N_REL: return type >= TOK_REL_MATCHES && type <= TOK_REL_AT_MOST;
        case N_ADD: return type == TOK_OP_COMBINED || type == TOK_OP_WITHOUT;
        case N_MULT: return type >= TOK_OP_MAGNIFIED && type <= TOK_OP_GROUNDED;
        default: return 0;
    }
}

// Validate before analysis: malformed records must never become partial semantics.
static int valid_shape(const Node *node) {
    for (size_t i = 0; i < node->count; ++i) {
        const Node *child = node->children[i];
        if (!valid_shape(child)) return 0;
        if (child->invalid && child->kind != N_STATEMENT && !node->invalid) return 0;
    }
    if (node->kind == N_SYNTAX_ERROR || node->kind == N_ERROR_EXPR)
        return node->invalid && node->count == 0;
    if (node->kind == N_TERMINAL) return !node->invalid && node->count == 0;
    if (node->invalid && node->kind != N_PROGRAM) {
        // Recovery flags must be backed by a damaged child, not just asserted.
        for (size_t i = 0; i < node->count; ++i)
            if (node->children[i]->invalid && node->children[i]->kind != N_STATEMENT)
                return 1;
        return 0;
    }
    switch (node->kind) {
        case N_PROGRAM:
            if (node->invalid || !node->count || !token_at(node, node->count - 1, TOK_EOF)) return 0;
            for (size_t i = 0; i + 1 < node->count; ++i)
                if (!kind_at(node, i, N_STATEMENT)) return 0;
            return 1;
        case N_STATEMENT:
            return node->count == 1 && node->children[0]->kind >= N_DECLARATION &&
                   node->children[0]->kind <= N_ITERATIVE;
        case N_DECLARATION: {
            int is_legion = token_at(node, 1, TOK_KW_LEGION);
            size_t type_index = is_legion ? 2 : 1;
            if (node->count != type_index + 5 || !token_at(node, 0, TOK_KW_LET) ||
                !kind_at(node, type_index, N_TERMINAL)) return 0;
            return primitive_type(node->children[type_index]->token.type) != TYPE_UNKNOWN &&
                token_at(node, type_index + 1, TOK_IDENTIFIER) &&
                token_at(node, type_index + 2, is_legion ? TOK_KW_HOLD : TOK_ASSIGN_BE) &&
                kind_at(node, type_index + 3, N_EXPRESSION) && token_at(node, type_index + 4, TOK_PERIOD);
        }
        case N_INPUT:
            return node->count == 3 && token_at(node, 0, TOK_KW_HEARKEN) &&
                (token_at(node, 1, TOK_IDENTIFIER) || kind_at(node, 1, N_MEMBER)) && token_at(node, 2, TOK_PERIOD);
        case N_OUTPUT: {
            size_t i = token_at(node, 1, TOK_KW_TALE) ? 2 : 1;
            return node->count == i + 2 && token_at(node, 0, TOK_KW_SPEAK) &&
                kind_at(node, i, N_EXPRESSION) && token_at(node, i + 1, TOK_PERIOD);
        }
        case N_ASSIGNMENT:
            return node->count == 4 && token_at(node, 0, TOK_IDENTIFIER) &&
                token_at(node, 1, TOK_ASSIGN_BECAME) && kind_at(node, 2, N_EXPRESSION) && token_at(node, 3, TOK_PERIOD);
        case N_MEMBER:
            return node->count == 4 && token_at(node, 0, TOK_KW_MEMBER) &&
                kind_at(node, 1, N_EXPRESSION) && token_at(node, 2, TOK_KW_OF) && token_at(node, 3, TOK_IDENTIFIER);
        case N_EXPRESSION: return node->count == 1 && kind_at(node, 0, N_OR);
        case N_OR: case N_AND: case N_REL: case N_ADD: case N_MULT:
            if (!node->count || node->count % 2 == 0) return 0;
            for (size_t i = 0; i < node->count; ++i) {
                if (i % 2 == 0) {
                    if (!kind_at(node, i, (NodeKind)(node->kind + 1))) return 0;
                } else if (!kind_at(node, i, N_TERMINAL) ||
                           !valid_operator(node->kind, node->children[i]->token.type)) return 0;
            }
            return 1;
        case N_UNARY:
            return (node->count == 1 && kind_at(node, 0, N_PRIMARY)) ||
                (node->count == 2 && token_at(node, 0, TOK_LOG_NAY) && kind_at(node, 1, N_UNARY));
        case N_PRIMARY:
            if (node->count == 3) return token_at(node, 0, TOK_MEASURE_LIT) &&
                token_at(node, 1, TOK_KW_POINT) && token_at(node, 2, TOK_MEASURE_LIT);
            return node->count == 1 && (kind_at(node, 0, N_MEMBER) ||
                token_at(node, 0, TOK_IDENTIFIER) || token_at(node, 0, TOK_MEASURE_LIT) ||
                token_at(node, 0, TOK_TALE_LIT) || token_at(node, 0, TOK_LETTER_LIT) ||
                token_at(node, 0, TOK_AYE) || token_at(node, 0, TOK_NAUGHT));
        case N_CONDITIONAL: {
            size_t i = 3;
            if (!token_at(node, 0, TOK_KW_ALAS) || !kind_at(node, 1, N_EXPRESSION) || !token_at(node, 2, TOK_COMMA)) return 0;
            while (kind_at(node, i, N_STATEMENT)) ++i;
            while (token_at(node, i, TOK_KW_PERCHANCE)) {
                if (!token_at(node, i + 1, TOK_COMMA) || !kind_at(node, i + 2, N_EXPRESSION) ||
                    !token_at(node, i + 3, TOK_COMMA)) return 0;
                i += 4;
                while (kind_at(node, i, N_STATEMENT)) ++i;
            }
            if (token_at(node, i, TOK_KW_OTHERWISE)) {
                if (!token_at(node, i + 1, TOK_COMMA)) return 0;
                i += 2;
                while (kind_at(node, i, N_STATEMENT)) ++i;
            }
            return node->count == i + 2 && token_at(node, i, TOK_KW_EXEUNT) && token_at(node, i + 1, TOK_PERIOD);
        }
        case N_ITERATIVE: {
            size_t i;
            if (token_at(node, 0, TOK_KW_WHILST)) {
                if (!kind_at(node, 1, N_EXPRESSION) || !token_at(node, 2, TOK_COMMA)) return 0;
                i = 3;
                while (kind_at(node, i, N_STATEMENT)) ++i;
                return node->count == i + 2 && token_at(node, i, TOK_KW_EXEUNT) && token_at(node, i + 1, TOK_PERIOD);
            }
            if (!token_at(node, 0, TOK_KW_REPEAT) || !token_at(node, 1, TOK_COMMA)) return 0;
            i = 2;
            while (kind_at(node, i, N_STATEMENT)) ++i;
            return node->count == i + 3 && token_at(node, i, TOK_KW_UNTIL) &&
                kind_at(node, i + 1, N_EXPRESSION) && token_at(node, i + 2, TOK_PERIOD);
        }
        default: return 0;
    }
}

static int read_tree_footer(Reader *reader) {
    char line[2048];
    unsigned long count = 0;
    int consumed = 0;
    if (!read_line(reader, line, sizeof(line)) ||
        sscanf(line, "END %9lu%n", &count, &consumed) != 1 ||
        line[consumed] != '\0' || count != reader->records) {
        return 0;
    }
    return fgetc(reader->file) == EOF && !ferror(reader->file);
}

static Node *read_tree(const char *path) {
    FILE *file = fopen(path, "r");
    if (!file) {
        perror(path);
        return NULL;
    }
    Reader reader = {file, 0};
    char header[2048];
    Node *root = NULL;
    if (read_line(&reader, header, sizeof(header)) && strcmp(header, "FOLIO_TREE 1") == 0) {
        root = read_node(&reader, "", 0, 1);
    }
    int valid_tree = root && root->kind == N_PROGRAM && read_tree_footer(&reader) && valid_shape(root);
    int close_failed = fclose(file) != 0;
    if (!valid_tree || close_failed) {
        free_node(root);
        return NULL;
    }
    return root;
}

static const char *type_name(Type type) {
    static const char *const names[] = {"unknown", "measure", "fraction", "truth", "tale", "letter", "legion"};
    return names[type];
}

// Keep the terminal live while saving report diagnostics for after the table.
static int append_diagnostic(Analysis *analysis, const char *format, va_list args) {
    va_list copy;
    va_copy(copy, args);
    int length = vsnprintf(NULL, 0, format, copy);
    va_end(copy);
    if (length < 0 || (size_t)length >= SIZE_MAX - analysis->diagnostics_length) return 0;

    size_t needed = analysis->diagnostics_length + (size_t)length + 1;
    if (needed > analysis->diagnostics_capacity) {
        size_t capacity = analysis->diagnostics_capacity ? analysis->diagnostics_capacity : 256;
        while (capacity < needed && capacity <= SIZE_MAX / 2) capacity *= 2;
        if (capacity < needed) capacity = needed;
        char *buffer = realloc(analysis->diagnostics, capacity);
        if (!buffer) return 0;
        analysis->diagnostics = buffer;
        analysis->diagnostics_capacity = capacity;
    }

    va_copy(copy, args);
    int written = vsnprintf(analysis->diagnostics + analysis->diagnostics_length,
                            (size_t)length + 1, format, copy);
    va_end(copy);
    if (written != length) return 0;
    analysis->diagnostics_length += (size_t)length;
    return 1;
}

static void write_message_args(Analysis *analysis, FILE *console, const char *format, va_list args) {
    if (analysis->report && !analysis->diagnostics_failed) {
        analysis->diagnostics_failed = !append_diagnostic(analysis, format, args);
    }
    vfprintf(console, format, args);
}

static void write_message(Analysis *analysis, FILE *console, const char *format, ...) {
    va_list args;
    va_start(args, format);
    write_message_args(analysis, console, format, args);
    va_end(args);
}

static void report_error(Analysis *analysis, const Token *token, const char *format, ...) {
    va_list args;
    ++analysis->errors;
    write_message(analysis, stdout, "Semantic error on line %d near '%s': ", token->line, token->lexeme);
    va_start(args, format);
    write_message_args(analysis, stdout, format, args);
    va_end(args);
    write_message(analysis, stdout, "\n");
}

static Symbol *find_symbol(Analysis *analysis, const char *name) {
    for (Symbol *symbol = analysis->symbols; symbol; symbol = symbol->next) {
        if (strcmp(symbol->name, name) == 0) {
            return symbol;
        }
    }
    return NULL;
}

static Symbol *add_symbol(Analysis *analysis, const Token *name) {
    Symbol *symbol = calloc(1, sizeof(*symbol));
    if (!symbol) {
        analysis->allocation_failed = 1;
        return NULL;
    }
    strcpy(symbol->name, name->lexeme);
    *analysis->tail = symbol;
    analysis->tail = &symbol->next;
    return symbol;
}

static const Symbol *resolve_identifier(Analysis *analysis, const Token *name, int is_read) {
    Symbol *symbol = find_symbol(analysis, name->lexeme);
    if (!symbol) {
        report_error(analysis, name, "Variable '%s' is not declared.", name->lexeme);
        symbol = add_symbol(analysis, name);
        if (symbol) {
            symbol->placeholder = 1;
        }
        return NULL;
    }
    if (symbol->placeholder) return NULL;
    if (is_read) {
        symbol->used = 1;
    }
    return symbol;
}

static int is_numeric(Type type) {
    return type == TYPE_MEASURE || type == TYPE_FRACTION;
}

static Type resolve_primitive(Analysis *analysis, const Token *name, int is_read) {
    const Symbol *symbol = resolve_identifier(analysis, name, is_read);
    if (!symbol) return TYPE_UNKNOWN;
    if (symbol->type == TYPE_LEGION) {
        report_error(analysis, name,
                     "Variable '%s' is a 'legion' and must be accessed with 'member'.",
                     name->lexeme);
        return TYPE_UNKNOWN;
    }
    return symbol->type;
}

static const Token *first_token(const Node *node) {
    if (node->kind == N_TERMINAL) return &node->token;
    for (size_t i = 0; i < node->count; ++i) {
        const Token *token = first_token(node->children[i]);
        if (token) return token;
    }
    return NULL;
}

static Value check_member_access(Analysis *analysis, const Node *node, int is_read) {
    const Node *index_expression = node->children[1];
    const Token *collection_name = &node->children[3]->token;
    const Symbol *collection = resolve_identifier(analysis, collection_name, is_read);
    if (collection && collection->type != TYPE_LEGION) {
        report_error(analysis, collection_name,
                     "Variable '%s' is not a 'legion' and cannot be accessed with 'member'.",
                     collection_name->lexeme);
    }

    Value index = infer_expression(analysis, index_expression);
    if (index.type != TYPE_UNKNOWN && index.type != TYPE_MEASURE) {
        report_error(analysis, index.first, "Invalid index type, 'member' index must be a 'measure'.");
    }

    Value value = {TYPE_UNKNOWN, first_token(node), 0};
    if (collection && collection->type == TYPE_LEGION && index.type == TYPE_MEASURE) {
        value.type = collection->element_type;
    }
    return value;
}

static Type infer_binary_type(Analysis *analysis, const Token *op, Value left, Value right) {
    TokenType kind = op->type;
    int integer_division = kind == TOK_OP_GROUNDED || kind == TOK_OP_VAULTED;
    int has_divisor = integer_division || kind == TOK_OP_PARTED || kind == TOK_OP_REMNANT;
    // A literal zero is independently certain, even if the other operand is unknown.
    if (has_divisor && right.literal_zero) {
        report_error(analysis, right.first, "Division by zero, divisor of '%s' cannot be 0.", op->lexeme);
    }
    if (left.type == TYPE_UNKNOWN || right.type == TYPE_UNKNOWN) {
        return TYPE_UNKNOWN;
    }
    int numeric_pair = is_numeric(left.type) && is_numeric(right.type);
    switch (kind) {
        case TOK_OP_COMBINED:
            if (left.type == TYPE_TALE && right.type == TYPE_TALE) {
                return TYPE_TALE;
            }
            if (!numeric_pair) {
                report_error(analysis, op, "Invalid operand types, '%s' cannot be combined with '%s'.",
                             type_name(left.type), type_name(right.type));
                return TYPE_UNKNOWN;
            }
            break;

        case TOK_REL_MATCHES:
        case TOK_REL_BELIES:
            if (left.type == right.type || numeric_pair) {
                return TYPE_TRUTH;
            }
            report_error(analysis, op, "Invalid operand types, '%s' cannot be compared with '%s'.",
                         type_name(left.type), type_name(right.type));
            return TYPE_UNKNOWN;

        case TOK_REL_GREATER_THAN:
        case TOK_REL_LESS_THAN:
        case TOK_REL_AT_LEAST:
        case TOK_REL_AT_MOST: {
            int letter_pair = left.type == TYPE_LETTER && right.type == TYPE_LETTER;
            if (numeric_pair || letter_pair) {
                return TYPE_TRUTH;
            }
            int left_orderable = is_numeric(left.type) || left.type == TYPE_LETTER;
            int right_orderable = is_numeric(right.type) || right.type == TYPE_LETTER;
            if (left_orderable && right_orderable) {
                report_error(analysis, op, "Invalid operand types, '%s' cannot be compared with '%s'.",
                             type_name(left.type), type_name(right.type));
            } else {
                report_error(analysis, op,
                             "Invalid operand types, operator '%s' requires 'measure', 'fraction', or 'letter'.",
                             op->lexeme);
            }
            return TYPE_UNKNOWN;
        }

        case TOK_LOG_AND:
        case TOK_LOG_OR:
            if (left.type == TYPE_TRUTH && right.type == TYPE_TRUTH) {
                return TYPE_TRUTH;
            }
            report_error(analysis, op, "Invalid operand types, operator '%s' requires 'truth'.", op->lexeme);
            return TYPE_UNKNOWN;

        case TOK_OP_REMNANT:
            if (left.type == TYPE_MEASURE && right.type == TYPE_MEASURE) {
                return TYPE_MEASURE;
            }
            report_error(analysis, op, "Invalid operand type, operator 'remnant' requires 'measure' operands.");
            return TYPE_UNKNOWN;

        default:
            // All other validated binary operators are numeric arithmetic.
            if (!numeric_pair) {
                report_error(analysis, op,
                             "Invalid operand types, operator '%s' requires 'measure' or 'fraction'.",
                             op->lexeme);
                return TYPE_UNKNOWN;
            }
            break;
    }

    if (integer_division) {
        return TYPE_MEASURE;
    }
    return left.type == TYPE_FRACTION || right.type == TYPE_FRACTION ? TYPE_FRACTION : TYPE_MEASURE;
}

static int is_zero_literal(const char *text) {
    if (!*text) {
        return 0;
    }
    for (; *text; ++text) {
        if (*text != '0') {
            return 0;
        }
    }
    return 1;
}

static Value infer_primary(Analysis *analysis, const Node *node) {
    const Node *operand = node->children[0];
    if (operand->kind == N_MEMBER) {
        return check_member_access(analysis, operand, 1);
    }

    const Token *token = &operand->token;
    Value value = {TYPE_UNKNOWN, token, 0};
    switch (token->type) {
        case TOK_IDENTIFIER:
            value.type = resolve_primitive(analysis, token, 1);
            break;
        case TOK_MEASURE_LIT:
            value.type = node->count == 3 ? TYPE_FRACTION : TYPE_MEASURE;
            value.literal_zero = is_zero_literal(token->lexeme);
            if (value.type == TYPE_FRACTION) {
                const Token *fraction_digits = &node->children[2]->token;
                value.literal_zero = value.literal_zero && is_zero_literal(fraction_digits->lexeme);
            }
            break;
        case TOK_TALE_LIT:
            value.type = TYPE_TALE;
            break;
        case TOK_LETTER_LIT:
            value.type = TYPE_LETTER;
            break;
        case TOK_AYE:
        case TOK_NAUGHT:
            value.type = TYPE_TRUTH;
            break;
        default:
            break;
    }
    return value;
}

static Value infer_expression(Analysis *analysis, const Node *node) {
    if (node->invalid) {
        Value unknown = {TYPE_UNKNOWN, first_token(node), 0};
        return unknown;
    }
    if (node->kind == N_MEMBER) {
        return check_member_access(analysis, node, 1);
    }
    if (node->kind == N_PRIMARY) {
        return infer_primary(analysis, node);
    }
    if (node->kind == N_UNARY && node->count == 2) {
        const Token *op = &node->children[0]->token;
        const Node *operand_node = node->children[1];
        Value operand = infer_expression(analysis, operand_node);
        Value value = {operand.type, op, 0};
        if (operand.type != TYPE_UNKNOWN && operand.type != TYPE_TRUTH) {
            report_error(analysis, op, "Invalid operand type, operator 'nay' requires 'truth'.");
            value.type = TYPE_UNKNOWN;
        }
        return value;
    }

    // Each precedence level stores a first operand followed by operator/operand pairs.
    Value value = infer_expression(analysis, node->children[0]);
    for (size_t i = 1; i + 1 < node->count; i += 2) {
        const Token *op = &node->children[i]->token;
        Value right = infer_expression(analysis, node->children[i + 1]);
        value.type = infer_binary_type(analysis, op, value, right);
        value.literal_zero = 0; // No general constant folding.
    }
    return value;
}

static int can_store_value(Type target, Type value) {
    return target == TYPE_UNKNOWN || value == TYPE_UNKNOWN || target == value ||
           (target == TYPE_FRACTION && value == TYPE_MEASURE);
}

// Retain nested statements even when their enclosing construct is damaged.
static void analyze_retained_statements(Analysis *analysis, const Node *node) {
    for (size_t i = 0; i < node->count; ++i) {
        const Node *child = node->children[i];
        if (child->kind == N_STATEMENT) {
            analyze_node(analysis, child);
        } else {
            analyze_retained_statements(analysis, child);
        }
    }
}

static void analyze_declaration(Analysis *analysis, const Node *node) {
    int is_legion = token_at(node, 1, TOK_KW_LEGION);
    size_t type_index = is_legion ? 2 : 1;
    Type value_type = primitive_type(node->children[type_index]->token.type);
    const Token *name = &node->children[type_index + 1]->token;
    const Node *initializer = node->children[type_index + 3];

    // Analyze the initializer before inserting the name so it cannot refer to itself.
    Value value = infer_expression(analysis, initializer);
    if (is_legion) {
        if (value.type != TYPE_UNKNOWN && value.type != TYPE_MEASURE) {
            report_error(analysis, value.first, "Data type mismatch, 'legion' size must be a 'measure'.");
        }
    } else if (!can_store_value(value_type, value.type)) {
        report_error(analysis, value.first, "Data type mismatch, cannot initialize '%s' with '%s'.",
                     type_name(value_type), type_name(value.type));
    }

    Symbol *symbol = find_symbol(analysis, name->lexeme);
    if (symbol && !symbol->placeholder) {
        report_error(analysis, name, "Variable '%s' is already declared on line %d.",
                     name->lexeme, symbol->declaration_line);
        return;
    }
    if (!symbol) {
        symbol = add_symbol(analysis, name);
    }
    if (symbol) {
        // Keep the declared type for later lookups even if the initializer failed.
        symbol->type = is_legion ? TYPE_LEGION : value_type;
        symbol->element_type = is_legion ? value_type : TYPE_UNKNOWN;
        symbol->declaration_line = name->line;
        symbol->placeholder = 0;
        symbol->used = 0;
    }
}

static void analyze_assignment(Analysis *analysis, const Node *node) {
    const Token *target_name = &node->children[0]->token;
    const Node *right_hand_side = node->children[2];
    Type target = resolve_primitive(analysis, target_name, 0);
    Value value = infer_expression(analysis, right_hand_side);
    if (!can_store_value(target, value.type)) {
        report_error(analysis, value.first, "Data type mismatch, cannot assign '%s' to '%s'.",
                     type_name(value.type), type_name(target));
    }
}

static void analyze_input(Analysis *analysis, const Node *node) {
    const Node *target = node->children[1];
    if (target->kind == N_MEMBER) {
        check_member_access(analysis, target, 0);
    } else {
        resolve_primitive(analysis, &target->token, 0);
    }
}

static void analyze_output(Analysis *analysis, const Node *node) {
    size_t expression_index = token_at(node, 1, TOK_KW_TALE) ? 2 : 1;
    infer_expression(analysis, node->children[expression_index]);
}

static void check_guard(Analysis *analysis, const Node *expression, const Token *keyword) {
    Value guard = infer_expression(analysis, expression);
    if (guard.type != TYPE_UNKNOWN && guard.type != TYPE_TRUTH) {
        report_error(analysis, guard.first, "Data type mismatch, condition of '%s' must be a 'truth'.",
                     keyword->lexeme);
    }
}

static void analyze_control_flow(Analysis *analysis, const Node *node) {
    // Tree order puts whilst guards before their bodies and until guards after them.
    const Token *keyword = &node->children[0]->token;
    for (size_t i = 1; i < node->count; ++i) {
        const Node *child = node->children[i];
        if (token_at(node, i, TOK_KW_PERCHANCE) || token_at(node, i, TOK_KW_UNTIL)) {
            keyword = &child->token;
        } else if (child->kind == N_STATEMENT) {
            analyze_node(analysis, child);
        } else if (child->kind == N_EXPRESSION) {
            check_guard(analysis, child, keyword);
        }
    }
}

static void analyze_node(Analysis *analysis, const Node *node) {
    if (node->invalid) {
        analyze_retained_statements(analysis, node);
        return;
    }
    switch (node->kind) {
        case N_PROGRAM:
        case N_STATEMENT:
            for (size_t i = 0; i < node->count; ++i) {
                analyze_node(analysis, node->children[i]);
            }
            break;
        case N_DECLARATION:
            analyze_declaration(analysis, node);
            break;
        case N_ASSIGNMENT:
            analyze_assignment(analysis, node);
            break;
        case N_INPUT:
            analyze_input(analysis, node);
            break;
        case N_OUTPUT:
            analyze_output(analysis, node);
            break;
        case N_CONDITIONAL:
        case N_ITERATIVE:
            analyze_control_flow(analysis, node);
            break;
        default:
            break;
    }
}

static void report_unused_symbols(Analysis *analysis) {
    for (const Symbol *symbol = analysis->symbols; symbol; symbol = symbol->next) {
        if (!symbol->placeholder && !symbol->used) {
            ++analysis->warnings;
            write_message(analysis, stdout,
                          "Warning on line %d near '%s': Variable '%s' is declared but never used.\n",
                          symbol->declaration_line, symbol->name, symbol->name);
        }
    }
}

static void write_symbol_table(const Analysis *analysis) {
    FILE *report = analysis->report;
    int name_width = (int)strlen("Name");
    int type_width = (int)strlen("Type");
    for (const Symbol *symbol = analysis->symbols; symbol; symbol = symbol->next) {
        int name_length = (int)strlen(symbol->name);
        int type_length = (int)strlen(type_name(symbol->type));
        if (name_length > name_width) name_width = name_length;
        if (type_length > type_width) type_width = type_length;
    }

    const char element_heading[] = "Element Type";
    const char line_heading[] = "Declaration Line";
    const char read_heading[] = "Read";
    // The remaining headings are wider than their cells, including nine-digit source lines.
    int widths[] = {name_width, type_width, (int)strlen(element_heading),
                    (int)strlen(line_heading), (int)strlen(read_heading)};
    const char *row_format = "%-*s   %-*s   %-*s   %-*s   %-*s   %s\n";
    fprintf(report, row_format, widths[0], "Name", widths[1], "Type", widths[2], element_heading,
            widths[3], line_heading, widths[4], read_heading, "Entry");
    if (!analysis->symbols) fputs("(no entries)\n", report);

    for (const Symbol *symbol = analysis->symbols; symbol; symbol = symbol->next) {
        const char *element = symbol->type == TYPE_LEGION ? type_name(symbol->element_type) : "-";
        char line[sizeof(line_heading)] = "-";
        if (!symbol->placeholder) snprintf(line, sizeof(line), "%d", symbol->declaration_line);
        const char *read = symbol->placeholder ? "-" : (symbol->used ? "yes" : "no");
        fprintf(report, row_format, widths[0], symbol->name, widths[1], type_name(symbol->type),
                widths[2], element, widths[3], line, widths[4], read,
                symbol->placeholder ? "unresolved" : "declared");
    }
}

static void free_symbols(Symbol *symbol) {
    while (symbol) {
        Symbol *next = symbol->next;
        free(symbol);
        symbol = next;
    }
}

static int close_report(FILE *report) {
    if (!report) return 0;

    int write_failed = ferror(report);
    int close_failed = fclose(report) != 0;
    if (write_failed || close_failed) {
        fprintf(stderr, "Semantic output failure: could not complete '%s'.\n", report_file);
        // Do not leave a partial report that could be mistaken for a complete run.
        if (remove(report_file) != 0) {
            fprintf(stderr, "Semantic output failure: could not remove incomplete '%s'.\n", report_file);
        }
        return 0;
    }
    return 1;
}

int semantic_analyze(const char *tree_file) {
    Node *root = read_tree(tree_file);
    Analysis analysis = {0};
    analysis.report = fopen(report_file, "w");
    if (!analysis.report) {
        fprintf(stderr, "Semantic output failure: could not open '%s' for writing.\n", report_file);
    }

    int tree_read = root != NULL;
    if (tree_read) {
        analysis.tail = &analysis.symbols;
        analyze_node(&analysis, root);
        report_unused_symbols(&analysis);
        if (analysis.allocation_failed) {
            write_message(&analysis, stderr, "Semantic analysis failure: unable to allocate symbol table.\n");
        }
    } else {
        write_message(&analysis, stderr, "Semantic input failure: incomplete or malformed %s.\n", tree_file);
    }

    if (analysis.diagnostics_failed) {
        fprintf(stderr, "Semantic output failure: could not save all diagnostics for '%s'.\n", report_file);
    }

    int incomplete = !tree_read || analysis.allocation_failed || analysis.diagnostics_failed;
    const char *summary = "Semantic analysis %s with %d error/s and %d warning/s.\n";
    const char *status = incomplete || analysis.errors ? "failed" : "passed";
    if (analysis.report) {
        if (tree_read) {
            write_symbol_table(&analysis);
            fputc('\n', analysis.report);
        }
        if (analysis.diagnostics_length || analysis.diagnostics_failed) {
            fputs("DIAGNOSTICS\n", analysis.report);
            if (analysis.diagnostics_length) {
                fwrite(analysis.diagnostics, 1, analysis.diagnostics_length, analysis.report);
            }
            if (analysis.diagnostics_failed) {
                fputs("\nSemantic output failure: some diagnostics could not be saved.\n", analysis.report);
            }
            fputc('\n', analysis.report);
        }
        fputs("RESULT\n", analysis.report);
        if (!tree_read) {
            fputs("Semantic analysis incomplete: parse tree could not be read or validated.\n", analysis.report);
        }
        if (analysis.allocation_failed) {
            fputs("Semantic analysis incomplete: symbol table allocation failed; entries may be missing.\n",
                  analysis.report);
        }
        if (tree_read) fprintf(analysis.report, summary, status, analysis.errors, analysis.warnings);
    }
    free(analysis.diagnostics);
    free_symbols(analysis.symbols);
    free_node(root);

    int report_written = close_report(analysis.report);
    if (!tree_read) return -1;
    if (report_written) {
        printf("File \"%s\" created\n", report_file);
    }
    printf(summary, report_written ? status : "failed", analysis.errors, analysis.warnings);
    return incomplete || !report_written ? -1 : analysis.errors;
}