#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "syntax_analyzer.h"

static FILE *st_file = NULL;   // opened "Symbol Table.txt"
static Token current_token;   // current token that is being checked
static int error_count = 0;
static int row_index = 0; // tracks the row of symbol table
static int in_panic = 0;
static int input_failed = 0;
static int allocation_failed = 0;
static ParseNode *current_tree = NULL;

static const char *const node_labels[] = {
    [N_PROGRAM] = "<program>", [N_STATEMENT] = "<statement>",
    [N_DECLARATION] = "<declaration_stmt>", [N_INPUT] = "<input_stmt>",
    [N_OUTPUT] = "<output_stmt>", [N_ASSIGNMENT] = "<assignment_stmt>",
    [N_CONDITIONAL] = "<conditional_stmt>", [N_ITERATIVE] = "<iterative_stmt>",
    [N_EXPRESSION] = "<expression>", [N_OR] = "<or_expr>", [N_AND] = "<and_expr>",
    [N_REL] = "<rel_expr>", [N_ADD] = "<add_expr>", [N_MULT] = "<mult_expr>",
    [N_UNARY] = "<unary_expr>", [N_PRIMARY] = "<primary_expr>",
    [N_MEMBER] = "<member_access>", [N_SYNTAX_ERROR] = "<syntax_error>",
    [N_ERROR_EXPR] = "<error_expr>"
};

// Tree building and token handling
static ParseNode *create_node(NodeKind kind);
static void add_child(ParseNode *parent, ParseNode *child);
static ParseNode *terminal_node(Token token);
static void recovery_marker(ParseNode *parent, NodeKind kind);
static int print_parse_tree(FILE *out, const ParseNode *node, char prefix[1024],
                            size_t prefix_length, int is_last, int is_root);
static void free_parse_tree(ParseNode *node);
static void clear_current_tree(void);
static void trim(char *str);
static TokenType string_to_token_type(const char *str);
static void advance_parser(void);
static void consume_as_leaf(ParseNode *parent);
static void panic_recover(void);
static int match(TokenType expected, const char *err_msg);
static int match_node(ParseNode *parent, TokenType expected, const char *err_msg);
static int is_data_type(TokenType t);

// Grammar rules
static ParseNode *parse_program(void);
static ParseNode *parse_statement(void);

static ParseNode *parse_declaration_stmt(void);
static ParseNode *parse_input_stmt(void);
static ParseNode *parse_output_stmt(void);
static ParseNode *parse_assignment_stmt(void);
static ParseNode *parse_conditional_stmt(void);
static ParseNode *parse_iterative_stmt(void);

static ParseNode *parse_expression(void);
static ParseNode *parse_or_expr(void);
static ParseNode *parse_and_expr(void);
static ParseNode *parse_rel_expr(void);
static ParseNode *parse_add_expr(void);
static ParseNode *parse_mult_expr(void);
static ParseNode *parse_unary_expr(void);
static ParseNode *parse_primary_expr(void);

static ParseNode *create_node(NodeKind kind) {
    ParseNode *node = calloc(1, sizeof(*node));
    if (!node) { allocation_failed = 1; return NULL; }
    node->kind = kind;
    node->token = current_token;
    return node;
}

// Attaches a child node to a parent parse tree node
static void add_child(ParseNode *parent, ParseNode *child) {
    if (!parent || !child) { free_parse_tree(child); return; }
    if (parent->count == parent->capacity) {
        size_t new_capacity = parent->capacity ? parent->capacity * 2 : 4;
        ParseNode **grown = realloc(parent->children, new_capacity * sizeof(*grown));
        if (!grown) { allocation_failed = 1; free_parse_tree(child); return; }
        parent->children = grown;
        parent->capacity = new_capacity;
    }
    parent->children[parent->count++] = child;
    // A failed nested statement must not poison its valid siblings or guard.
    if (child->invalid && child->kind != N_STATEMENT)
        parent->invalid = 1;
}

static ParseNode *terminal_node(Token token) {
    ParseNode *node = create_node(N_TERMINAL);
    if (node) node->token = token;
    return node;
}

static void recovery_marker(ParseNode *parent, NodeKind kind) {
    ParseNode *marker = create_node(kind);
    if (marker) marker->invalid = 1;
    add_child(parent, marker);
}

// Keep the public tree label-only; semantics receives the full tokens separately.
static int print_parse_tree(FILE *out, const ParseNode *node, char prefix[1024],
                            size_t prefix_length, int is_last, int is_root) {
    if (!is_root) fprintf(out, "%s%s", prefix, is_last ? "`-- " : "|-- ");
    if (node->kind == N_TERMINAL) {
        if (node->token.type == TOK_EOF) {
            fputs("EOF\n", out);
        } else {
            // The old parser copied 255 bytes including the leading table space.
            char label[255];
            snprintf(label, sizeof(label), "%.254s", node->token.lexeme);
            trim(label);
            fprintf(out, "%s\n", label);
        }
    } else {
        fprintf(out, "%s\n", node_labels[node->kind]);
    }
    size_t child_prefix_length = prefix_length;
    if (!is_root) {
        // Match the old 1024-byte prefix buffer without allocating it at each level.
        size_t available = 1023 - prefix_length;
        size_t added = available < 4 ? available : 4;
        memcpy(prefix + prefix_length, is_last ? "    " : "|   ", added);
        child_prefix_length += added;
        prefix[child_prefix_length] = '\0';
    }
    for (size_t i = 0; i < node->count && !ferror(out); ++i)
        print_parse_tree(out, node->children[i], prefix, child_prefix_length,
                         i + 1 == node->count, 0);
    prefix[prefix_length] = '\0';
    return !ferror(out);
}

// Recursively frees all nodes in the parse tree
static void free_parse_tree(ParseNode *node) {
    if (!node) return;
    for (size_t i = 0; i < node->count; ++i) {
        free_parse_tree(node->children[i]);
    }
    free(node->children);
    free(node);
}

static void clear_current_tree(void) {
    free_parse_tree(current_tree);
    current_tree = NULL;
}

const ParseNode *parser_current_tree(void) {
    return current_tree;
}

//removes extra spaces/newlines in the symbol table 
static void trim(char *str) {
    size_t len = strlen(str);
    while (len > 0 && (str[len - 1] == ' ' || str[len - 1] == '\t' ||
                       str[len - 1] == '\r' || str[len - 1] == '\n')) {
        str[--len] = '\0';
    }

    size_t start = 0;
    while (str[start] == ' ' || str[start] == '\t') {
        start++;
    }

    if (start > 0) {
        memmove(str, str + start, strlen(str + start) + 1);
    }

}

//converts string from file to its token type in enum
static TokenType string_to_token_type(const char *str) {
    //chcecks every enum value
    for (int t = TOK_PERIOD; t <= TOK_COMMENT_BLOCK_CLOSER; t++) {
        if (strcmp(str, token_type_to_string((TokenType)t)) == 0) {
            return (TokenType)t; // if match found return the value
        }
    }
    return TOK_ERROR; // fallback if unknown
}

// Moves to the next token in symbol_table[], skipping noise & comments
static void advance_parser(void) {
    char line[1024];

    //reads lines until it find a non-noise/non-comment token or EOF
    while (st_file != NULL && fgets(line,sizeof(line), st_file) != NULL) {
        //finds the '|' separating the token type and lexeme
        char *bar1 = strchr(line, '|');
        if (!bar1 || row_index >= symbol_table_count ||
            symbol_table[row_index].type == TOK_EOF) {
            input_failed = 1;
            break;
        }

        // The in-memory token table holds the original source line.
        int tok_line = symbol_table[row_index].line;
        row_index++;

        char type_str[64];
        size_t len = (size_t)(bar1 - line);
        if (len >= sizeof(type_str)) len = sizeof(type_str) - 1;
        strncpy(type_str, line, len);
        type_str[len] = '\0';
        trim(type_str);

        // Remove file padding before copying to avoid truncating the lexeme.
        char *lexeme = bar1 + 1;
        trim(lexeme);
        if (strlen(lexeme) >= sizeof(current_token.lexeme)) {
            input_failed = 1;
            break;
        }
        TokenType type = string_to_token_type(type_str);
        if (strcmp(type_str, token_type_to_string(type)) != 0 ||
            type != symbol_table[row_index - 1].type) {
            input_failed = 1;
            break;
        }
        if (type == TOK_NOISE ||
            type == TOK_COMMENT_OPENER ||
            type == TOK_COMMENT_LINE ||
            type == TOK_COMMENT_CLOSER ||
            type == TOK_COMMENT_BLOCK_OPENER ||
            type == TOK_COMMENT_BLOCK ||
            type == TOK_COMMENT_BLOCK_CLOSER) {
            continue;
        }
        current_token.type = type;
        strcpy(current_token.lexeme, lexeme);
        current_token.line = tok_line;
        return;
    }

    // fgets() returned NULL -> reached the end of the Symbol Table file
    current_token.type = TOK_EOF;
    current_token.lexeme[0] = '\0';
    if (ferror(st_file) || row_index >= symbol_table_count ||
        symbol_table[row_index].type != TOK_EOF) input_failed = 1;
    if (!input_failed) current_token.line = symbol_table[row_index].line;
}

// Records current_token.lexeme as a terminal leaf and advances to the next token
static void consume_as_leaf(ParseNode *parent) {
    Token saved = current_token;
    add_child(parent, terminal_node(saved));
    advance_parser();
}

// If a syntax error occurs, skip tokens until a safe delimiter is found
static void panic_recover(void) {
    in_panic = 1;
    while (current_token.type != TOK_PERIOD &&
           current_token.type != TOK_COMMA &&
           current_token.type != TOK_KW_EXEUNT &&
           current_token.type != TOK_KW_PERCHANCE &&
           current_token.type != TOK_KW_OTHERWISE &&
           current_token.type != TOK_KW_UNTIL &&
           current_token.type != TOK_EOF) {
        advance_parser();
    }

    // If parser stopped on a period, consume it to get ready for the next statement
    if (current_token.type == TOK_PERIOD) {
        advance_parser();
    }
}

// Checks if current_token matches the expected grammar rule
static int match(TokenType expected, const char *err_msg) {
    if (current_token.type == expected) {
        in_panic = 0;
        advance_parser(); // moves to next token if it matches
        return 1;
    }

    if (in_panic) return 0;

    printf("Syntax error on line %d near '%s': %s\n", current_token.line, current_token.type == TOK_EOF ? "<EOF>" : current_token.lexeme, err_msg);
    error_count++;
    panic_recover(); // skips to delimiter to check the next statements
    return 0;
}

// Matches expected token and attaches its lexeme as a leaf node on success
static int match_node(ParseNode *parent, TokenType expected, const char *err_msg) {
    Token saved = current_token;

    if (match(expected, err_msg)) {
        add_child(parent, terminal_node(saved));
        return 1;
    }
    // The original display tree did not add a leaf on a failed match.
    if (parent) parent->invalid = 1;
    return 0;
}

static int is_data_type(TokenType t) { //for declaration statement
    return (t == TOK_KW_MEASURE || t == TOK_KW_FRACTION ||
            t == TOK_KW_TRUTH   || t == TOK_KW_TALE     ||
            t == TOK_KW_LETTER);
}


int parser(const char *symbol_table_file) {
    static int cleanup_registered;
    clear_current_tree();
    if (!cleanup_registered) {
        if (atexit(clear_current_tree) != 0) {
            fprintf(stderr, "Parser failure: could not register parse tree cleanup.\n");
            return -1;
        }
        cleanup_registered = 1;
    }
    input_failed = allocation_failed = in_panic = 0;
    st_file = fopen(symbol_table_file, "r");

    if (st_file == NULL) { //checks if file exists
        perror(symbol_table_file);
        return -1;
    }

    //skips the two header lines
    char header[1024];
    if (!fgets(header, sizeof(header), st_file) || !fgets(header, sizeof(header), st_file)) {
        fclose(st_file);
        fprintf(stderr, "Parser input failure: missing Symbol Table headers.\n");
        return -1;
    }

    error_count = 0;  
    row_index = 0;

    advance_parser(); //checks first token from file
    ParseNode *root = parse_program(); //validates all statements until TOK_EOF
    if (fclose(st_file) != 0) input_failed = 1;
    st_file = NULL;
    if (input_failed || allocation_failed) {
        fprintf(stderr, "Parser input/allocation failure; no current parse tree written.\n");
        free_parse_tree(root);
        return -1;
    }

    int tree_written = 0;
    FILE *pt_file = fopen("Parse Tree.txt", "w");
    if (pt_file == NULL) {
        perror("Parse Tree.txt");
    } else {
        char prefix[1024] = "";
        tree_written = print_parse_tree(pt_file, root, prefix, 0, 1, 1);
        if (fclose(pt_file) != 0) tree_written = 0;
        if (tree_written) {
            printf("File \"Parse Tree.txt\" created\n");
        } else {
            fprintf(stderr, "Parser output failure: incomplete Parse Tree.txt.\n");
        }
    }
    if (tree_written) current_tree = root;
    else free_parse_tree(root);

    if (error_count == 0) {
        printf("\nSyntax analysis passed with 0 errors\n");
    } else {
        printf("\nSyntax analysis finished with %d error/s.\n", error_count);
    }
    return tree_written ? error_count : -1;
}

// <program> ::= { <statement> } EOF
static ParseNode *parse_program(void) {
    ParseNode *node = create_node(N_PROGRAM);
    while (current_token.type != TOK_EOF) {
        add_child(node, parse_statement());
    }
    add_child(node, terminal_node(current_token));
    return node;
}

// Checks first token and routes to its corresponding grammar rule
static ParseNode *parse_statement(void) {
    ParseNode *node = create_node(N_STATEMENT);
    in_panic = 0;
    switch (current_token.type) {
        case TOK_KW_LET:
            add_child(node, parse_declaration_stmt());
            break;
        case TOK_KW_HEARKEN:
            add_child(node, parse_input_stmt());
            break;
        case TOK_KW_SPEAK:
            add_child(node, parse_output_stmt());
            break;
        case TOK_KW_ALAS:
            add_child(node, parse_conditional_stmt());
            break;
        case TOK_KW_WHILST:
            add_child(node, parse_iterative_stmt());
            break;
        case TOK_KW_REPEAT:
            add_child(node, parse_iterative_stmt());
            break;
        case TOK_IDENTIFIER:
            add_child(node, parse_assignment_stmt());
            break;
        default:
            printf("Syntax error on line %d near '%s': Unexpected token in statement.\n",
                   current_token.line,
                   current_token.type == TOK_EOF ? "<EOF>" : current_token.lexeme);
            error_count++;
            recovery_marker(node, N_SYNTAX_ERROR);
            {
                panic_recover();
                // contiunues if stopped by a delimiter
                if (current_token.type == TOK_COMMA    ||
                current_token.type == TOK_KW_EXEUNT    ||
                current_token.type == TOK_KW_PERCHANCE ||
                current_token.type == TOK_KW_OTHERWISE ||
                current_token.type == TOK_KW_UNTIL) {
                advance_parser();
                }
            }
            break;
    }
    return node;
}

//statement grammar rules

// let <type> <name> be <expression>.
// let legion <element_type> <name> hold <expression>.
static ParseNode *parse_declaration_stmt(void) {
    ParseNode *node = create_node(N_DECLARATION);
    consume_as_leaf(node); // consumes "let"
    int is_legion = current_token.type == TOK_KW_LEGION;
    if (is_legion) {
        consume_as_leaf(node);
    }

    if (is_data_type(current_token.type)) {
        consume_as_leaf(node);
    } else {
        match_node(node, TOK_KW_MEASURE, is_legion
            ? "Element type (measure, fraction, truth, tale, letter) expected after 'legion'."
            : "Data type (measure, fraction, truth, tale, letter) expected after 'let'.");
        return node;
    }

    if (!match_node(node, TOK_IDENTIFIER, "Identifier expected after data type.")) return node;
    if (!match_node(node, is_legion ? TOK_KW_HOLD : TOK_ASSIGN_BE, is_legion
        ? "Keyword 'hold' expected after legion identifier."
        : "Keyword 'be' expected after identifier.")) return node;

    add_child(node, parse_expression()); // reads the initializer or legion size

    match_node(node, TOK_PERIOD, "Period (.) expected to terminate statement.");
    return node;
}

static ParseNode *parse_input_stmt(void) {
    ParseNode *node = create_node(N_INPUT);
    consume_as_leaf(node); // consumes "hearken"

    if (current_token.type == TOK_KW_MEMBER) {
        // array member input: hearken member <expression> of <identifier>.
        ParseNode *mem = create_node(N_MEMBER);
        consume_as_leaf(mem);
        add_child(mem, parse_expression());

        if (!match_node(mem, TOK_KW_OF, "Keyword 'of' expected in member access.")) {
            add_child(node, mem);
            return node;
        }
        if (!match_node(mem, TOK_IDENTIFIER, "Identifier expected after 'of'.")) {
            add_child(node, mem);
            return node;
        }
        add_child(node, mem);
    } else {
        // normal variable: hearken <identifier>.
        if (!match_node(node, TOK_IDENTIFIER, "Identifier expected after 'hearken'.")) return node;
    }

    match_node(node, TOK_PERIOD, "Period (.) expected to terminate statement.");
    return node;
}

static ParseNode *parse_output_stmt(void) {
    ParseNode *node = create_node(N_OUTPUT);
    consume_as_leaf(node); // consumes "speak"

    if (current_token.type == TOK_KW_TALE) {
        consume_as_leaf(node); // consumes optional "tale"
    }

    add_child(node, parse_expression());
    match_node(node, TOK_PERIOD, "Period (.) expected to terminate statement.");
    return node;
}

static ParseNode *parse_assignment_stmt(void) {
    ParseNode *node = create_node(N_ASSIGNMENT);
    consume_as_leaf(node); // consumes identifier

    if (!match_node(node, TOK_ASSIGN_BECAME, "Keyword 'became' expected after identifier.")) return node;

    add_child(node, parse_expression());
    match_node(node, TOK_PERIOD, "Period (.) expected to terminate statement.");
    return node;
}

static ParseNode *parse_conditional_stmt(void) {
    ParseNode *node = create_node(N_CONDITIONAL);
    consume_as_leaf(node); // consumes "alas"
    add_child(node, parse_expression());

    if (!match_node(node, TOK_COMMA, "Comma (,) expected to open conditional or loop block.")) return node;

    while (current_token.type != TOK_KW_PERCHANCE &&
           current_token.type != TOK_KW_OTHERWISE &&
           current_token.type != TOK_KW_EXEUNT &&
           current_token.type != TOK_EOF) {
        add_child(node, parse_statement());
    }

    while (current_token.type == TOK_KW_PERCHANCE) {
        consume_as_leaf(node); // consumes "perchance"
        if (!match_node(node, TOK_COMMA, "Comma (,) expected after 'perchance'.")) return node;
        add_child(node, parse_expression());
        if (!match_node(node, TOK_COMMA, "Comma (,) expected to open conditional or loop block.")) return node;

        while (current_token.type != TOK_KW_PERCHANCE &&
               current_token.type != TOK_KW_OTHERWISE &&
               current_token.type != TOK_KW_EXEUNT &&
               current_token.type != TOK_EOF) {
            add_child(node, parse_statement());
        }
    }

    if (current_token.type == TOK_KW_OTHERWISE) {
        consume_as_leaf(node); // consumes "otherwise"
        if (!match_node(node, TOK_COMMA, "Comma (,) expected to open conditional or loop block.")) return node;

        while (current_token.type != TOK_KW_EXEUNT &&
               current_token.type != TOK_EOF) {
            add_child(node, parse_statement());
        }
    }

    if (!match_node(node, TOK_KW_EXEUNT, "'exeunt.' expected to close block.")) return node;
    match_node(node, TOK_PERIOD, "Period (.) expected after 'exeunt'.");
    return node;
}

static ParseNode *parse_iterative_stmt(void) {
    ParseNode *node = create_node(N_ITERATIVE);
    if (current_token.type == TOK_KW_WHILST) {
        consume_as_leaf(node); // consumes "whilst"
        add_child(node, parse_expression());

        if (!match_node(node, TOK_COMMA, "Comma (,) expected to open conditional or loop block.")) return node;

        while (current_token.type != TOK_KW_EXEUNT &&
               current_token.type != TOK_EOF) {
            add_child(node, parse_statement());
        }

        if (!match_node(node, TOK_KW_EXEUNT, "'exeunt.' expected to close block.")) return node;
        match_node(node, TOK_PERIOD, "Period (.) expected after 'exeunt'.");
    } else if (current_token.type == TOK_KW_REPEAT) {
        consume_as_leaf(node); // consumes "repeat"

        if (!match_node(node, TOK_COMMA, "Comma (,) expected to open conditional or loop block.")) return node;

        while (current_token.type != TOK_KW_UNTIL && current_token.type != TOK_EOF) {
            add_child(node, parse_statement());
        }

        if (!match_node(node, TOK_KW_UNTIL, "Keyword 'until' expected to terminate repeat loop."))
        return node;
        add_child(node, parse_expression());
        match_node(node, TOK_PERIOD, "Period (.) expected to terminate statement.");
    }
    return node;
}


//expression grammar rules (lowest to highest precedence)

// Top-level expression
static ParseNode *parse_expression(void) {
    ParseNode *node = create_node(N_EXPRESSION);
    add_child(node, parse_or_expr());
    return node;
}

// Logical OR
static ParseNode *parse_or_expr(void) {
    ParseNode *node = create_node(N_OR);
    add_child(node, parse_and_expr());

    while (current_token.type == TOK_LOG_OR) {
        consume_as_leaf(node); // consumes OR
        add_child(node, parse_and_expr());
    }
    return node;
}

// Logical AND
static ParseNode *parse_and_expr(void) {
    ParseNode *node = create_node(N_AND);
    add_child(node, parse_rel_expr());

    while (current_token.type == TOK_LOG_AND) {
        consume_as_leaf(node); // consumes AND
        add_child(node, parse_rel_expr());
    }
    return node;
}

// Relational operators
static ParseNode *parse_rel_expr(void) {
    ParseNode *node = create_node(N_REL);
    add_child(node, parse_add_expr());

    while (current_token.type == TOK_REL_MATCHES      ||
           current_token.type == TOK_REL_BELIES       ||
           current_token.type == TOK_REL_GREATER_THAN ||
           current_token.type == TOK_REL_LESS_THAN    ||
           current_token.type == TOK_REL_AT_LEAST     ||
           current_token.type == TOK_REL_AT_MOST) {
        consume_as_leaf(node); // consumes relational operator
        add_child(node, parse_add_expr());
    }
    return node;
}

// Addition, subtraction
static ParseNode *parse_add_expr(void) {
    ParseNode *node = create_node(N_ADD);
    add_child(node, parse_mult_expr());

    while (current_token.type == TOK_OP_COMBINED ||
           current_token.type == TOK_OP_WITHOUT) {
        consume_as_leaf(node); // consumes operator
        add_child(node, parse_mult_expr());
    }
    return node;
}

// Multiplication, division, modulo
static ParseNode *parse_mult_expr(void) {
    ParseNode *node = create_node(N_MULT);
    add_child(node, parse_unary_expr());

    while (current_token.type == TOK_OP_MAGNIFIED ||
           current_token.type == TOK_OP_PARTED    ||
           current_token.type == TOK_OP_REMNANT   ||
           current_token.type == TOK_OP_GROUNDED  ||
           current_token.type == TOK_OP_VAULTED) {
        consume_as_leaf(node); // consumes operator
        add_child(node, parse_unary_expr());
    }
    return node;
}

// Unary operators
static ParseNode *parse_unary_expr(void) {
    ParseNode *node = create_node(N_UNARY);
    if (current_token.type == TOK_LOG_NAY) {
        consume_as_leaf(node); // consumes 'nay'
        add_child(node, parse_unary_expr());
    } else {
        add_child(node, parse_primary_expr());
    }
    return node;
}

// Operands (literals, identifiers, fraction, member access)
static ParseNode *parse_primary_expr(void) {
    ParseNode *node = create_node(N_PRIMARY);
    switch (current_token.type) {
        case TOK_IDENTIFIER:
        case TOK_TALE_LIT:
        case TOK_LETTER_LIT:
        case TOK_AYE:
        case TOK_NAUGHT:
            consume_as_leaf(node);
            break;

        case TOK_MEASURE_LIT:
            consume_as_leaf(node);

            if (current_token.type == TOK_KW_POINT) { // for fractions (3 point 14)
                consume_as_leaf(node);
                match_node(node, TOK_MEASURE_LIT, "Measure literal expected after 'point'.");
            }
            break;

        case TOK_KW_MEMBER: {
            ParseNode *mem = create_node(N_MEMBER);
            consume_as_leaf(mem); // consumes "member"
            add_child(mem, parse_expression());

            if (!match_node(mem, TOK_KW_OF, "Keyword 'of' expected in member access.")) {
                add_child(node, mem);
                return node;
            }
            match_node(mem, TOK_IDENTIFIER, "Identifier expected after 'of'.");
            add_child(node, mem);
            break;
        }

        default:
            printf("Syntax error on line %d near '%s': Valid expression expected.\n",
                   current_token.line,
                   current_token.type == TOK_EOF ? "<EOF>" : current_token.lexeme);
            error_count++;
            recovery_marker(node, N_ERROR_EXPR);
            panic_recover();
            break;
    }
    return node;
}
