const std = @import("std");
const assert = std.debug.assert;

const root_module = @import("root.zig");
const sema_module = root_module.sema;
const FmtTerminal = root_module.FmtTerminal;

/// Continuous location in the source code.
pub const Loc = packed struct {
    /// Starting byte index
    start: usize,
    /// Inclusive ending byte index
    end: usize,

    pub fn at(byte_index: usize) Loc {
        return Loc{
            .start = byte_index,
            .end = byte_index,
        };
    }

    pub fn init(start: usize, end: usize) Loc {
        std.debug.assert(start <= end);
        return Loc{
            .start = start,
            .end = end,
        };
    }

    pub fn slice_from(loc: Loc, source_code: []const u8) []const u8 {
        return source_code[loc.start..(loc.end + 1)];
    }
};

pub const Token = packed struct {
    loc: Loc,
    tag: Tag,

    pub const Tag = enum(u8) {
        @"+",
        @"+=",
        @"-",
        @"-=",
        @"*",
        @"*=",
        @"/",
        @"/=",
        @"%",
        @"%=",
        @"|",
        @"|=",
        @"~",
        @"~=",
        @"&",
        @"&=",

        //@"->",

        @"^",

        @"!",
        @"<",
        @">",
        @"<=",
        @">=",
        @"==",
        @"!=",
        kw_or,
        kw_and,

        @"(",
        @")",
        @"[",
        @"]",
        @"{",
        @"}",
        @".",
        @":",
        @";",
        @"=",
        @",",
        identifier,
        builtin_identifier,
        kw_fn,
        kw_const,
        kw_struct,
        kw_return,
        kw_union,
        kw_enum,
        kw_for,
        kw_while,
        kw_if,
        kw_do,
        kw_else,
        integer_literal,
        string_literal,
        invalid_token,
        eof,
    };
};

pub const keywords_by_lexeme = std.StaticStringMap(Token.Tag).initComptime(get_key_value_pairs: {
    const KV = struct { []const u8, Token.Tag };
    const fields = @typeInfo(Token.Tag).@"enum".fields;
    var buffer_for_kv_pairs: [fields.len]KV = undefined;
    var kv_pairs: []KV = &buffer_for_kv_pairs;
    kv_pairs.len = 0;
    for (fields) |field| {
        if (std.mem.cutPrefix(u8, field.name, "kw_")) |keyword| {
            kv_pairs.len += 1;
            kv_pairs[kv_pairs.len - 1] = KV{ keyword, @enumFromInt(field.value) };
        }
    }
    break :get_key_value_pairs kv_pairs;
});

pub fn get_keyword(lexeme: []const u8) ?Token.Tag {
    return keywords_by_lexeme.get(lexeme);
}

pub const Lexer = struct {
    source_code: []const u8,
    next_byte_index: usize = 0,

    pub fn next_token(self: *@This()) Token {
        const eof_token = Token{ .loc = .at(self.source_code.len), .tag = .eof };
        if (self.is_at_end()) return eof_token;

        var token_start = self.next_byte_index;

        const tag: Token.Tag = loop: switch (State.start) {
            .start => switch (self.advance_byte()) {
                ' ', '\t', '\n', '\r' => {
                    token_start = self.next_byte_index;
                    if (self.is_at_end()) return eof_token;
                    continue :loop State.start;
                },

                'A'...'Z', 'a'...'z', '_' => continue :loop .lexing_identifier_or_builtin_identifier,

                '0'...'9' => continue :loop .lexing_integer_literal,

                '"' => continue :loop .lexing_string_literal,

                '@' => continue :loop .@"saw_@",

                '/' => continue :loop .@"saw_/",
                '+' => continue :loop .@"saw_+",
                '-' => continue :loop .@"saw_-",
                '*' => continue :loop .@"saw_*",
                '%' => continue :loop .@"saw_%",
                '|' => continue :loop .@"saw_|",
                '&' => continue :loop .@"saw_&",
                '~' => continue :loop .@"saw_~",

                '!' => continue :loop .@"saw_!",
                '<' => continue :loop .@"saw_<",
                '>' => continue :loop .@"saw_>",
                '=' => continue :loop .@"saw_=",

                '(' => break :loop .@"(",
                ')' => break :loop .@")",
                '[' => break :loop .@"[",
                ']' => break :loop .@"]",
                '{' => break :loop .@"{",
                '}' => break :loop .@"}",

                '.' => break :loop .@".",
                ',' => break :loop .@",",
                ':' => break :loop .@":",
                ';' => break :loop .@";",

                '^' => break :loop .@"^",

                else => continue :loop .lexing_invalid_token,
            },

            .lexing_string_literal => {
                if (self.is_at_end()) break :loop .invalid_token;
                switch (self.advance_byte()) {
                    '"' => if (self.source_code[self.next_byte_index - 2] != '\\') {
                        break :loop .string_literal;
                    } else {
                        continue :loop .lexing_string_literal;
                    },
                    '\n' => break :loop .invalid_token,
                    else => continue :loop .lexing_string_literal,
                }
            },
            .lexing_identifier_or_builtin_identifier => {
                if (self.is_at_end()) {
                    const token_text = self.source_code[token_start..self.next_byte_index];
                    if (token_text[0] == '@') break :loop .builtin_identifier;
                    if (get_keyword(token_text)) |tag| break :loop tag;
                    break :loop .identifier;
                }
                switch (self.peek_byte()) {
                    '0'...'9', 'A'...'Z', 'a'...'z', '_' => {
                        _ = self.advance_byte();
                        continue :loop .lexing_identifier_or_builtin_identifier;
                    },
                    else => {
                        const token_text = self.source_code[token_start..self.next_byte_index];
                        if (token_text[0] == '@') break :loop .builtin_identifier;
                        if (get_keyword(token_text)) |tag| break :loop tag;
                        break :loop .identifier;
                    },
                }
            },
            .@"saw_+" => break :loop if (self.try_matching_byte('=')) .@"+=" else .@"+",
            .@"saw_*" => break :loop if (self.try_matching_byte('=')) .@"*=" else .@"*",
            .@"saw_%" => break :loop if (self.try_matching_byte('=')) .@"%=" else .@"%",
            .@"saw_|" => break :loop if (self.try_matching_byte('=')) .@"|=" else .@"|",
            .@"saw_&" => break :loop if (self.try_matching_byte('=')) .@"&=" else .@"&",
            .@"saw_~" => break :loop if (self.try_matching_byte('=')) .@"~=" else .@"~",
            .@"saw_!" => break :loop if (self.try_matching_byte('=')) .@"!=" else .@"!",
            .@"saw_<" => break :loop if (self.try_matching_byte('=')) .@"<=" else .@"<",
            .@"saw_>" => break :loop if (self.try_matching_byte('=')) .@">=" else .@">",
            .@"saw_=" => break :loop if (self.try_matching_byte('=')) .@"==" else .@"=",

            // TODO: token '->':
            .@"saw_-" => break :loop if (self.try_matching_byte('=')) .@"-=" else .@"-",
            .@"saw_/" => {
                if (self.is_at_end()) break :loop .@"/";
                switch (self.peek_byte()) {
                    '/' => {
                        _ = self.advance_byte();
                        continue :loop .lexing_comment;
                    },
                    '=' => {
                        _ = self.advance_byte();
                        break :loop .@"/=";
                    },
                    else => break :loop .@"/",
                }
            },

            .@"saw_@" => {
                if (self.is_at_end()) break :loop .invalid_token;
                switch (self.advance_byte()) {
                    'A'...'Z', 'a'...'z', '_' => continue :loop .lexing_identifier_or_builtin_identifier,
                    else => break :loop .invalid_token,
                }
            },

            .lexing_comment => {
                if (self.is_at_end()) return eof_token;
                switch (self.advance_byte()) {
                    '\n' => {
                        if (self.is_at_end()) return eof_token;
                        token_start = self.next_byte_index;
                        continue :loop .start;
                    },
                    else => {
                        if (self.is_at_end()) return eof_token;
                        continue :loop .lexing_comment;
                    },
                }
            },
            .lexing_integer_literal => {
                if (self.is_at_end()) break :loop .integer_literal;
                switch (self.peek_byte()) {
                    '0'...'9' => {
                        _ = self.advance_byte();
                        continue :loop .lexing_integer_literal;
                    },
                    else => break :loop .integer_literal,
                }
            },
            .lexing_invalid_token => {
                if (self.is_at_end()) break :loop .invalid_token;
                switch (self.advance_byte()) {
                    '\n' => break :loop .invalid_token,
                    else => continue :loop .lexing_invalid_token,
                }
            },
        };

        const token_end: usize = self.next_byte_index - 1;

        return Token{
            .tag = tag,
            .loc = .init(token_start, token_end),
        };
    }

    inline fn is_at_end(self: @This()) bool {
        return self.next_byte_index >= self.source_code.len;
    }
    fn peek_byte(self: @This()) u8 {
        std.debug.assert(!self.is_at_end());
        return self.source_code[self.next_byte_index];
    }
    fn try_matching_byte(self: *@This(), byte: u8) bool {
        if (self.is_at_end()) return false;
        if (self.peek_byte() == byte) {
            _ = self.advance_byte();
            return true;
        }
        return false;
    }
    fn advance_byte(self: *@This()) u8 {
        const byte = self.peek_byte();
        self.next_byte_index += 1;
        return byte;
    }

    pub const State = enum {
        start,
        lexing_comment,
        lexing_integer_literal,
        lexing_invalid_token,
        lexing_identifier_or_builtin_identifier,
        lexing_string_literal,
        @"saw_@",
        @"saw_+",
        @"saw_-",
        @"saw_*",
        @"saw_/",
        @"saw_%",
        @"saw_|",
        @"saw_&",
        @"saw_~",
        @"saw_!",
        @"saw_<",
        @"saw_>",
        @"saw_=",
    };
};

pub const Oom = std.mem.Allocator.Error;
pub const TokenizeError = error{
    too_many_tokens,
} || Oom;

pub fn tokenize(options: struct {
    gpa: std.mem.Allocator,
    source_code: []const u8,
}) TokenizeError![]Token {
    const gpa = options.gpa;
    const source_code = options.source_code;

    const estimated_tokens_count: usize = source_code.len / 3;
    var tokens = try std.ArrayList(Token).initCapacity(gpa, estimated_tokens_count);
    errdefer tokens.deinit(gpa);

    var lexer = Lexer{ .source_code = source_code };
    while (true) {
        if (tokens.items.len == TokenId.max_index) {
            return TokenizeError.too_many_tokens;
        }

        const token = lexer.next_token();
        try tokens.append(gpa, token);
        if (token.tag == .eof) break;

        // There should not be more tokens than ther are characters in the source code
        std.debug.assert(tokens.items.len <= source_code.len + 1); // +1 for eof
    }

    return try tokens.toOwnedSlice(gpa);
}

fn dump_tokens(w: *std.Io.Writer, tokens: []const Token) !void {
    try w.print("{d} tokens:\n", .{tokens.len});
    for (tokens, 0..) |token, index| {
        try w.print("{d:2} token: {s:5}, loc: {}\n", .{ index, @tagName(token.tag), token.loc });
    }
    try w.flush();
}

fn check_lexer(input: []const u8, expected: []const u8) !void {
    const gpa = std.testing.allocator;
    var tokens = std.ArrayList(Token).empty;
    defer tokens.deinit(gpa);

    var lexer = Lexer{ .source_code = input };
    while (true) {
        const token = lexer.next_token();
        try tokens.append(gpa, token);
        if (token.tag == .eof) break;
    }

    var allocating_writer = std.Io.Writer.Allocating.init(gpa);
    try dump_tokens(&allocating_writer.writer, tokens.items);
    defer allocating_writer.deinit();

    const actual: []const u8 = allocating_writer.written();

    try std.testing.expectEqualStrings(expected, actual);
}

test Lexer {
    try check_lexer("",
        \\1 tokens:
        \\ 0 token:   eof, loc: .{ .start = 0, .end = 0 }
        \\
    );
    try check_lexer("   ",
        \\1 tokens:
        \\ 0 token:   eof, loc: .{ .start = 3, .end = 3 }
        \\
    );
    try check_lexer("+",
        \\2 tokens:
        \\ 0 token:     +, loc: .{ .start = 0, .end = 0 }
        \\ 1 token:   eof, loc: .{ .start = 1, .end = 1 }
        \\
    );
    try check_lexer("1",
        \\2 tokens:
        \\ 0 token: integer_literal, loc: .{ .start = 0, .end = 0 }
        \\ 1 token:   eof, loc: .{ .start = 1, .end = 1 }
        \\
    );
    try check_lexer("20",
        \\2 tokens:
        \\ 0 token: integer_literal, loc: .{ .start = 0, .end = 1 }
        \\ 1 token:   eof, loc: .{ .start = 2, .end = 2 }
        \\
    );
    //               012345
    try check_lexer("30 + 10",
        \\4 tokens:
        \\ 0 token: integer_literal, loc: .{ .start = 0, .end = 1 }
        \\ 1 token:     +, loc: .{ .start = 3, .end = 3 }
        \\ 2 token: integer_literal, loc: .{ .start = 5, .end = 6 }
        \\ 3 token:   eof, loc: .{ .start = 7, .end = 7 }
        \\
    );
    //                012345678901234567
    try check_lexer("\n 1234567890*919-1",
        \\6 tokens:
        \\ 0 token: integer_literal, loc: .{ .start = 2, .end = 11 }
        \\ 1 token:     *, loc: .{ .start = 12, .end = 12 }
        \\ 2 token: integer_literal, loc: .{ .start = 13, .end = 15 }
        \\ 3 token:     -, loc: .{ .start = 16, .end = 16 }
        \\ 4 token: integer_literal, loc: .{ .start = 17, .end = 17 }
        \\ 5 token:   eof, loc: .{ .start = 18, .end = 18 }
        \\
    );
}

pub const TokenId = packed struct {
    index: IndexRepr,

    pub fn plus(token_id: TokenId, amount: IndexRepr) TokenId {
        return TokenId{ .index = token_id.index + amount };
    }
    pub fn minus(token_id: TokenId, amount: IndexRepr) TokenId {
        return TokenId{ .index = token_id.index - amount };
    }

    pub const IndexRepr = u32;
    pub const max_index = std.math.maxInt(IndexRepr);
};

pub const TokenSpan = packed struct {
    start: TokenId,
    /// The end is inclusive.
    end: TokenId,

    pub fn init(start: TokenId, end: TokenId) TokenSpan {
        std.debug.assert(start.index <= end.index);
        return TokenSpan{
            .start = start,
            .end = end,
        };
    }

    pub fn at(both_start_and_end: TokenId) TokenSpan {
        return TokenSpan{
            .start = both_start_and_end,
            .end = both_start_and_end,
        };
    }
};

pub const Coersion = enum {
    from_never,
    fn_to_fn_pointer,
};

pub const Ast = struct {
    source_code: []const u8,
    filepath: ?[]const u8,

    tokens: []const Token,

    root: *Node,

    pub fn get_token(self: Ast, id: TokenId) Token {
        return self.tokens[id.index];
    }

    pub fn loc_of(self: Ast, any: anytype) Loc {
        const T = @TypeOf(any);
        switch (T) {
            Loc => return any,
            Token => {
                const t: Token = any;
                return t.loc;
            },
            TokenId => {
                const token_id: TokenId = any;
                return self.get_token(token_id).loc;
            },
            TokenSpan => {
                const span: TokenSpan = any;
                const start_loc: Loc = self.loc_of(span.start);
                const end_loc: Loc = self.loc_of(span.end);
                return Loc.init(start_loc.start, end_loc.end);
            },
            *Node, *const Node => {
                const n: *const Node = any;
                return self.loc_of(n.span);
            },
            else => @compileError("Invalid type: " ++ @typeName(T)),
        }
    }

    pub inline fn text_at(self: Ast, any: anytype) []const u8 {
        const loc: Loc = self.loc_of(any);
        return loc.slice_from(self.source_code);
    }

    pub const Node = struct {
        span: TokenSpan,
        data: NodeData,

        type: ?*sema_module.Type = null,
        value_kind: sema_module.ValueKind = undefined,
        comptime_value: ?sema_module.ComptimeValue = null,

        pub fn init(span: TokenSpan, data: NodeData) Node {
            return .{ .data = data, .span = span };
        }
    };

    pub const NodeData = union(enum) {
        root: Root,

        // === Expressions ===
        integer_literal,
        string_literal,
        function_literal: *FunctionLiteral,
        struct_literal: StructLiteral,
        identifier: Identifier,
        binary_op: BinaryOp,
        unary_op: UnaryOp,
        function_call: FunctionCall,
        parentheses: struct { inner: *Node },
        field_access: FieldAccess,
        @"if": If,
        deref: struct {
            pointer_expr: *Node,
        },
        return_statement: Return,
        builtin_call: BuiltinCall,

        /// Either a type declaration `^i32` or an 'address-of' operator expression `^x`
        pointer_to: AddressOf,

        // === Statements ===
        declaration: Declaration,
        block: Block,
        assignment: Assignment,
        assign_arith_op: AssignArithOp,
        @"while": While,

        // === Types ===
        type_slice: TypeSlice,
        type_function_ptr: struct {
            /// Guaranteed to be `.function_header`
            header: *Node,
        },
        type_struct: Struct,

        // === Msc ===
        function_header: *FunctionHeader,
        parameter: Parameter,
        implicit_coersion: ImplicitCoersion,

        pub const Tag = std.meta.Tag(NodeData);
        pub inline fn tag(self: NodeData) Tag {
            return std.meta.activeTag(self);
        }
    };

    pub const ImplicitCoersion = struct {
        coersion: Coersion,
        from_expr: *Node,
    };

    pub const TypeSlice = struct {
        const_token: ?TokenId,
        child_type: *Node,
    };

    pub const While = struct {
        condition: *Node,
        body: *Node,
    };

    pub const If = struct {
        condition: *Node,
        then_value: *Node,
        else_value: ?*Node,
    };

    pub const AddressOf = struct {
        const_token: ?TokenId,
        child: *Node,
    };

    pub const StructLiteral = struct {
        type: *Node,
        initializers: []const Initializer,
    };
    pub const Initializer = struct {
        identifier: TokenId,
        rhs: *Node,
    };

    pub const Return = struct {
        return_value: ?*Node,
    };

    pub const Struct = struct {
        fields: []const Field,
    };

    pub const Field = struct {
        identifier: TokenId,
        type: *Node,
    };

    pub const FunctionHeader = struct {
        /// These are guaranteed to be `.parameter`
        params: []Node,
        return_type: ?*Node,
    };

    pub const FunctionLiteral = struct {
        /// Guaranteed to be `.function_header`
        header: *Node,
        body: *Node,
    };

    pub const Root = struct {
        /// Guaranteed to be a slice of `.declaration`
        declarations: []Node,
    };

    pub const Block = struct {
        statements: []Node,
        is_last_statement_value_of_block: bool,
        pub fn value_statement(block: Block) ?*Node {
            if (!block.is_last_statement_value_of_block) return null;
            assert(block.statements.len > 0);
            return &block.statements[block.statements.len - 1];
        }
        pub fn non_value_statements(block: Block) []Node {
            var end_index: usize = block.statements.len;
            if (block.is_last_statement_value_of_block) {
                assert(block.statements.len > 0);
                end_index -= 1;
            }
            return block.statements[0..end_index];
        }
    };

    pub const Parameter = struct {
        identifier: ?TokenId,
        type: *Node,
        symbol_data: ?*sema_module.SymbolData = null,
    };

    pub const AssignArithOp = struct {
        lhs: *Node,
        rhs: *Node,
        kind: BinaryOpKind,
        op_token: TokenId,
    };

    pub const Assignment = struct {
        dest: *Node,
        token_equals: TokenId,
        src: *Node,
    };

    pub const Identifier = struct {
        /// Gets filled during the semantic analysis
        symbol_data: ?*sema_module.SymbolData = null,
    };

    pub const Declaration = struct {
        identifier: TokenId,
        kind: Kind,
        inital_value: ?*Node,
        explicit_type: ?*Node,

        /// Gets filled during the semantic analysis
        symbol_data: ?*sema_module.SymbolData = null,

        pub const Kind = enum(u1) { compiletime, runtime };
    };

    pub const BuiltinCall = struct {
        /// Guaranteed to have the tag '.builtin_identifier'
        builtin_identifier: TokenId,
        args: []Node,
        resolved_sema_function: sema_module.BuiltinFunction = undefined,
    };

    pub const FunctionCall = struct {
        function: *Node,
        args: []Node,
    };

    pub const FieldAccess = struct {
        lhs: *Node,
        field: TokenId,
    };

    pub const UnaryOp = struct {
        operand: *Node,
        kind: UnaryOpKind,
    };

    pub const UnaryOpKind = enum(u8) {
        plus,
        minus,
        logic_not,
        bit_negate,
    };

    pub const BinaryOp = struct {
        lhs: *Node,
        rhs: *Node,
        kind: BinaryOpKind,
    };

    pub const BinaryOpKind = enum(u8) {
        add,
        sub,
        mul,
        div,
        mod,
        bit_and,
        bit_or,
        bit_xor,

        cmp_lt,
        cmp_gt,
        cmp_eq,
        cmp_neq,
        cmp_lteq,
        cmp_gteq,

        logic_and,
        logic_or,

        /// Example: `arr[idx]`
        /// - `lhs` is `arr`
        /// - `rhs` is `idx`
        array_access,
    };
};

const AstPrinter = struct {
    sema: ?*sema_module.Sema,
    ast: Ast,
    out: FmtTerminal,
    gpa: std.mem.Allocator,
    prefix: std.ArrayList(u8),
};

pub fn print_ast(
    gpa: std.mem.Allocator,
    terminal: std.Io.Terminal,
    ast: Ast,
    sema: ?*sema_module.Sema,
) !void {
    var printer = AstPrinter{
        .sema = sema,
        .ast = ast,
        .out = FmtTerminal.from_std_terminal(terminal),
        .gpa = gpa,
        .prefix = try std.ArrayList(u8).initCapacity(gpa, 100),
    };
    defer printer.prefix.deinit(gpa);

    for (ast.root.data.root.declarations) |*node| {
        try print_node(&printer, node);
        std.debug.assert(printer.prefix.items.len == 0);
    }
    try terminal.writer.flush();
}

fn print_symbol_data(
    printer: *AstPrinter,
    symbol_data: *sema_module.SymbolData,
) !void {
    const out = printer.out;
    const sema = printer.sema orelse return;

    try out.print("{DIM}{BLUE}[{RESET}", .{});
    try out.print("{BOLD}{BLUE}{f}{RESET}", .{sema.fmt_type(symbol_data.type)});

    if (symbol_data.comptime_value) |comptime_value| {
        try out.print("{DIM}{BLUE}|{RESET}", .{});
        try out.print("{BOLD}{BLUE}", .{});
        try print_comptime_value(printer, comptime_value);
        try out.print("{RESET}", .{});
    }

    if (symbol_data.declaration_node) |declaration_node| {
        try out.print("{DIM}{BLUE}|{RESET}", .{});
        try out.print("{BOLD}{BLUE}", .{});
        switch (declaration_node.data) {
            .declaration => |declaration| switch (declaration.kind) {
                .runtime => try out.print("var", .{}),
                .compiletime => try out.print("val", .{}),
            },
            .parameter => try out.print("param", .{}),
            else => unreachable,
        }
        try out.print("{RESET}", .{});
    } else {
        try out.print("{DIM}{BLUE}|{RESET}", .{});
        try out.print("{BOLD}{BLUE}", .{});
        try out.print("builtin", .{});
        try out.print("{RESET}", .{});
    }

    try out.print("{DIM}{BLUE}]{RESET}", .{});
}

fn print_node(printer: *AstPrinter, node: *Ast.Node) !void {
    const out = printer.out;
    const ast = printer.ast;
    const main_color = std.Io.Terminal.Color.magenta;

    // Print the location and the tag
    try print_location(printer, ast.loc_of(node));

    if (printer.sema) |sema| if (node.type) |typ| {
        try out.print("{DIM}{BLUE}[{RESET}", .{});
        try out.print("{BOLD}{BLUE}{f}{RESET}", .{sema.fmt_type(typ)});
        if (node.comptime_value) |comptime_value| {
            try out.print("{DIM}{BLUE}|{RESET}", .{});
            try out.print("{BOLD}{BLUE}", .{});
            try print_comptime_value(printer, comptime_value);
            try out.print("{RESET}", .{});
        }
        try out.print("{DIM}{BLUE}]{RESET}", .{});
    };

    try out.print(" {BOLD}{%}{t}{RESET}", .{ main_color, node.data.tag() });

    print_node_data: switch (node.data) {
        .root => {
            // TODO: change printing so we handle printing of all the nodes here
            try out.print("(root)", .{});
        },
        .implicit_coersion => |info| {
            try out.print("({%}{BOLD}{t}{RESET})\n", .{ main_color, info.coersion });
            const ch = try start_child(printer, .last, "of", .{});
            defer ch.end_child();
            try print_node(printer, info.from_expr);
        },
        .type_slice => |info| {
            // ('const')
            if (info.const_token) |const_token| {
                try out.print(" ('{GREEN}{s}{RESET}')", .{ast.text_at(const_token)});
            }
            try out.print("\n", .{});
            const ch = try start_child(printer, .last, "of", .{});
            defer ch.end_child();
            try print_node(printer, info.child_type);
        },
        .@"if" => |info| {
            try out.print("\n", .{});
            {
                const ch = try start_child(printer, .non_last, "cond", .{});
                defer ch.end_child();
                try print_node(printer, info.condition);
            }
            {
                const ch = try start_child(printer, .is_last(info.else_value == null), "then", .{});
                defer ch.end_child();
                try print_node(printer, info.then_value);
            }
            if (info.else_value) |else_value| {
                const ch = try start_child(printer, .last, "else", .{});
                defer ch.end_child();
                try print_node(printer, else_value);
            }
        },
        .@"while" => |info| {
            try out.print("\n", .{});
            {
                const ch = try start_child(printer, .non_last, "cond", .{});
                defer ch.end_child();
                try print_node(printer, info.condition);
            }
            {
                const ch = try start_child(printer, .last, "body", .{});
                defer ch.end_child();
                try print_node(printer, info.body);
            }
        },
        .pointer_to => |info| {
            // ('const')
            if (info.const_token) |const_token| {
                try out.print(" ('{GREEN}{s}{RESET}')", .{ast.text_at(const_token)});
            }
            try out.print("\n", .{});
            const ch = try start_child(printer, .last, "to", .{});
            defer ch.end_child();
            try print_node(printer, info.child);
        },
        .deref => |info| {
            try out.print("\n", .{});
            const ch = try start_child(printer, .last, "of", .{});
            defer ch.end_child();
            try print_node(printer, info.pointer_expr);
        },
        .assignment => |info| {
            try out.print("\n", .{});
            {
                const ch = try start_child(printer, .non_last, "dest", .{});
                defer ch.end_child();
                try print_node(printer, info.dest);
            }
            {
                const ch = try start_child(printer, .last, "src", .{});
                defer ch.end_child();
                try print_node(printer, info.src);
            }
        },
        .assign_arith_op => |info| {
            const op_text = ast.text_at(info.op_token);
            try out.print("({BOLD}{%}{t}{RESET}) '{GREEN}{s}{RESET}'\n", .{ main_color, info.kind, op_text });
            {
                const ch = try start_child(printer, .non_last, "lhs", .{});
                defer ch.end_child();
                try print_node(printer, info.lhs);
            }
            {
                const ch = try start_child(printer, .last, "rhs", .{});
                defer ch.end_child();
                try print_node(printer, info.rhs);
            }
        },
        .return_statement => |info| {
            try out.print("\n", .{});
            if (info.return_value) |return_value| {
                const ch = try start_child(printer, .last, "expr", .{});
                defer ch.end_child();
                try print_node(printer, return_value);
            }
        },
        // '42'
        .integer_literal => try out.print(" '{GREEN}{s}{RESET}'\n", .{ast.text_at(node)}),
        // '"hello :)"'
        .string_literal => try out.print(" '{GREEN}{s}{RESET}'\n", .{ast.text_at(node)}),
        // 'someVariable'
        .identifier => |identifier| {
            try out.print(" '{GREEN}{s}{RESET}'", .{ast.text_at(node)});
            if (identifier.symbol_data) |symbol_data| {
                try out.print(" ", .{});
                try print_symbol_data(printer, symbol_data);
            }
            try out.print("\n", .{});
        },

        .function_call => |info| {
            const args: []Ast.Node = info.args;
            try out.print(" {d} argument{s}", .{ args.len, if (args.len == 1) "" else "s" });
            try out.print("\n", .{});

            {
                const ch = try start_child(printer, .is_last(args.len == 0), "fn", .{});
                defer ch.end_child();
                try print_node(printer, info.function);
            }

            for (args, 0..) |*arg, index| {
                const ch = try start_child(printer, .is_last(index + 1 == args.len), "arg{d}", .{index});
                defer ch.end_child();
                try print_node(printer, arg);
            }
        },
        .builtin_call => |builtin_call| {
            assert(ast.get_token(builtin_call.builtin_identifier).tag == .builtin_identifier);
            try out.print(" to '{GREEN}{s}{RESET}'\n", .{ast.text_at(builtin_call.builtin_identifier)});
            for (builtin_call.args, 0..) |*arg, index| {
                const ch = try start_child(printer, .is_last(index + 1 == builtin_call.args.len), "arg{d}", .{index});
                defer ch.end_child();
                try print_node(printer, arg);
            }
        },
        .field_access => |info| {
            // of 'fieldName'
            try out.print(" of '{GREEN}{s}{RESET}'\n", .{ast.text_at(info.field)});
            const ch = try start_child(printer, .last, "in", .{});
            defer ch.end_child();
            try print_node(printer, info.lhs);
        },
        .binary_op => |info| {
            // (add)
            try out.print("({BOLD}{%}{t}{RESET})\n", .{ main_color, info.kind });

            {
                const ch = try start_child(printer, .non_last, "{s}", .{if (info.kind == .array_access) "arr" else "lhs"});
                defer ch.end_child();
                try print_node(printer, info.lhs);
            }
            {
                const ch = try start_child(printer, .last, "{s}", .{if (info.kind == .array_access) "idx" else "rhs"});
                defer ch.end_child();
                try print_node(printer, info.rhs);
            }
        },
        .unary_op => |info| {
            // (minus)
            try out.print("({BOLD}{%}{t}{RESET})\n", .{ main_color, info.kind });
            const ch = try start_child(printer, .last, "in", .{});
            defer ch.end_child();
            try print_node(printer, info.operand);
        },
        .parentheses => |info| {
            try out.print("\n", .{});
            const ch = try start_child(printer, .last, "in", .{});
            defer ch.end_child();
            try print_node(printer, info.inner);
        },
        .declaration => |info| {
            try out.print("({BOLD}{%}{t}{RESET})", .{ main_color, info.kind });
            try out.print(" of '{GREEN}{s}{RESET}'", .{ast.text_at(info.identifier)});

            if (info.symbol_data) |symbol_data| {
                try out.print(" ", .{});
                try print_symbol_data(printer, symbol_data);
            }

            try out.print("\n", .{});

            {
                const ch = try start_child(printer, .non_last, "type", .{});
                defer ch.end_child();

                if (info.explicit_type) |explicit_type_node| {
                    try print_node(printer, explicit_type_node);
                } else {
                    try out.print("(not specified){RESET}\n", .{});
                }
            }

            {
                const ch = try start_child(printer, .last, "init", .{});
                defer ch.end_child();
                if (info.inital_value) |initial_value_node| {
                    try print_node(printer, initial_value_node);
                } else {
                    try out.print("(not specified){RESET}\n", .{});
                }
            }
        },
        .function_literal => |info| {
            try out.print("\n", .{});
            {
                const ch = try start_child(printer, .non_last, "header", .{});
                defer ch.end_child();
                try print_node(printer, info.header);
            }
            {
                const ch = try start_child(printer, .last, "body", .{});
                defer ch.end_child();
                try print_node(printer, info.body);
            }
        },
        .struct_literal => |info| {
            try out.print(" with {d} field{s}\n", .{ info.initializers.len, if (info.initializers.len == 1) "" else "s" });
            {
                const ch = try start_child(printer, .is_last(info.initializers.len == 0), "type", .{});
                defer ch.end_child();
                try print_node(printer, info.type);
            }

            for (info.initializers, 0..) |initializer, index| {
                const ch_f = try start_child(printer, .is_last(index + 1 == info.initializers.len), "field{d}", .{index});
                defer ch_f.end_child();
                try print_location(printer, ast.loc_of(initializer.identifier));
                try out.print(" '{GREEN}{s}{RESET}'\n", .{ast.text_at(initializer.identifier)});

                const ch_r = try start_child(printer, .last, "init", .{});
                defer ch_r.end_child();
                try print_node(printer, initializer.rhs);
            }
        },
        .block => |info| {
            const statements = info.statements;
            try out.print(
                "{s} with {d} statement{s}",
                .{
                    if (info.is_last_statement_value_of_block) " (expr)" else "",
                    statements.len,
                    if (statements.len == 1) "" else "s",
                },
            );

            if (statements.len != 0) {
                try out.print(":\n", .{});
                for (statements, 0..) |*statement, index| {
                    const ch = try start_child(printer, .is_last(index + 1 == statements.len), "{d}", .{index});
                    defer ch.end_child();
                    try print_node(printer, statement);
                }
            } else {
                try out.print("\n", .{});
            }
        },
        .type_struct => |info| {
            const fields = info.fields;

            try out.print(" with {d} field{s}\n", .{ fields.len, if (fields.len == 1) "" else "s" });
            for (fields, 0..) |field, index| {
                const f = try start_child(printer, .is_last(index + 1 == fields.len), "field{d}", .{index});
                defer f.end_child();

                try print_location(printer, ast.loc_of(field.identifier));
                try out.print(" '{GREEN}{s}{RESET}'\n", .{ast.text_at(field.identifier)});

                const ty = try start_child(printer, .last, "type", .{});
                defer ty.end_child();

                try print_node(printer, field.type);
            }
        },
        .type_function_ptr => |info| {
            continue :print_node_data info.header.data;
        },
        .function_header => |info| {
            const params = info.params;
            try out.print(" {d} param{s}", .{ params.len, if (params.len == 1) "" else "s" });

            if (params.len != 0) {
                try out.print(":\n", .{});
                for (params, 0..) |*param, index| {
                    const ch = try start_child(printer, .non_last, "param{d}", .{index});
                    defer ch.end_child();
                    try print_node(printer, param);
                }
            } else {
                try out.print("\n", .{});
            }

            const ch = try start_child(printer, .last, "return_type", .{});
            defer ch.end_child();

            if (info.return_type) |return_type| {
                try print_node(printer, return_type);
            } else {
                try out.print("implicit {%}{BOLD}void{RESET}\n", .{main_color});
            }
        },
        .parameter => |info| {
            // 'someVariable'
            if (info.identifier) |identifier| {
                try out.print(" '{GREEN}{s}{RESET}'\n", .{ast.text_at(identifier)});
            } else {
                try out.print(" (no identifier)\n", .{});
            }

            if (info.symbol_data) |symbol_data| {
                try out.print(" ", .{});
                try print_symbol_data(printer, symbol_data);
            }

            const ch = try start_child(printer, .last, "type", .{});
            defer ch.end_child();

            try print_node(printer, info.type);
        },
    }
}

fn print_comptime_value(printer: *AstPrinter, comptime_value: sema_module.ComptimeValue) !void {
    switch (comptime_value) {
        .function => |fn_id| {
            const sema = printer.sema.?;
            const fn_def = sema.get_fn(fn_id);
            if (fn_def.name) |name| {
                try printer.out.print("fn @{s}", .{sema.get_symbol_text(name)});
            } else {
                try printer.out.print("fn @anon{d}", .{fn_def.id.index});
            }
        },
        .integer => |value| try printer.out.print("{d}", .{value}),
        .type => |typ| try printer.out.print("{f}", .{printer.sema.?.fmt_type(typ)}),
        .boolean => |value| try printer.out.print("{s}", .{if (value) "true" else "false"}),
        .void => try printer.out.print("{{}}", .{}),
    }
}

fn print_location(printer: *AstPrinter, loc: Loc) !void {
    // PERF: The `calculate_line_info` uses O(source_code.len) search.
    // It will be fine for small inputs, but for larger, it could be a problem.
    // NOTE: In such case, precalculate line beginnings and use a binary-search.
    const start = Reporter.calculate_line_info(printer.ast.source_code, loc.start);
    const end = Reporter.calculate_line_info(printer.ast.source_code, loc.end);
    try printer.out.print("{DIM}[{d}:{d}-{d}:{d}]{RESET}", .{ start.line, start.column, end.line, end.column });
}

const LastStatus = enum {
    last,
    non_last,
    pub fn is_last(l: bool) @This() {
        return if (l) .last else .non_last;
    }
};

fn print_prefix(printer: *AstPrinter) !void {
    try printer.out.print("{s}", .{printer.prefix.items});
}

fn start_child(
    printer: *AstPrinter,
    last: LastStatus,
    comptime fmt: []const u8,
    args: anytype,
) !PrintChild {
    try print_prefix(printer);

    const length_before = printer.prefix.items.len;
    switch (last) {
        .last => {
            const full_fmt = "└─" ++ fmt ++ ": ";
            try printer.out.print(full_fmt, args);

            const byte_count = std.fmt.count(full_fmt, args);
            const spaces_count = byte_count + ("  ".len) - ("└─".len);
            try printer.prefix.appendNTimes(printer.gpa, ' ', spaces_count);
        },
        .non_last => {
            const full_fmt = "├─" ++ fmt ++ ": ";
            try printer.out.print(full_fmt, args);

            const byte_count = std.fmt.count(full_fmt, args);
            const spaces_count = byte_count + ("  ".len) - ("├─".len) - 1; // `-1` for the `│` character
            try printer.prefix.appendSlice(printer.gpa, "│");
            try printer.prefix.appendNTimes(printer.gpa, ' ', spaces_count);
        },
    }
    return PrintChild{ .prefix = &printer.prefix, .original_length = length_before };
}

const PrintChild = struct {
    prefix: *std.ArrayList(u8),
    original_length: usize,

    pub fn end_child(self: PrintChild) void {
        self.prefix.items.len = self.original_length;
    }
};

pub const Reporter = struct {
    source_code: []const u8,
    filepath: ?[]const u8,
    terminal: std.Io.Terminal,

    pub fn info(self: *Reporter, where: Where, comptime fmt: []const u8, args: anytype) void {
        self.report(.info, where, fmt, args);
    }
    pub fn help(self: *Reporter, where: Where, comptime fmt: []const u8, args: anytype) void {
        self.report(.help, where, fmt, args);
    }
    pub fn warn(self: *Reporter, where: Where, comptime fmt: []const u8, args: anytype) void {
        self.report(.warn, where, fmt, args);
    }
    pub fn err(self: *Reporter, where: Where, comptime fmt: []const u8, args: anytype) void {
        self.report(.err, where, fmt, args);
    }
    pub fn report(self: *Reporter, level: Level, where: Where, comptime fmt: []const u8, args: anytype) void {
        // Diagnostics are best-effort: a broken stderr must not take down the compiler.
        self.emit(level, where, fmt, args) catch {};
        self.terminal.writer.flush() catch {};
    }

    pub const Level = enum {
        info,
        help,
        warn,
        err,

        fn name(l: Level) []const u8 {
            return switch (l) {
                .info => "INFO",
                .help => "HELP",
                .warn => "WARN",
                .err => "ERROR",
            };
        }

        fn color(l: Level) std.Io.Terminal.Color {
            return switch (l) {
                .info => .bright_blue,
                .help => .bright_cyan,
                .warn => .bright_yellow,
                .err => .bright_red,
            };
        }
    };

    pub const Where = union(enum) {
        no_location,
        file_scope,
        location: Loc,

        pub fn loc(l: Loc) Where {
            return .{ .location = l };
        }
    };

    fn emit(
        self: *Reporter,
        level: Level,
        where: Where,
        comptime fmt: []const u8,
        args: anytype,
    ) !void {
        const t = &self.terminal;
        const w = self.terminal.writer;
        const path = self.filepath orelse "<source>";
        const src = self.source_code;

        const maybe_loc: ?Loc = switch (where) {
            .location => |loc| loc,
            .no_location, .file_scope => null,
        };
        const start = if (maybe_loc) |loc| @min(loc.start, src.len) else 0;
        const line_info = calculate_line_info(src, start);

        // `[ERROR at path/to/source/code.ree:12:15]`
        try t.setColor(.bold);
        try w.writeByte('[');
        try t.setColor(level.color());
        try w.writeAll(level.name());
        try t.setColor(.reset);
        try t.setColor(.bold);
        switch (where) {
            .no_location => {},
            .file_scope => try w.print(" at {s}", .{path}),
            .location => try w.print(" at {s}:{d}:{d}", .{ path, line_info.line, line_info.column }),
        }
        try w.writeAll("]");
        try t.setColor(.reset);
        try w.writeByte('\n');

        // `The error message for the programmer.`
        try w.print(fmt, args);
        try w.writeByte('\n');

        const l = maybe_loc orelse return;

        var num_buf: [512]u8 = undefined;
        comptime std.debug.assert(num_buf.len > std.fmt.count("{d}", .{std.math.maxInt(usize)}));
        const num = std.fmt.bufPrint(&num_buf, "{d}", .{line_info.line}) catch unreachable;
        // ` 2 |`, ` 12 |`: one space on each side of the line number.
        const gutter = num.len + 2;

        var line_text = src[line_info.start..line_info.end];
        if (line_text.len > 0 and line_text[line_text.len - 1] == '\r') line_text.len -= 1;

        // `end` is inclusive; clamp a multi-line span to the end of this line.
        const span_end = @min(@max(l.end +| 1, start + 1), line_info.end);
        const width = @max(span_end -| start, 1);

        // Highlighted slice of the source line (may be empty, e.g. at end of line).
        const hl_start = @min(start - line_info.start, line_text.len);
        const hl_end = @max(@min(span_end - line_info.start, line_text.len), hl_start);

        // `   |`
        try t.setColor(.dim);
        try pad(w, gutter);
        try w.writeAll("|\n");

        // ` 2 |  oh(this) is = bad;`  (with `this` colored + bold)
        try w.writeByte(' ');
        try w.writeAll(num);
        try w.writeAll(" | ");
        try t.setColor(.reset);
        try w.writeAll(line_text[0..hl_start]);
        try t.setColor(.bold);
        try t.setColor(level.color());
        try w.writeAll(line_text[hl_start..hl_end]);
        try t.setColor(.reset);
        try w.writeAll(line_text[hl_end..]);
        try w.writeByte('\n');

        // `   |      ^^^^`
        try t.setColor(.dim);
        try pad(w, gutter);
        try w.writeAll("| ");
        try t.setColor(.reset);
        // Copy tabs verbatim so the carets line up with a tab-indented line.
        for (src[line_info.start..start]) |c| try w.writeByte(if (c == '\t') '\t' else ' ');

        try t.setColor(.dim);
        try t.setColor(level.color());
        for (0..width) |_| try w.writeByte('^');
        try t.setColor(.reset);
        try w.writeByte('\n');
    }

    const LineInfo = struct {
        /// 1-based
        line: usize,
        /// 1-based, in bytes
        column: usize,
        /// Byte index of the first character of the line
        start: usize,
        /// Byte index one past the last character, excluding the newline
        end: usize,
    };

    fn calculate_line_info(source: []const u8, index: usize) LineInfo {
        var line: usize = 1;
        var line_start: usize = 0;
        for (source[0..index], 0..) |c, i| {
            if (c == '\n') {
                line += 1;
                line_start = i + 1;
            }
        }
        var line_end = line_start;
        while (line_end < source.len and source[line_end] != '\n') line_end += 1;
        return .{
            .line = line,
            .column = index - line_start + 1,
            .start = line_start,
            .end = line_end,
        };
    }

    fn pad(w: *std.Io.Writer, n: usize) !void {
        for (0..n) |_| try w.writeByte(' ');
    }
};

pub const TokenWithId = packed struct {
    loc: Loc,
    tag: Token.Tag,
    id: TokenId,

    pub fn init(token: Token, id: TokenId) TokenWithId {
        return TokenWithId{
            .loc = token.loc,
            .tag = token.tag,
            .id = id,
        };
    }

    pub fn span(self: TokenWithId) TokenSpan {
        return .at(self.id);
    }

    pub fn as_token(self: TokenWithId) Token {
        return Token{
            .loc = self.loc,
            .tag = self.tag,
        };
    }
};

pub const ParseError = error{
    invalid_syntax,
} || Oom;

pub const Parser = struct {
    reporter: *Reporter,
    arena: std.mem.Allocator,
    tokens: []const Token,
    next_token_id: TokenId,
    nodes: std.ArrayList(Ast.Node),
    is_parsing_return_type: bool = false,

    pub fn parse(self: *Parser) ParseError!Ast {
        var root_declarations = std.ArrayList(Ast.Node).empty;

        while (self.peek_token().tag != .eof) {
            const decl: Ast.Node = self.parse_declaration() catch |err| switch (err) {
                Reported.already_reported => return ParseError.invalid_syntax,
                Oom.OutOfMemory => return Oom.OutOfMemory,
            };
            try root_declarations.append(self.arena, decl);
            _ = self.try_matching_token(.@";");
        }
        std.debug.assert(self.advance_token().tag == .eof);

        const finalized_roots: []Ast.Node = try root_declarations.toOwnedSlice(self.arena);
        const span = if (finalized_roots.len == 0)
            TokenSpan.at(TokenId{ .index = 0 })
        else
            span_surrounding(finalized_roots[0], finalized_roots[finalized_roots.len - 1]);

        return Ast{
            .source_code = self.reporter.source_code,
            .filepath = self.reporter.filepath,
            .tokens = self.tokens,
            .root = try self.box(.init(span, .{ .root = .{ .declarations = finalized_roots } })),
        };
    }

    const Reported = error{already_reported};
    const InnerError = Oom || Reported;

    /// ```
    ///
    /// Identifier (':' Type)? '=' Expression
    ///
    ///     or
    ///
    /// Identifier ':' Type
    ///
    ///     if the next token is ';' (which does not get consumed)
    ///
    /// ```
    /// Note that `Type` is the same as `Expression`
    fn parse_declaration(self: *Parser) InnerError!Ast.Node {
        const identifier_token = self.try_matching_token(.identifier) orelse {
            self.reporter.err(.loc(self.loc_of(self.next_token_id)), "Expected a declaration in the form of 'identifier : type = ...', got '{t}'.", .{self.peek_token().tag});
            return InnerError.already_reported;
        };

        const colon_token = try self.advance_token_expect(.@":");

        var type_annotation: ?Ast.Node = null;
        var end_token = colon_token.id;

        if (self.peek_token().tag != .@":" and //
            self.peek_token().tag != .@"=" and //
            self.peek_token().tag != .@";" //
        ) {
            type_annotation = try self.parse_expression(.{ .min_bp = 0 });
            end_token = type_annotation.?.span.end;
        }

        var expect_init_expression = true;
        const declaration_kind: Ast.Declaration.Kind = sw: switch (self.advance_token().tag) {
            .@":" => .compiletime,
            .@"=" => .runtime,
            .@";" => {
                if (type_annotation != null) {
                    // Accept also the form `Identifier ':' Type` when the next token is a ';'
                    self.unget_token(); // don't consume the ';'
                    expect_init_expression = false;
                    break :sw .runtime;
                }
                self.reporter.err(.loc(self.loc_of(self.previous_token())), "Expected either a ':' or a '=' after a variable declaration, got ';'.", .{});
                self.reporter.help(.no_location, "If you want to not initialize the variable, please specify the type explicitely.", .{});
                return InnerError.already_reported;
            },
            else => |unexpected_token_tag| {
                self.reporter.err(
                    .loc(self.loc_of(self.previous_token())),
                    "Expected either a ':' or a '=' after a type annotation, found: '{t}'",
                    .{unexpected_token_tag},
                );
                return InnerError.already_reported;
            },
        };

        var init_expression: ?Ast.Node = null;
        if (expect_init_expression) {
            init_expression = try self.parse_expression(.{ .min_bp = 0 });
            end_token = init_expression.?.span.end;
        }

        return Ast.Node.init(
            span_surrounding(identifier_token, end_token),
            .{ .declaration = Ast.Declaration{
                .explicit_type = try self.box_optional(type_annotation),
                .identifier = identifier_token.id,
                .inital_value = try self.box_optional(init_expression),
                .kind = declaration_kind,
            } },
        );
    }

    fn parse_function_header(self: *Parser, options: struct { min_bp: BindingPower }) InnerError!Ast.Node {
        const fn_token = try self.advance_token_expect(.kw_fn);
        const params: []Ast.Node = try self.parse_parameter_list();

        var header_end_token = self.previous_token().id;
        var maybe_return_type: ?Ast.Node = null;

        var expecting_explicit_return_type: bool = false;
        if (self.peek_token().tag == .@"^") expecting_explicit_return_type = true;
        if (self.peek_token().tag == .@"[") expecting_explicit_return_type = true;
        if (self.peek_token().tag == .@"(") expecting_explicit_return_type = true;
        if (self.peek_token().tag == .kw_fn) expecting_explicit_return_type = true;
        if (self.peek_token().tag == .identifier) expecting_explicit_return_type = true;
        if (self.peek_token().tag == .builtin_identifier) expecting_explicit_return_type = true;

        if (expecting_explicit_return_type) {
            const was_parsing_return_type = self.is_parsing_return_type;
            defer self.is_parsing_return_type = was_parsing_return_type;
            self.is_parsing_return_type = true;
            //
            const return_type = self.parse_expression(.{ .min_bp = options.min_bp }) catch |err| {
                if (err == Reported.already_reported) {
                    const span = span_surrounding(fn_token, header_end_token);
                    self.reporter.info(.loc(self.loc_of(span)), "Error occured while trying to parse the return type for this function:", .{});
                }
                return err;
            };
            header_end_token = span_of(return_type).end;
            maybe_return_type = return_type;
        }

        const header_data = try self.arena.create(Ast.FunctionHeader);
        header_data.* = Ast.FunctionHeader{ .params = params, .return_type = try self.box_optional(maybe_return_type) };

        return Ast.Node.init(
            span_surrounding(fn_token, header_end_token),
            .{ .function_header = header_data },
        );
    }

    ///```
    /// '('  (     ( Identifier ':' )? Expr     ),*  ','? ')'
    ///```
    fn parse_parameter_list(self: *Parser) InnerError![]Ast.Node {
        var params = std.ArrayList(Ast.Node).empty;
        defer params.deinit(self.arena);

        _ = try self.advance_token_expect(.@"(");

        var first_iter: bool = true;
        while (self.peek_token().tag != .@")") : (first_iter = false) {
            if (!first_iter) {
                _ = try self.advance_token_expect(.@",");
                if (self.peek_token().tag == .@")") break; // Trailing comma detected
            }

            var identifier_token: ?TokenId = null;
            if (self.try_matching_tokens(&.{ .identifier, .@":" })) {
                identifier_token = self.next_token_id.minus(2);
            }

            const type_expr: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });

            const param = Ast.Node.init(span_surrounding_optional_start(identifier_token, type_expr), .{
                .parameter = Ast.Parameter{ .identifier = identifier_token, .type = try self.box(type_expr) },
            });
            try params.append(self.arena, param);
        }
        std.debug.assert(self.advance_token().tag == .@")");

        return try params.toOwnedSlice(self.arena);
    }

    fn parse_maybe_decl_statement(self: *Parser) InnerError!Ast.Node {
        const declaration_tokens: []const Token.Tag = &.{ .identifier, .@":" };
        if (self.try_matching_tokens(declaration_tokens)) {
            self.unget_tokens(declaration_tokens.len);
            return self.parse_declaration();
        }
        return self.parse_non_decl_statement();
    }

    /// ```
    ///     Expr
    ///   | Expr ('='|'+='|'-='|'*='|'/='|'%='|'max='|'min='|...) Expr
    ///   | ForLoop
    ///   | WhileLoop
    ///
    /// ```
    fn parse_non_decl_statement(self: *Parser) InnerError!Ast.Node {
        comptime assert(!@hasField(Token.Tag, ">>="));
        comptime assert(!@hasField(Token.Tag, "<<="));

        switch (self.peek_token().tag) {
            .kw_while => {
                const keyword_while = self.advance_token();
                const condition = try self.parse_expression(.{ .min_bp = 0 });
                _ = self.try_matching_token(.kw_do);
                const body = try self.parse_non_decl_statement();
                //
                const span = span_surrounding(keyword_while, body);
                const while_info = Ast.While{ .condition = try self.box(condition), .body = try self.box(body) };
                return Ast.Node.init(span, .{ .@"while" = while_info });
            },
            .kw_for => {
                const keyword_for = self.advance_token();
                self.reporter.err(.loc(self.loc_of(keyword_for)), "'for' is not supported.", .{});
                return Reported.already_reported;
            },
            else => {
                const lhs = try self.parse_expression(.{ .min_bp = 0 });
                if (get_arith_assign_op_from_token(self.peek_token().tag)) |op_kind| {
                    const middle_token = self.advance_token();
                    const rhs = try self.parse_expression(.{ .min_bp = 0 });
                    const span = span_surrounding(lhs, rhs);
                    const arith_assign_info = Ast.NodeData{ .assign_arith_op = Ast.AssignArithOp{
                        .kind = op_kind,
                        .lhs = try self.box(lhs),
                        .rhs = try self.box(rhs),
                        .op_token = middle_token.id,
                    } };
                    return Ast.Node.init(span, arith_assign_info);
                } else if (self.peek_token().tag == .@"=") {
                    const equals_token = self.advance_token();
                    const rhs = try self.parse_expression(.{ .min_bp = 0 });
                    const span = span_surrounding(lhs, rhs);
                    const assignment = Ast.NodeData{ .assignment = .{
                        .token_equals = equals_token.id,
                        .dest = try self.box(lhs),
                        .src = try self.box(rhs),
                    } };
                    return Ast.Node.init(span, assignment);
                } else {
                    return lhs;
                }
            },
        }
    }

    fn get_arith_assign_op_from_token(tag: Token.Tag) ?Ast.BinaryOpKind {
        return switch (tag) {
            .@"+=" => .add,
            .@"-=" => .sub,
            .@"*=" => .mul,
            .@"/=" => .div,
            .@"%=" => .mod,
            .@"&=" => .bit_and,
            .@"|=" => .bit_or,
            .@"~=" => .bit_xor,
            else => null,
        };
    }

    ///```
    ///
    ///  '{'
    ///      (
    ///         (Declaration ';')   |   (Expr ('=' Expr)? ';')   |   Block
    ///      )*
    ///
    ///      Expr ?      // Statement without a ';' after it represents the blocks value (as in Rust)
    ///  '}'
    ///
    ///```
    fn parse_block(self: *Parser) InnerError!Ast.Node {
        var statements = std.ArrayList(Ast.Node).empty;
        defer statements.deinit(self.arena);

        const opening_brace = try self.advance_token_expect(.@"{");

        var first_iteration = true;
        const last_statement_is_blocks_value: bool = parse_statements: while (true) : (first_iteration = false) {
            if (self.peek_token().tag == .@"}") {
                // If we have encountered '}' in the first iteration, there was no statement.
                break :parse_statements !first_iteration;
            }
            check_semicolon: {
                if (first_iteration) break :check_semicolon;
                const previous_statement = statements.getLast();
                if (!requires_semicolon_after(previous_statement)) break :check_semicolon;

                const maybe_semicolon = self.advance_token();
                if (maybe_semicolon.tag != .@";") {
                    // SAFETY: We are not in the first iteration => `statements` is not empty.
                    const unexpected = maybe_semicolon;
                    self.reporter.err(.loc(unexpected.loc), "Expected a ';' after a statement, found '{t}'.", .{unexpected.tag});
                    if (maybe_semicolon.tag != .invalid_token) {
                        self.reporter.help(.loc(self.loc_of(previous_statement)), "Try putting a ';' after this statement:", .{});
                    }
                    return Reported.already_reported;
                }
                while (self.try_matching_token(.@";") != null) {}
                if (self.peek_token().tag == .@"}") {
                    // We have just parsed the tokens '; }' => the last statement has a ';' after it.
                    break :parse_statements false;
                }
            }

            const statement: Ast.Node = try self.parse_maybe_decl_statement();
            try statements.append(self.arena, statement);
        };

        const closing_brace = self.advance_token();
        assert(closing_brace.tag == .@"}");

        const finalized_statements: []Ast.Node = try statements.toOwnedSlice(self.arena);
        const span = span_surrounding(opening_brace, closing_brace);
        const ast_block = Ast.Block{
            .statements = finalized_statements,
            .is_last_statement_value_of_block = last_statement_is_blocks_value,
        };
        return Ast.Node.init(span, .{ .block = ast_block });
    }

    fn requires_semicolon_after(node: Ast.Node) bool {
        return switch (node.data) {
            .block => false,
            .@"if" => |if_data| {
                if (if_data.else_value) |else_value| {
                    return requires_semicolon_after(else_value.*);
                }
                return requires_semicolon_after(if_data.then_value.*);
            },
            .@"while" => |while_data| {
                return requires_semicolon_after(while_data.body.*);
            },
            // TODO:
            // .for =>
            // .while =>
            // .loop =>
            else => true,
        };
    }

    ///```
    ///  'struct' '{'
    ///       ( Identifier ':' Expr ';' )*
    ///  '}'
    ///```
    fn parse_struct(self: *Parser) InnerError!Ast.Node {
        const struct_keyword: TokenWithId = try self.advance_token_expect(.kw_struct);
        _ = try self.advance_token_expect(.@"{");

        var fields = std.ArrayList(Ast.Field).empty;
        defer fields.deinit(self.arena);

        while (self.peek_token().tag != .@"}") {
            const identifier = try self.advance_token_expect(.identifier);
            _ = try self.advance_token_expect(.@":");
            const type_expr: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
            _ = try self.advance_token_expect(.@";");

            try fields.append(self.arena, Ast.Field{ .identifier = identifier.id, .type = try self.box(type_expr) });
        }

        const closing_brace = self.advance_token();
        std.debug.assert(closing_brace.tag == .@"}");

        const span = span_surrounding(struct_keyword, closing_brace);
        const finalized_fields = try fields.toOwnedSlice(self.arena);
        return Ast.Node.init(span, .{ .type_struct = .{ .fields = finalized_fields } });
    }

    ///```
    ///  ( '.' Identifier '=' Expr ';' )*
    ///```
    fn parse_initializers(self: *Parser) InnerError![]const Ast.Initializer {
        var initializers = std.ArrayList(Ast.Initializer).empty;
        defer initializers.deinit(self.arena);

        while (self.peek_token().tag == .@".") {
            _ = self.advance_token();
            const identfier = try self.advance_token_expect(.identifier);
            _ = try self.advance_token_expect(.@"=");
            const init_expr: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
            _ = try self.advance_token_expect(.@";");

            try initializers.append(self.arena, .{ .identifier = identfier.id, .rhs = try self.box(init_expr) });
        }

        return try initializers.toOwnedSlice(self.arena);
    }

    fn parse_expression(self: *Parser, options: struct { min_bp: BindingPower }) InnerError!Ast.Node {
        const min_bp = options.min_bp;

        var lhs: Ast.Node = parse_atom: {
            const token = self.advance_token();
            break :parse_atom switch (token.tag) {
                .integer_literal => Ast.Node.init(token.span(), .integer_literal),
                .string_literal => Ast.Node.init(token.span(), .string_literal),
                .identifier => Ast.Node.init(token.span(), .{ .identifier = .{} }),
                .kw_struct => {
                    self.unget_token();
                    break :parse_atom try self.parse_struct();
                },
                .@"{" => {
                    self.unget_token();
                    break :parse_atom try self.parse_block();
                },
                .kw_if => {
                    const if_keyword = token;
                    const condition: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
                    _ = self.try_matching_token(.kw_do);
                    const then_branch: Ast.Node = try self.parse_non_decl_statement();

                    var span_end = span_of(then_branch).end;
                    const else_branch: ?Ast.Node = then_branch: {
                        _ = self.try_matching_token(.kw_else) orelse break :then_branch null;
                        const else_branch = try self.parse_non_decl_statement();
                        span_end = span_of(else_branch).end;
                        break :then_branch else_branch;
                    };
                    const span = span_surrounding(if_keyword, span_end);
                    const if_data = Ast.If{
                        .condition = try self.box(condition),
                        .then_value = try self.box(then_branch),
                        .else_value = try self.box_optional(else_branch),
                    };
                    break :parse_atom Ast.Node.init(span, .{ .@"if" = if_data });
                },
                .kw_fn => parse_fn_type_or_fn_literal: {
                    self.unget_token();
                    const header: Ast.Node = try self.parse_function_header(.{ .min_bp = min_bp });

                    var should_parse_body = true;
                    if (self.is_parsing_return_type) should_parse_body = false;
                    if (self.peek_token().tag != .@"{" and self.peek_token().tag != .kw_do) should_parse_body = false;

                    if (!should_parse_body) {
                        const fn_type = Ast.NodeData{ .type_function_ptr = .{ .header = try self.box(header) } };
                        break :parse_fn_type_or_fn_literal Ast.Node.init(span_of(header), fn_type);
                    }

                    _ = self.try_matching_token(.kw_do);

                    const body: Ast.Node = try self.parse_non_decl_statement();
                    const function_literal = try self.arena.create(Ast.FunctionLiteral);
                    function_literal.* = .{
                        .body = try self.box(body),
                        .header = try self.box(header),
                    };
                    break :parse_fn_type_or_fn_literal Ast.Node.init(
                        span_surrounding(token, body),
                        .{ .function_literal = function_literal },
                    );
                },
                .kw_return => {
                    const return_keyword = self.previous_token();
                    var return_value: ?Ast.Node = null;
                    switch (self.peek_token().tag) {
                        .@";", .@",", .@")", .@"}", .kw_else, .kw_do => {},
                        else => return_value = try self.parse_expression(.{ .min_bp = 0 }),
                    }
                    const span = span_surrounding_optional_end(return_keyword, return_value);
                    const return_expression = Ast.Return{ .return_value = try self.box_optional(return_value) };
                    break :parse_atom Ast.Node.init(span, .{ .return_statement = return_expression });
                },

                // Parse arithmetic unary prefix operator
                inline .@"+", .@"-", .@"!", .@"~" => |op_token_tag| {
                    const binding_power = prefix_binding_power(comptime op_token_tag);
                    const rhs = try self.parse_expression(.{ .min_bp = binding_power.right });
                    const kind: Ast.UnaryOpKind = switch (comptime op_token_tag) {
                        .@"+" => .plus,
                        .@"-" => .minus,
                        .@"!" => .logic_not,
                        .@"~" => .bit_negate,
                        else => |unexpected| @compileError("Unexpected token tag: " ++ @tagName(unexpected)),
                    };
                    break :parse_atom Ast.Node.init(
                        span_surrounding(token, rhs),
                        .{ .unary_op = .{ .operand = try self.box(rhs), .kind = kind } },
                    );
                },
                // Parse 'array-of' unary prefix operator for types - such as `[]u8` or `[]const f32`
                inline .@"[" => |op_token_tag| {
                    const open_bracket = token;
                    _ = try self.advance_token_expect(.@"]");
                    const const_token: ?TokenId = if (self.try_matching_token(.kw_const)) |tok| tok.id else null;
                    const binding_power = prefix_binding_power(op_token_tag);
                    const child_type: Ast.Node = try self.parse_expression(.{ .min_bp = binding_power.right });
                    const span = span_surrounding(open_bracket, child_type);
                    break :parse_atom Ast.Node.init(span, .{ .type_slice = .{ .child_type = try self.box(child_type), .const_token = const_token } });
                },

                // Parse 'pointer-to' operator. Either for a type (such as `^i32`) or for a expression (such as `^x`)
                inline .@"^" => |op_token_tag| {
                    const caret = token;
                    const const_token: ?TokenId = if (self.try_matching_token(.kw_const)) |tok| tok.id else null;
                    const binding_power = prefix_binding_power(comptime op_token_tag);
                    const child: Ast.Node = try self.parse_expression(.{ .min_bp = binding_power.right });
                    const span = span_surrounding(caret, child);
                    break :parse_atom Ast.Node.init(span, .{ .pointer_to = .{ .child = try self.box(child), .const_token = const_token } });
                },

                // Parse parenthesized expression
                .@"(" => {
                    const was_parsing_return_type = self.is_parsing_return_type;
                    defer self.is_parsing_return_type = was_parsing_return_type;
                    self.is_parsing_return_type = false;

                    const inner: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
                    const closing_parenthesis = self.advance_token();
                    if (closing_parenthesis.tag != .@")") {
                        const unexpected = closing_parenthesis;
                        self.reporter.err(.loc(unexpected.loc), "Expected ')', found '{t}'.", .{unexpected.tag});
                        return InnerError.already_reported;
                    }
                    break :parse_atom Ast.Node.init(
                        span_surrounding(token, closing_parenthesis),
                        .{ .parentheses = .{ .inner = try self.box(inner) } },
                    );
                },
                .builtin_identifier => {
                    const args = try self.parse_function_call_arguments_in_parentheses();
                    const closing_parenthesis = self.previous_token();
                    break :parse_atom Ast.Node.init(
                        span_surrounding(token, closing_parenthesis),
                        .{ .builtin_call = .{ .builtin_identifier = token.id, .args = args } },
                    );
                },

                else => {
                    self.reporter.err(.loc(token.loc), "Expected an expression, found '{t}'.", .{token.tag});
                    return InnerError.already_reported;
                },
            };
        };

        loop: while (true) {
            switch (self.peek_token().tag) {
                //  NOTE: `inline` to make `op_token_tag` comptime known so we have comptime checked workings with the operators
                inline else => |op_token_tag| {
                    if (comptime postfix_binding_power(op_token_tag)) |binding_power| {
                        if (binding_power.left < min_bp) {
                            break :loop;
                        }
                        const op_token = self.advance_token(); // Consume the operator token

                        lhs = new_lhs: switch (comptime op_token_tag) {
                            .@"[" => {
                                const index_expr: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
                                const closing_bracket = try self.advance_token_expect(.@"]");
                                break :new_lhs Ast.Node.init(
                                    span_surrounding(lhs, closing_bracket),
                                    .{ .binary_op = .{ .lhs = try self.box(lhs), .rhs = try self.box(index_expr), .kind = .array_access } },
                                );
                            },
                            .@"^" => {
                                const caret = op_token;
                                break :new_lhs Ast.Node.init(
                                    span_surrounding(lhs, caret),
                                    .{ .deref = .{ .pointer_expr = try self.box(lhs) } },
                                );
                            },
                            .@"." => {
                                switch (self.peek_token().tag) {
                                    .@"{" => {
                                        _ = self.advance_token();
                                        const inits: []const Ast.Initializer = try self.parse_initializers();
                                        const closing_brace = try self.advance_token_expect(.@"}");
                                        break :new_lhs Ast.Node.init(
                                            span_surrounding(lhs, closing_brace),
                                            .{ .struct_literal = .{ .initializers = inits, .type = try self.box(lhs) } },
                                        );
                                    },
                                    .identifier => {
                                        const field_name = self.advance_token();
                                        break :new_lhs Ast.Node.init(
                                            span_surrounding(lhs, field_name),
                                            .{ .field_access = .{ .lhs = try self.box(lhs), .field = field_name.id } },
                                        );
                                    },
                                    else => {
                                        const unexpected = self.advance_token();
                                        self.reporter.err(.loc(unexpected.loc), "Expected either a field access or struct initialization, found '{t}'.", .{unexpected.tag});
                                        return Reported.already_reported;
                                    },
                                }
                            },
                            // Parse function call
                            .@"(" => {
                                self.unget_token();

                                if (self.previous_token().tag == .string_literal) {
                                    // String literals are never callable and we want to be able to separate them
                                    // in the special REE syntax for function arguments in the form of: `@print("t="temperature"°C")`.
                                    break :loop;
                                }

                                const args = try self.parse_function_call_arguments_in_parentheses();
                                const closing_parenthesis = self.previous_token();

                                break :new_lhs Ast.Node.init(
                                    span_surrounding(lhs, closing_parenthesis),
                                    .{ .function_call = .{ .function = try self.box(lhs), .args = args } },
                                );
                            },
                            inline else => |invalid| @compileError("Unexpected token tag: " ++ @tagName(invalid)),
                        };
                        continue :loop;
                    }

                    if (comptime infix_binding_power(op_token_tag)) |binding_power| {
                        if (binding_power.left < min_bp) {
                            break :loop;
                        }
                        _ = self.advance_token(); // Consume the operator token

                        const rhs = try self.parse_expression(.{ .min_bp = binding_power.right });
                        const op_kind: Ast.BinaryOpKind = switch (comptime op_token_tag) {
                            .@"+" => .add,
                            .@"-" => .sub,
                            .@"*" => .mul,
                            .@"/" => .div,
                            .@"%" => .mod,
                            .@"|" => .bit_or,
                            .@"~" => .bit_xor,
                            .@"&" => .bit_and,
                            .@"<" => .cmp_lt,
                            .@">" => .cmp_gt,
                            .@"<=" => .cmp_lteq,
                            .@">=" => .cmp_gteq,
                            .@"==" => .cmp_eq,
                            .@"!=" => .cmp_neq,
                            .kw_and => .logic_and,
                            .kw_or => .logic_or,
                            else => |invalid| @compileError("Unexpected token tag: '" ++ @tagName(invalid) ++ "'"),
                        };

                        lhs = Ast.Node.init(span_surrounding(lhs, rhs), .{ .binary_op = .{
                            .lhs = try self.box(lhs),
                            .rhs = try self.box(rhs),
                            .kind = op_kind,
                        } });
                        continue :loop;
                    }

                    break :loop;
                },
            }
        }

        return lhs;
    }

    const BindingPower = u8;

    const InfixBindingPower = struct {
        left: BindingPower,
        right: BindingPower,
    };
    fn infix_binding_power(op: Token.Tag) ?InfixBindingPower {
        return switch (op) {
            .kw_or => .{ .left = 10, .right = 11 },
            .kw_and => .{ .left = 20, .right = 21 },
            .@"<",
            .@">",
            .@"<=",
            .@">=",
            .@"==",
            .@"!=",
            => .{ .left = 30, .right = 31 },
            .@"+", .@"-" => .{ .left = 40, .right = 41 },
            .@"*", .@"/", .@"%" => .{ .left = 50, .right = 51 },
            .@"|", .@"&", .@"~" => .{ .left = 50, .right = 51 },
            else => null,
        };
    }
    const PrefixBindingPower = struct {
        right: BindingPower,
    };
    fn prefix_binding_power(comptime op: Token.Tag) PrefixBindingPower {
        return switch (op) {
            .@"-", .@"+", .@"!", .@"~" => .{ .right = 70 },

            // Prefix operators for types, such as '[]const u8' or '^i32', or pointer-to `^someVar`
            .@"[", .@"^" => .{ .right = 80 },
            else => @compileError("Invalid token"),
        };
    }
    const PostfixBindingPower = struct {
        left: BindingPower,
    };
    fn postfix_binding_power(op: Token.Tag) ?PostfixBindingPower {
        return switch (op) {
            .@"[" => .{ .left = 90 },
            .@"." => .{ .left = 90 },
            .@"(" => .{ .left = 90 },
            .@"^" => .{ .left = 90 },
            else => null,
        };
    }

    /// ```
    ///     '('  Expr ',' Expr ',' Expr ',' Expr ',' Expr ',' Expr ','?  ')'
    ///          ~~~~~~~~
    ///             ↑ can repeat any number of times (even zero)
    ///
    ///         or
    ///
    ///
    /// ```
    fn parse_function_call_arguments_in_parentheses(self: *Parser) InnerError![]Ast.Node {
        _ = try self.advance_token_expect(.@"(");

        var args = std.ArrayList(Ast.Node).empty;

        var expected_node_kind: enum {
            any,
            string_literal,
            simple_expression,
        } = .any;
        parse_arguments: while (true) {
            if (self.peek_token().tag == .@")") {
                _ = self.advance_token();
                // Edge case for zero arguments (x)or trailing comma (which caused another iteration)
                break :parse_arguments;
            }
            const arg: Ast.Node = try self.parse_expression(.{ .min_bp = 0 });
            try args.append(self.arena, arg);

            var argument_kind_is_invalid = false;
            switch (expected_node_kind) {
                .any => {}, // Ok, nothing to check
                .string_literal => switch (arg.data) {
                    .string_literal => {}, // Ok
                    else => argument_kind_is_invalid = true,
                },
                .simple_expression => switch (arg.data) {
                    .identifier, .parentheses, .field_access, .builtin_call => {}, // Ok
                    .function_call => |fn_call| {
                        if (fn_call.function.data != .identifier) {
                            argument_kind_is_invalid = true;
                        }
                    },
                    else => argument_kind_is_invalid = true,
                },
            }
            if (argument_kind_is_invalid) {
                const unexpected = self.get_token(arg.span.start);
                self.reporter.err(.loc(unexpected.loc), "Unexpected token '{t}' while parsing arguments of a function call, expected either a ',' or ')'.", .{unexpected.tag});
                return Reported.already_reported;
            }
            var expects_comma = false;
            switch (arg.data) {
                .identifier,
                .parentheses,
                .field_access,
                .builtin_call,
                .function_call,
                => expected_node_kind = .string_literal,
                .string_literal => expected_node_kind = .simple_expression,
                else => expects_comma = true,
            }

            switch (self.peek_token().tag) {
                .@"," => {
                    _ = self.advance_token();
                    expected_node_kind = .any;
                    continue :parse_arguments;
                },
                .@")" => {
                    _ = self.advance_token();
                    break :parse_arguments;
                },
                else => {
                    if (!expects_comma) continue :parse_arguments;
                    const unexpected = self.peek_token();
                    self.reporter.err(.loc(unexpected.loc), "Unexpected token '{t}' while parsing arguments of a function call, expected either a ',' or ')'.", .{unexpected.tag});
                    return Reported.already_reported;
                },
            }
        }

        return args.items;
    }

    fn try_matching_tokens(self: *Parser, expected_tags: []const Token.Tag) bool {
        if (self.next_token_id.index + expected_tags.len >= self.tokens.len) {
            return false;
        }

        const upcoming_tokens = self.tokens[self.next_token_id.index..][0..expected_tags.len];
        for (upcoming_tokens, expected_tags) |actual_token, expected_tag| {
            if (actual_token.tag != expected_tag) {
                return false;
            }
        }

        self.next_token_id.index += @intCast(expected_tags.len);

        return true;
    }

    fn try_matching_token(self: *Parser, expected_tag: Token.Tag) ?TokenWithId {
        const token = self.peek_token();
        if (token.tag == expected_tag) {
            _ = self.advance_token();
            return token;
        }
        return null;
    }
    fn unget_token(self: *Parser) void {
        self.next_token_id.index -= 1;
    }
    fn unget_tokens(self: *Parser, number_of_tokens: usize) void {
        self.next_token_id.index -= @intCast(number_of_tokens);
    }
    fn peek_token(self: Parser) TokenWithId {
        return self.get_token(self.next_token_id);
    }
    fn advance_token(self: *Parser) TokenWithId {
        const token = self.peek_token();
        self.next_token_id.index += 1;
        return token;
    }
    fn advance_token_expect(self: *Parser, expected_tag: Token.Tag) Reported!TokenWithId {
        const actual_token = self.advance_token();
        if (actual_token.tag != expected_tag) {
            self.reporter.err(.loc(actual_token.loc), "Expected '{t}', but found '{t}'.", .{ expected_tag, actual_token.tag });
            return Reported.already_reported;
        }
        return actual_token;
    }
    fn previous_token(self: Parser) TokenWithId {
        std.debug.assert(self.next_token_id.index != 0);
        const id = TokenId{ .index = self.next_token_id.index - 1 };
        return self.get_token(id);
    }
    fn get_token(self: Parser, id: TokenId) TokenWithId {
        const token = self.tokens[id.index];
        return TokenWithId.init(token, id);
    }
    fn text_at(self: Parser, any: anytype) []const u8 {
        return self.loc_of(any).slice_from(self.reporter.source_code);
    }

    fn box_optional(self: *Parser, maybe_node: ?Ast.Node) Oom!?*Ast.Node {
        const node = maybe_node orelse return null;
        return self.box(node);
    }

    fn box(self: *Parser, node: Ast.Node) Oom!*Ast.Node {
        const node_ptr: *Ast.Node = try self.arena.create(Ast.Node);
        node_ptr.* = node;
        return node_ptr;
    }

    fn loc_of(self: Parser, any: anytype) Loc {
        const T = @TypeOf(any);
        switch (T) {
            Loc => return any,
            Token => {
                const t: Token = any;
                return t.loc;
            },
            TokenId => {
                const token_id: TokenId = any;
                return self.get_token(token_id).loc;
            },
            TokenWithId => {
                const token_with_id: TokenWithId = any;
                return token_with_id.loc;
            },
            TokenSpan => {
                const span: TokenSpan = any;
                const start_loc: Loc = self.loc_of(span.start);
                const end_loc: Loc = self.loc_of(span.end);
                return Loc.init(start_loc.start, end_loc.end);
            },
            Ast.Node => {
                const n: Ast.Node = any;
                return self.loc_of(n.span);
            },
            else => @compileError("Invalid type: " ++ @typeName(T)),
        }
    }
};

pub fn span_surrounding(start_any: anytype, end_any: anytype) TokenSpan {
    const start: TokenSpan = span_of(start_any);
    const end: TokenSpan = span_of(end_any);
    return TokenSpan.init(start.start, end.end);
}

pub fn span_surrounding_optional_end(start_any: anytype, maybe_end_any: anytype) TokenSpan {
    const end_any = maybe_end_any orelse return span_of(start_any);
    return span_surrounding(start_any, end_any);
}

pub fn span_surrounding_optional_start(maybe_start_any: anytype, end_any: anytype) TokenSpan {
    const start_any = maybe_start_any orelse return span_of(end_any);
    return span_surrounding(start_any, end_any);
}

pub fn span_of(any: anytype) TokenSpan {
    const T = @TypeOf(any);
    return switch (T) {
        TokenWithId => {
            const token_with_id: TokenWithId = any;
            return token_with_id.span();
        },
        TokenId => {
            const id: TokenId = any;
            return TokenSpan.at(id);
        },
        Ast.Node => {
            const node: Ast.Node = any;
            return node.span;
        },
        *const Ast.Node, *Ast.Node => {
            const node: *const Ast.Node = any;
            return node.span;
        },
        else => @compileError("Invalid type: " ++ @typeName(T)),
    };
}

const snap = @import("snapshot_testing.zig");
const test_options = @import("snapshot_test_options");

pub const SnapOptions = struct {
    test_dir_filepath: []const u8,
    snapshot_dir_filepath: []const u8,
    stderr: std.Io.Terminal,
};

test "lexer snapshot tests" {
    const producer = struct {
        fn producer(input: []const u8, backing_allocator: std.mem.Allocator, out: *std.Io.Writer, err_out: *std.Io.Writer) anyerror!void {
            _ = err_out;

            const source_code = input;
            var arena = std.heap.ArenaAllocator.init(backing_allocator);
            defer arena.deinit();
            const gpa = arena.allocator();

            const tokens: []const Token = try tokenize(
                .{ .gpa = gpa, .source_code = source_code },
            );
            try dump_tokens(out, tokens);
        }
    }.producer;

    const options = test_options;
    try snap.run_snapshot_tests(.{
        .snapshots_dir = options.snapshots_dir ++ "/lexer",
        .test_inputs_dir = options.test_inputs_dir ++ "/parser",
        .test_name = "lexer",
        .producer = producer,
        .be_verbose = options.be_verbose,
        .show_diff = options.show_diff,
        .accept_new_snapshots = options.accept_new_snapshots,
    });
}

test "parser snapshot tests" {
    const producer = struct {
        fn producer(input: []const u8, backing_allocator: std.mem.Allocator, out: *std.Io.Writer, err_out: *std.Io.Writer) anyerror!void {
            const source_code = input;
            var arena = std.heap.ArenaAllocator.init(backing_allocator);
            defer arena.deinit();
            const gpa = arena.allocator();

            const tokens: []const Token = try tokenize(
                .{ .gpa = gpa, .source_code = source_code },
            );
            var reporter = Reporter{
                .terminal = .{ .mode = .no_color, .writer = err_out },
                .source_code = source_code,
                .filepath = null,
            };
            var parser = Parser{
                .arena = gpa,
                .next_token_id = .{ .index = 0 },
                .nodes = .empty,
                .reporter = &reporter,
                .tokens = tokens,
            };
            const ast: Ast = parser.parse() catch |err| switch (err) {
                Oom.OutOfMemory => return err,
                ParseError.invalid_syntax => {
                    try err_out.print("Failed with error: {t}\n", .{err});
                    return;
                },
            };
            try print_ast(gpa, .{ .mode = .no_color, .writer = out }, ast, null);
        }
    }.producer;

    const options = test_options;
    try snap.run_snapshot_tests(.{
        .snapshots_dir = options.snapshots_dir ++ "/parser",
        .test_inputs_dir = options.test_inputs_dir ++ "/parser",
        .test_name = "parser",
        .producer = producer,
        .be_verbose = options.be_verbose,
        .show_diff = options.show_diff,
        .accept_new_snapshots = options.accept_new_snapshots,
    });
}
