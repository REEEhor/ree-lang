const std = @import("std");
const assert = std.debug.assert;
const Oom = std.mem.Allocator.Error;

const root_module = @import("root.zig");
const frontend = root_module.frontend;

const Ast = frontend.Ast;
const Reporter = frontend.Reporter;
const TokenSpan = frontend.TokenSpan;
const Coersion = frontend.Coersion;

pub const Symbol = packed struct {
    index: IndexRepr,
    pub const IndexRepr = u64;
    pub fn from_int(int: IndexRepr) Symbol {
        return .{ .index = int };
    }
    pub fn as_int(symbol: Symbol) IndexRepr {
        return symbol.index;
    }
};
pub const SymbolManager = struct {
    gpa: std.mem.Allocator,
    mapping: std.array_hash_map.String(void) = .empty,

    /// May modify the `mapping` of the manager, if the symbol is not yet registered.
    pub fn get(manager: *SymbolManager, symbol_text: []const u8) !Symbol {
        const gop = try manager.mapping.getOrPut(manager.gpa, symbol_text);
        if (gop.found_existing) {
            return Symbol{ .index = @intCast(gop.index) };
        }
        gop.key_ptr.* = try manager.gpa.dupe(u8, symbol_text);
        return Symbol{ .index = @intCast(gop.index) };
    }
    pub fn text(manager: *SymbolManager, s: Symbol) []const u8 {
        return manager.mapping.keys()[s.index];
    }
};

pub const Type = union(enum(u8)) {
    i64,
    bool,
    void,
    null,
    type,
    never,
    pointer: Pointer,
    slice: Slice,
    @"struct": Struct,
    function: FunctionId,
    function_pointer: FunctionPointer,

    pub fn tag(info: Type) Tag {
        return std.meta.activeTag(info);
    }
    pub const Tag = std.meta.Tag(@This());

    pub const Pointer = struct {
        child: *Type,
    };
    pub const Slice = struct {
        child: *Type,
    };
    pub const Struct = struct {
        name: ?Symbol,
        members: []Member,
        pub const Member = struct {
            name: Symbol,
            type: *Type,
        };
    };
    pub const FunctionPointer = struct {
        parameter_types: []*Type,
        return_type: *Type,
    };
};

comptime {
    for (@typeInfo(TypeChecker).@"struct".decls) |decl| {
        _ = &@field(TypeChecker, decl.name);
    }
}

pub const LexicalContext = struct {
    scope_stack: std.ArrayList(Scope),
    gpa: std.mem.Allocator,

    pub fn init(gpa: std.mem.Allocator) LexicalContext {
        return .{ .gpa = gpa, .scope_stack = .empty };
    }

    pub fn deinit_assert_empty(context: *LexicalContext) void {
        assert(context.scope_stack.items.len == 0);
        context.scope_stack.deinit(context.gpa);
        context.* = undefined;
    }

    pub fn begin_scope(context: *LexicalContext) !ScopeGuard {
        try context.scope_stack.append(context.gpa, Scope{
            .symbols = .init(context.gpa),
        });
        return .{ .scope_index = context.scope_stack.items.len - 1, .context = context };
    }

    pub fn find_symbol(context: *LexicalContext, symbol: Symbol) ?SymbolData {
        if (context.scope_stack.items.len == 0) return null;
        var scope_index: u64 = context.scope_stack.items.len - 1;
        while (true) {
            if (context.scope_stack.items[scope_index].symbols.get(symbol)) |symbol_data| {
                return symbol_data;
            }
            if (scope_index == 0) return null;
            scope_index -= 1;
        }
    }

    pub fn register_symbol(context: *LexicalContext, symbol: Symbol, data: SymbolData) !RegisterSymbolResult {
        assert(context.scope_stack.items.len != 0);
        const scope: *Scope = &context.scope_stack.items[context.scope_stack.items.len - 1];
        const gop = try scope.symbols.getOrPut(symbol);
        if (gop.found_existing) {
            return .{ .duplicate = gop.value_ptr };
        }
        gop.value_ptr.* = data;
        return .ok;
    }

    pub const ScopeGuard = struct {
        scope_index: u64,
        context: *LexicalContext,

        pub fn end_scope(handle: *ScopeGuard) void {
            const context = handle.context;
            // If this assert fails, the handle was not for the top of the scope.
            assert(handle.scope_index + 1 == context.scope_stack.items.len);
            const scope: *Scope = &context.scope_stack.items[handle.scope_index];

            scope.symbols.deinit();
            _ = context.scope_stack.pop();
        }
    };

    pub const RegisterSymbolResult = union(enum) {
        ok,
        duplicate: *const SymbolData,
    };

    pub const Scope = struct {
        symbols: std.AutoHashMap(Symbol, SymbolData),
    };

    pub const SymbolData = struct {
        type: *Type,
        /// Guaranteed to be `Ast.Declaration` or `Ast.Parameter`.
        declaration_node: ?*Ast.Node,
        comptime_value: ?ComptimeValue,
        pub fn init(typ: *Type, decl_node: ?*Ast.Node, comptime_value: ?ComptimeValue) SymbolData {
            if (decl_node) |node| switch (node.data) {
                .declaration, .parameter => {},
                else => |invalid| std.debug.panic("Invalid decl node: '{t}'", .{invalid}),
            };
            return SymbolData{
                .type = typ,
                .declaration_node = decl_node,
                .comptime_value = comptime_value,
            };
        }
    };
};

pub const ComptimeValue = union(enum) {
    void,
    integer: Integer,
    type: *Type,
    function: FunctionId,
    boolean: bool,

    pub const Integer = i64;
};

pub const ValueKind = enum {
    lvalue,
    /// NOTE: we will probably have to change this at some point
    non_lvalue,
};

pub const TypeHashTableLookup = struct {
    pub fn hash(_: TypeHashTableLookup, t: *const Type) u32 {
        var hasher = std.hash.Wyhash.init(42);
        std.hash.autoHash(&hasher, t.tag());
        switch (t.*) {
            .@"struct" => @panic("Passed a struct type into hash"),
            .function => |fn_id| std.hash.autoHash(&hasher, fn_id),
            .pointer => |pointer| std.hash.autoHash(&hasher, @as(usize, @intFromPtr(pointer.child))),
            .slice => |slice| std.hash.autoHash(&hasher, @as(usize, @intFromPtr(slice.child))),
            .function_pointer => |fn_pointer| {
                std.hash.autoHashStrat(&hasher, fn_pointer.return_type, .Shallow);
                for (fn_pointer.parameter_types) |param_type| {
                    std.hash.autoHashStrat(&hasher, param_type, .Shallow);
                }
            },
            inline else => |payload, tag| {
                const PayloadType = @TypeOf(payload);
                if (@sizeOf(PayloadType) != 0) {
                    @compileError("The tag '" ++ @tagName(tag) ++ "' has non-zero sized payload type '" ++ @typeName(PayloadType) ++ "'");
                }
            },
        }
        return @truncate(hasher.final());
    }
    pub fn eql(_: TypeHashTableLookup, t1: *const Type, t2: *const Type, _: usize) bool {
        if (t1.tag() != t2.tag()) return false;
        switch (t1.*) {
            .@"struct" => @panic("Passed a struct type into eql"),
            .function => |t1_function_id| return t1_function_id == t2.function,
            .pointer => |t1_pointer| return t1_pointer.child == t2.pointer.child,
            .slice => |t1_slice| return t1_slice.child == t2.slice.child,
            .function_pointer => |fn1| {
                const fn2 = t2.function_pointer;
                if (fn1.return_type != fn2.return_type) return false;
                return std.mem.eql(*Type, fn1.parameter_types, fn2.parameter_types);
            },
            inline else => |payload, tag| {
                const PayloadType = @TypeOf(payload);
                if (@sizeOf(PayloadType) != 0) {
                    @compileError("The tag '" ++ @tagName(tag) ++ "' has non-zero sized payload type '" ++ @typeName(PayloadType) ++ "'");
                }
                // They equal by tag and have zero-sized payload => they are equal.
                return true;
            },
        }
    }
};

pub const FunctionId = packed struct {
    index: u32,
    pub fn as_int(id: FunctionId) u32 {
        return id.index;
    }
    pub fn from_int(int: u32) FunctionId {
        return .{ .index = int };
    }
};
pub const FunctionDefinition = struct {
    parameter_types: []*Type,
    return_type: *Type,
    name: ?Symbol,
    /// Guaranteed to be `Ast.FunctionLiteral`
    ast: *Ast.Node,
};
pub const FunctionDefinitionWithId = struct {
    parameter_types: []*Type,
    return_type: *Type,
    name: ?Symbol,
    /// Guaranteed to be `Ast.FunctionLiteral`
    ast: *Ast.Node,
    id: FunctionId,
};

pub const TypeChecker = struct {
    arena: std.mem.Allocator,

    ast: Ast,
    symbol_manager: *SymbolManager,
    lexical_context: *LexicalContext,
    reporter: *Reporter,

    types_lookup: TypeLookup = .empty,

    /// Guaranteed to be 'function_header' when non-null.
    current_fn_header: ?*Ast.Node = null,
    function_definitions: std.ArrayList(FunctionDefinition) = .empty,

    pub const TypeLookup = std.array_hash_map.Custom(*Type, void, TypeHashTableLookup, false);

    const InnerError = error{ already_reported, TODO };

    pub fn type_check(checker: *TypeChecker) error{ type_check, TODO }!void {
        checker.analyze(checker.ast.root) catch |err| switch (err) {
            InnerError.already_reported => return error.type_check,
            InnerError.TODO => return error.TODO,
        };
    }

    pub fn get_fn_ptr(checker: TypeChecker, fn_id: FunctionId) *FunctionDefinition {
        return &checker.function_definitions.items[fn_id.index];
    }
    pub fn get_fn(checker: TypeChecker, fn_id: FunctionId) FunctionDefinitionWithId {
        const definition = checker.function_definitions.items[fn_id.index];
        return FunctionDefinitionWithId{
            .parameter_types = definition.parameter_types,
            .return_type = definition.return_type,
            .ast = definition.ast,
            .name = definition.name,
            .id = fn_id,
        };
    }
    pub fn register_fn(checker: *TypeChecker, fn_def: FunctionDefinition) FunctionId {
        checker.function_definitions.append(checker.arena, fn_def) catch |oom| oom_panic(oom);
        return .from_int(@intCast(checker.function_definitions.items.len - 1));
    }

    fn analyze(checker: *TypeChecker, node: *Ast.Node) InnerError!void {
        switch (node.data) {
            .root => |root| try checker.analyze_root(node, root),

            // Statements
            .declaration => |declaration| try checker.analyze_declaration(node, declaration),

            // Expressions
            .integer_literal => try checker.analyze_integer_literal(node),
            .string_literal => try checker.analyze_string_literal(node),
            .unary_op => |unary_op| try checker.analyze_unary_op(node, unary_op),
            .binary_op => |binary_op| try checker.analyze_binary_op(node, binary_op),
            .function_literal => |function_literal| try checker.analyze_function_literal(node, function_literal.*),
            .block => |block| try checker.analyze_block(node, block),
            .identifier => try checker.analyze_identifier(node),
            .pointer_to => |pointer_to| try checker.analyze_address_of(node, pointer_to),
            .return_statement => |return_statement| try checker.analyze_return_statement(node, return_statement),
            .function_call => |function_call| try checker.analyze_function_call(node, function_call),
            .parentheses => |parentheses| {
                try checker.analyze(parentheses.inner);
                annotate(node, .{
                    .type = parentheses.inner.type.?,
                    .value_kind = parentheses.inner.value_kind,
                    .comptime_value = parentheses.inner.comptime_value,
                });
            },
            .@"if" => |*if_info| try checker.analyze_if(if_info, node),
            .type_function_ptr => try checker.analyze_function_pointer_type(node),

            // Types
            .type_slice => |type_slice| try checker.analyze_type_slice(node, type_slice),

            else => |_, tag| {
                const loc = checker.ast.loc_of(node);
                checker.reporter.err(.loc(loc), "TODO: 'analyze' of node of kind '{t}'", .{tag});
                return InnerError.already_reported;
            },
        }
    }

    fn analyze_if(checker: *TypeChecker, if_info: *Ast.If, node: *Ast.Node) InnerError!void {
        assert(node.data == .@"if");

        try checker.analyze(if_info.condition);
        _ = try checker.check_type_tags(if_info.condition, &.{.bool});

        try checker.analyze(if_info.then_value);

        var value_kind: ValueKind = .non_lvalue;
        var comptime_value: ?ComptimeValue = null;

        if (if_info.else_value) |*else_value| {
            try checker.analyze(else_value.*);

            const coersion_target_type = checker.try_finding_common_coersion_supertype(if_info.then_value.type.?, else_value.*.type.?) orelse {
                const loc = checker.ast.loc_of(node);
                checker.reporter.err(.loc(loc), "The branches in this 'if' have types '{f}' and '{f}', which cannot coerce into each other.", .{
                    checker.fmt_type(if_info.then_value.type.?),
                    checker.fmt_type(else_value.*.type.?),
                });
                return InnerError.already_reported;
            };

            checker.coerce(else_value, coersion_target_type) catch @panic("This coersion should always succeed");
            checker.coerce(&if_info.then_value, coersion_target_type) catch @panic("This coersion should always succeed");

            if (if_info.then_value.value_kind == .lvalue and else_value.*.value_kind == .lvalue) {
                value_kind = .lvalue;
            }

            if (if_info.condition.comptime_value) |condition| {
                comptime_value = if (condition.boolean)
                    if_info.then_value.comptime_value
                else
                    else_value.*.comptime_value;
            }
        } else {
            _ = checker.check_type_tags(if_info.then_value, &.{ .void, .never }) catch |err| {
                checker.reporter.info(.no_location, "The then-branch of 'if' without an else-branch must have a type void.", .{});
                return err;
            };
        }

        annotate(node, .{
            .type = if_info.then_value.type.?,
            .value_kind = value_kind,
            .comptime_value = comptime_value,
        });
    }

    fn analyze_function_pointer_type(checker: *TypeChecker, node: *Ast.Node) InnerError!void {
        const header_node = node.data.type_function_ptr.header;
        const header: *Ast.FunctionHeader = header_node.data.function_header;

        const parameter_types: []*Type = checker.arena.alloc(*Type, header.params.len) catch |oom| oom_panic(oom);
        for (header.params, parameter_types) |*param_node, *result_param_type| {
            result_param_type.* = try checker.analyze_type(param_node.data.parameter.type);
        }
        var return_type: *Type = checker.type_id(.void);
        if (header.return_type) |explicit_return_type| {
            return_type = try checker.analyze_type(explicit_return_type);
        }

        const function_pointer_type: *Type = checker.type_id(.{ .function_pointer = .{
            .parameter_types = parameter_types,
            .return_type = return_type,
        } });

        annotate(node, .{
            .type = checker.type_id(.type),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .type = function_pointer_type },
        });
    }

    fn analyze_root(checker: *TypeChecker, node: *Ast.Node, root: Ast.Root) InnerError!void {
        _ = node;

        var builtins_scope_guard = checker.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer builtins_scope_guard.end_scope();

        const builtin_values: []const struct { []const u8, ComptimeValue } = &.{
            .{ "void", .{ .type = checker.type_id(.void) } },
            .{ "i64", .{ .type = checker.type_id(.i64) } },
            .{ "bool", .{ .type = checker.type_id(.bool) } },
            .{ "type", .{ .type = checker.type_id(.type) } },
            .{ "never", .{ .type = checker.type_id(.never) } },
            .{ "true", .{ .boolean = true } },
            .{ "false", .{ .boolean = false } },
        };
        for (builtin_values) |builtin_type| {
            const identifier, const value = builtin_type;
            const data: LexicalContext.SymbolData = switch (value) {
                .type => .init(checker.type_id(.type), null, value),
                .boolean => .init(checker.type_id(.bool), null, value),
                .integer, .function, .void => unreachable,
            };
            const register_result = checker.lexical_context.register_symbol(
                checker.get_symbol(identifier),
                data,
            ) catch |oom| oom_panic(oom);
            assert(register_result == .ok);
        }

        var globals_scope_guard = checker.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer globals_scope_guard.end_scope();

        for (root.declarations) |*decl| {
            try checker.analyze(decl);
        }
    }

    fn analyze_function_call(checker: *TypeChecker, node: *Ast.Node, function_call: Ast.FunctionCall) InnerError!void {
        try checker.analyze(function_call.function);
        const parameter_types: []*Type, const return_type: *Type = switch (function_call.function.type.?.*) {
            .function => |fn_id| blk: {
                const fn_def = checker.get_fn(fn_id);
                break :blk .{ fn_def.parameter_types, fn_def.return_type };
            },
            .function_pointer => |function_ptr| .{ function_ptr.parameter_types, function_ptr.return_type },
            else => |*unexpected_type| {
                const loc = checker.ast.loc_of(function_call.function);
                checker.reporter.err(.loc(loc), "This expression has the type '{f}', which cannot be called as a function.", .{checker.fmt_type(unexpected_type)});
                return InnerError.already_reported;
            },
        };

        var got_arguments_error: bool = false;

        if (parameter_types.len != function_call.args.len) {
            const loc = checker.ast.loc_of(node);
            checker.reporter.err(.loc(loc), "There are {d} arguments, but the function expects {d}.", .{ parameter_types.len, function_call.args.len });
            got_arguments_error = true;
        }
        const len = @min(function_call.args.len, parameter_types.len);
        for (function_call.args[0..len], parameter_types[0..len]) |*argument, expected_type| {
            try checker.analyze(argument);
            checker.check_implicit_typecast(expected_type, argument) catch |err| {
                if (err == InnerError.already_reported) {
                    got_arguments_error = true;
                } else {
                    return err;
                }
            };
        }
        for (function_call.args[len..]) |*argument| {
            try checker.analyze(argument);
        }

        if (got_arguments_error) {
            if (function_call.function.comptime_value) |function| {
                const fn_def = checker.get_fn(function.function);
                const definition_header = fn_def.ast.data.function_literal.header;
                const loc = checker.ast.loc_of(definition_header);
                checker.reporter.help(.loc(loc), "The function is defined here:", .{});
            }
            return InnerError.already_reported;
        }

        annotate(node, .{
            .type = return_type,
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_return_statement(checker: *TypeChecker, node: *Ast.Node, return_statement: Ast.Return) InnerError!void {
        assert(node.data == .return_statement);

        const fn_header_node: *Ast.Node = checker.current_fn_header orelse {
            const loc = checker.ast.loc_of(node);
            checker.reporter.err(.loc(loc), "A 'return' outside of any function, what are you returning from? o.O", .{});
            return InnerError.already_reported;
        };
        const fn_header: *Ast.FunctionHeader = fn_header_node.data.function_header;
        const expected_return_type: *Type = if (fn_header.return_type) |ret| ret.comptime_value.?.type else checker.type_id(.void);

        const actual_return_type: *Type = actual_return_type: {
            const return_value_node: *Ast.Node = return_statement.return_value orelse {
                break :actual_return_type checker.type_id(.void);
            };
            try checker.analyze(return_value_node);
            break :actual_return_type return_value_node.type.?;
        };

        if (!checker.is_implicit_cast_possible(.{ .to = expected_return_type, .from = actual_return_type })) {
            checker.reporter.err(.loc(checker.ast.loc_of(node)), "Returning '{f}' from a function with return type '{f}'.", .{ checker.fmt_type(actual_return_type), checker.fmt_type(expected_return_type) });
            if (fn_header.return_type) |return_type_decl| {
                checker.reporter.help(.loc(checker.ast.loc_of(return_type_decl)), "Return type '{f}' is declared here:", .{checker.fmt_type(expected_return_type)});
            } else {
                const span: TokenSpan = .init(fn_header_node.span.end, fn_header_node.span.end.plus(1));
                const loc = checker.ast.loc_of(span);
                checker.reporter.help(.loc(loc), "Return type '{f}' is implitly declared here.", .{checker.fmt_type(expected_return_type)});
            }
            return InnerError.already_reported;
        }

        annotate(node, .{
            .type = checker.type_id(.never),
            .value_kind = .lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_type_slice(checker: *TypeChecker, node: *Ast.Node, type_slice: Ast.TypeSlice) InnerError!void {
        assert(node.data == .type_slice);
        const child_type: *Type = try checker.analyze_type(type_slice.child_type);
        const slice_type: *Type = checker.type_id(.{ .slice = .{ .child = child_type } });
        annotate(node, .{
            .type = checker.type_id(.type),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .type = slice_type },
        });
    }

    fn analyze_string_literal(checker: *TypeChecker, node: *Ast.Node) InnerError!void {
        assert(node.data == .string_literal);
        const string_type: *Type = checker.type_id(.{ .slice = .{ .child = checker.type_id(.i64) } });
        annotate(node, .{
            .type = string_type,
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_address_of(
        checker: *TypeChecker,
        node: *Ast.Node,
        addressof: Ast.AddressOf,
    ) InnerError!void {
        assert(node.data == .pointer_to);
        try checker.analyze(addressof.child);

        switch (addressof.child.type.?.*) {
            .type => {
                var comptime_value: ?ComptimeValue = null;
                if (addressof.child.comptime_value) |child_value| {
                    const pointer_to_child: Type = .{ .pointer = .{ .child = child_value.type } };
                    comptime_value = .{ .type = checker.type_id(pointer_to_child) };
                }
                annotate(node, .{
                    .type = checker.type_id(.type),
                    .value_kind = .non_lvalue,
                    .comptime_value = comptime_value,
                });
                return;
            },
            else => {
                if (addressof.child.value_kind != .lvalue) {
                    const loc = checker.ast.loc_of(node);
                    checker.reporter.err(.loc(loc), "Cannot take address of a non-lvalue.", .{});
                    return InnerError.already_reported;
                }
                const new_type: Type = .{ .pointer = .{ .child = addressof.child.type.? } };
                annotate(node, .{
                    .type = checker.type_id(new_type),
                    .value_kind = .non_lvalue,
                    .comptime_value = null,
                });
                return;
            },
        }
    }

    fn analyze_unary_op(checker: *TypeChecker, node: *Ast.Node, unary_op: Ast.UnaryOp) InnerError!void {
        assert(node.data == .unary_op);

        try checker.analyze(unary_op.operand);

        var unary_op_value: ?ComptimeValue = null;

        switch (unary_op.kind) {
            inline .plus, .minus, .bit_negate => |arith_op_kind| {
                _ = try checker.check_type_tags(unary_op.operand, &.{.i64});

                // Compute comptime value
                if (unary_op.operand.comptime_value) |comptime_value| switch (comptime_value) {
                    .integer => |value| switch (arith_op_kind) {
                        .plus => unary_op_value = .{ .integer = value },
                        .bit_negate => unary_op_value = .{ .integer = ~value },
                        .minus => {
                            var new_value: ComptimeValue.Integer = value;
                            new_value = std.math.negate(new_value) catch {
                                const loc = checker.ast.loc_of(node);
                                checker.reporter.err(.loc(loc), "Cannot represent the value -{d} with the type '{f}'.", .{ new_value, checker.fmt_type(unary_op.operand.type.?) });
                                return InnerError.already_reported;
                            };
                            unary_op_value = .{ .integer = new_value };
                        },
                        else => comptime unreachable,
                    },
                    else => |unexpected| std.debug.panic("Unreachable case '{t}' due to checked type tag above.", .{unexpected}),
                };
            },
            .logic_not => {
                _ = try checker.check_type_tags(unary_op.operand, &.{.bool});

                if (unary_op.operand.comptime_value) |comptime_value| {
                    switch (comptime_value) {
                        .boolean => |value| unary_op_value = .{ .boolean = !value },
                        else => @panic("We checked the type is bool above"),
                    }
                }
            },
        }

        annotate(node, .{
            .type = unary_op.operand.type.?,
            .value_kind = .non_lvalue,
            .comptime_value = unary_op_value,
        });
    }

    fn analyze_identifier(checker: *TypeChecker, node: *Ast.Node) InnerError!void {
        assert(node.data == .identifier);

        const identifier: Symbol = checker.get_symbol(node);
        const symbol_data = checker.lexical_context.find_symbol(identifier) orelse {
            const loc = checker.ast.loc_of(node);
            checker.reporter.err(.loc(loc), "Unknown identifer '{s}' :(", .{checker.ast.text_at(loc)});
            return InnerError.already_reported;
        };
        annotate(node, .{
            .type = symbol_data.type,
            .value_kind = .lvalue,
            .comptime_value = symbol_data.comptime_value,
        });
    }

    fn analyze_block(checker: *TypeChecker, node: *Ast.Node, block: Ast.Block) InnerError!void {
        var scope_guard = checker.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer scope_guard.end_scope();

        for (block.statements) |*statement| {
            try checker.analyze(statement);
        }

        var annotation = AnnotateOptions{
            .type = checker.type_id(.void),
            .value_kind = .non_lvalue,
            .comptime_value = null,
        };
        if (block.value_statement()) |value_node| {
            annotation = .{
                .type = value_node.type.?,
                .value_kind = .non_lvalue,
                .comptime_value = value_node.comptime_value,
            };
        }
        annotate(node, annotation);
    }

    fn analyze_function_literal(
        checker: *TypeChecker,
        node: *Ast.Node,
        function_literal: Ast.FunctionLiteral,
    ) InnerError!void {
        assert(node.data == .function_literal);

        var scope_guard = checker.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer scope_guard.end_scope();

        const header = function_literal.header.data.function_header;

        const parameter_types = checker.arena.alloc(*Type, header.params.len) catch |oom| oom_panic(oom);

        // Register parameter identifiers into the lexical scope
        for (header.params, parameter_types) |*parameter_node, *result_parameter_type| {
            const parameter = parameter_node.data.parameter;

            try checker.analyze(parameter.type);
            _ = try checker.check_type_tags(parameter.type, &.{.type});
            const parameters_type: *Type = parameter.type.comptime_value.?.type;
            result_parameter_type.* = parameters_type;

            const identifier_token: frontend.TokenId = parameter.identifier orelse {
                // The parameter is unnamed => we don't have to register any identifier
                continue;
            };
            const identifier: Symbol = checker.get_symbol(identifier_token);

            const data: LexicalContext.SymbolData = .init(parameters_type, parameter_node, null);
            const register_result = checker.lexical_context.register_symbol(identifier, data) catch |oom| oom_panic(oom);
            switch (register_result) {
                .ok => {},
                .duplicate => |duplicate| {
                    const identifier_text = checker.get_symbol_text(identifier);
                    if (duplicate.declaration_node) |decl_node| {
                        checker.reporter.err(.loc(checker.ast.loc_of(identifier_token)), "Duplicate parameter '{s}'.", .{identifier_text});
                        checker.reporter.err(.loc(checker.ast.loc_of(decl_node)), "Parameter with the identifier '{s}' has already been declared here:", .{identifier_text});
                    } else {
                        checker.reporter.err(.loc(checker.ast.loc_of(identifier_token)), "Parameter '{s}' shadows a builtin with the same name.", .{identifier_text});
                    }
                    return InnerError.already_reported;
                },
            }
        }

        const return_type: *Type = return_type: {
            const return_type_node: *Ast.Node = header.return_type orelse break :return_type checker.type_id(.void);
            break :return_type try checker.analyze_type(return_type_node);
        };

        {
            const previous_fn_header = checker.current_fn_header;
            checker.current_fn_header = function_literal.header;
            try checker.analyze(function_literal.body);
            checker.current_fn_header = previous_fn_header;
        }

        const fn_id: FunctionId = checker.register_fn(FunctionDefinition{
            .ast = node,
            .parameter_types = parameter_types,
            .return_type = return_type,
            .name = null,
        });

        const function_literal_type: *Type = checker.type_id(.{ .function = fn_id });

        annotate(node, .{
            .type = function_literal_type,
            .value_kind = .non_lvalue,
            .comptime_value = .{ .function = fn_id },
        });
    }

    pub fn get_symbol_text(checker: *TypeChecker, symbol: Symbol) []const u8 {
        return checker.symbol_manager.text(symbol);
    }

    pub fn get_symbol(checker: *TypeChecker, piece_of_ast_or_string: anytype) Symbol {
        const T = @TypeOf(piece_of_ast_or_string);
        var text: []const u8 = undefined;
        if (comptime T == []const u8 or T == []u8) {
            text = piece_of_ast_or_string;
        } else {
            text = checker.ast.text_at(piece_of_ast_or_string);
        }
        const symbol = checker.symbol_manager.get(text) catch |oom| oom_panic(oom);
        return symbol;
    }

    fn analyze_type(checker: *TypeChecker, node: *Ast.Node) InnerError!*Type {
        try checker.analyze(node);
        _ = try checker.check_type_tags(node, &.{.type});
        return node.comptime_value.?.type;
    }

    fn analyze_declaration(
        checker: *TypeChecker,
        node: *Ast.Node,
        declaration: Ast.Declaration,
    ) InnerError!void {
        assert(node.data == .declaration);

        const identifier = checker.get_symbol(declaration.identifier);

        var maybe_decl_type: ?*Type = null;
        if (declaration.explicit_type) |type_node| {
            maybe_decl_type = try checker.analyze_type(type_node);
        }

        var comptime_value: ?ComptimeValue = null;

        if (declaration.inital_value) |initial_value_node| {
            try checker.analyze(initial_value_node);

            // Assign names to things that expect it.
            if (initial_value_node.comptime_value) |*value| {
                switch (value.*) {
                    .void, .integer, .boolean => {
                        // Do nothing
                    },
                    .type => |typ| switch (typ.*) {
                        .@"struct" => |*struct_info| {
                            if (struct_info.name == null) struct_info.name = identifier;
                        },
                        else => {},
                    },
                    .function => |fn_id| {
                        // The function can get name only if the declaration type was NOT specified.
                        // For example:
                        // ```
                        //      val myFoo: fn(bool) void  =  fn(b: bool) void {};
                        //                                   ^~~~~~~~~~~~~~~~~~~~ anonymous (unnamed) function
                        //
                        //      val myBar                 =  fn(b: bool) void {};
                        //                                   ^~~~~~~~~~~~~~~~~~~~ function named 'myBar'
                        // ```
                        if (declaration.explicit_type == null) {
                            const fn_def: *FunctionDefinition = checker.get_fn_ptr(fn_id);
                            if (fn_def.name == null) fn_def.name = identifier;
                        }
                    },
                }
                comptime_value = value.*;
            }

            // Deduce declaration type
            if (maybe_decl_type == null) maybe_decl_type = initial_value_node.type.?;
        }

        const decl_type: *Type = maybe_decl_type orelse {
            const loc = checker.ast.loc_of(declaration.identifier);
            const identifier_text = checker.get_symbol_text(identifier);
            checker.reporter.err(.loc(loc), "Could not deduce the type of '{s}', please annotate the type.", .{identifier_text});
            return InnerError.already_reported;
        };

        if (declaration.inital_value) |initial_value| {
            checker.check_implicit_typecast(decl_type, initial_value) catch |err| {
                const loc = checker.ast.loc_of(declaration.explicit_type.?);
                checker.reporter.help(.loc(loc), "Type '{f}' required from here:", .{checker.fmt_type(decl_type)});
                return err;
            };
        }

        switch (declaration.kind) {
            .val => {
                // TODO: check whether it is true that `comptime_value != null`
            },
            .@"var" => comptime_value = null,
        }

        const register_result = checker.lexical_context.register_symbol(
            identifier,
            .init(decl_type, node, comptime_value),
        ) catch |oom| oom_panic(oom);

        switch (register_result) {
            .ok => {},
            .duplicate => |duplicate| {
                const identifier_text = checker.get_symbol_text(identifier);
                const loc = checker.ast.loc_of(declaration.identifier);
                if (duplicate.declaration_node) |previous_declaration| {
                    checker.reporter.err(.loc(loc), "Duplicate definition of '{s}':", .{identifier_text});
                    checker.reporter.help(.loc(checker.ast.loc_of(previous_declaration)), "Previous definition of '{s}' is here:", .{identifier_text});
                } else {
                    checker.reporter.err(.loc(loc), "The identifier '{s}' shadows a builtin of the same name.", .{identifier_text});
                }
                return InnerError.already_reported;
            },
        }

        annotate(node, .{
            .type = checker.type_id(.void),
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn coerce(checker: *TypeChecker, node_ptr: **Ast.Node, target_type: *Type) InnerError!void {
        const maybe_coersion: ?Coersion = checker.get_coersion(.{
            .to = target_type,
            .from = node_ptr.*.type.?,
        }) catch {
            checker.reporter.err(
                .loc(checker.ast.loc_of(node_ptr.*)),
                "Cannot coerce this expression (which has type '{f}') into the required type '{f}'.",
                .{ checker.fmt_type(node_ptr.*.type.?), checker.fmt_type(target_type) },
            );
            return InnerError.already_reported;
        };

        const coersion: Coersion = maybe_coersion orelse {
            // No coersion is required
            return;
        };

        const coersion_node: *Ast.Node = checker.arena.create(Ast.Node) catch |oom| oom_panic(oom);
        coersion_node.* = Ast.Node{
            .span = node_ptr.*.span,
            .data = .{ .implicit_coersion = Ast.ImplicitCoersion{
                .coersion = coersion,
                .from_expr = node_ptr.*,
            } },
            .type = target_type,
            .value_kind = switch (coersion) {
                .from_never => .non_lvalue,
                .fn_to_fn_pointer => .non_lvalue,
            },
            .comptime_value = switch (coersion) {
                .from_never => null,
                .fn_to_fn_pointer => null,
            },
        };
        node_ptr.* = coersion_node;
    }

    /// Returns `null` when the coersion would have been an identity.
    fn get_coersion(checker: *TypeChecker, options: struct { to: *Type, from: *Type }) error{coersion_impossible}!?Coersion {
        const to = options.to;
        const from = options.from;

        if (from == to) return null;

        // The 'never' type coerces into any other type.
        if (from.* == .never) return Coersion.from_never;

        // Functions can coerce into function pointers.
        if (from.* == .function and to.* == .function_pointer) {
            const def = checker.get_fn(from.function);
            const ptr = to.function_pointer;
            if (ptr.return_type != def.return_type) return Coersion.from_never;
            const same_param_types: bool = std.mem.eql(*Type, def.parameter_types, ptr.parameter_types);
            if (same_param_types) return Coersion.fn_to_fn_pointer;
            return null;
        }

        // TODO: We should handle different integer types with implicit casting, if we end-up with multiple integer types

        return null;
    }

    fn try_finding_common_coersion_supertype(checker: *TypeChecker, type1: *Type, type2: *Type) ?*Type {
        if (type1 == type2) return type1;

        if (type1.* == .never) return type2;
        if (type2.* == .never) return type1;

        check_function_pointer_coercion: {
            var maybe_function: ?*Type = null;
            if (type1.* == .function) maybe_function = type1;
            if (type2.* == .function) maybe_function = type2;
            const function: *Type = maybe_function orelse break :check_function_pointer_coercion;

            var maybe_fn_pointer: ?*Type = null;
            if (type1.* == .function_pointer) maybe_fn_pointer = type1;
            if (type2.* == .function_pointer) maybe_fn_pointer = type2;
            const fn_pointer: *Type = maybe_fn_pointer orelse break :check_function_pointer_coercion;

            const def = checker.get_fn(function.function);
            const ptr = fn_pointer.function_pointer;
            if (ptr.return_type != def.return_type) return null;
            const same_param_types: bool = std.mem.eql(*Type, def.parameter_types, ptr.parameter_types);
            if (same_param_types) return fn_pointer;
            return null;
        }

        return null;
    }

    fn is_implicit_cast_possible(checker: *TypeChecker, options: struct { to: *Type, from: *Type }) bool {
        const to = options.to;
        const from = options.from;

        if (from == to) return true;

        // The 'never' type coerces into any other type.
        if (from.* == .never) return true;

        // Functions can coerce into function pointers.
        if (from.* == .function and to.* == .function_pointer) {
            const def = checker.get_fn(from.function);
            const ptr = to.function_pointer;
            if (ptr.return_type != def.return_type) return false;
            return std.mem.eql(*Type, def.parameter_types, ptr.parameter_types);
        }

        // TODO: We should handle different integer types with implicit casting, if we end-up with multiple integer types

        return false;
    }

    fn check_implicit_typecast(
        checker: *TypeChecker,
        destination_type: *Type,
        source: *Ast.Node,
    ) InnerError!void {
        if (checker.is_implicit_cast_possible(.{ .from = source.type.?, .to = destination_type })) {
            return;
        }

        const loc = checker.ast.loc_of(source);
        checker.reporter.err(.loc(loc), "Type mismatch, expected '{f}', got '{f}'.", .{
            checker.fmt_type(destination_type),
            checker.fmt_type(source.type.?),
        });
        return InnerError.already_reported;
    }

    fn analyze_binary_op(
        checker: *TypeChecker,
        node: *Ast.Node,
        binary_op: Ast.BinaryOp,
    ) InnerError!void {
        const lhs: *Ast.Node = binary_op.lhs;
        const rhs: *Ast.Node = binary_op.rhs;

        try checker.analyze(lhs);
        try checker.analyze(rhs);

        // TODO: Compute the comptime-value below
        var result_comptime_value: ?ComptimeValue = null;
        _ = &result_comptime_value;
        const result_type: *Type = get_result_type: switch (binary_op.kind) {
            inline .add, .sub => |op_kind| {
                const lhs_type = try checker.check_type_tags(lhs, &.{ .i64, .pointer });
                _ = try checker.check_type_tags(rhs, &.{.i64});

                // Compute comptime-value
                switch (lhs_type) {
                    .i64 => {
                        _ = op_kind;
                        // TODO:
                        // if (lhs.comptime_value) |lhs_value| if (rhs.comptime_value) |rhs_value| {
                        //     const result: i64 = switch (comptime op_kind) {
                        //         .add => std.math.add(i64, lhs_value.integer, rhs_value.integer) catch {
                        //             return InnerError.already_reported;
                        //         },
                        //         .sub => std.math.sub(i64, lhs_value.integer, rhs_value.integer) catch {
                        //             return InnerError.already_reported;
                        //         },
                        //         else => comptime unreachable,
                        //     };
                        //     result_comptime_value = .{ .integer = result };
                        // };
                    },
                    .pointer => {}, // Nothing to do
                }

                break :get_result_type lhs.type.?;
            },

            .mul,
            .div,
            .mod,
            .bit_and,
            .bit_or,
            .bit_xor,
            => {
                _ = try checker.check_type_tags(lhs, &.{.i64});
                _ = try checker.check_type_tags(rhs, &.{.i64});
                break :get_result_type lhs.type.?;
            },

            .cmp_eq,
            .cmp_neq,
            => {
                const common_supertype = try_finding_common_coersion_supertype(checker, lhs.type.?, rhs.type.?);
                if (common_supertype == null) {
                    checker.reporter.err(.loc(checker.ast.loc_of(node)), "Cannot compare types '{f}' and '{f}'.", .{
                        checker.fmt_type(lhs.type.?),
                        checker.fmt_type(rhs.type.?),
                    });
                    return InnerError.already_reported;
                }
                break :get_result_type checker.type_id(.bool);
            },

            .logic_and,
            .logic_or,
            => {
                _ = try checker.check_type_tags(lhs, &.{.bool});
                _ = try checker.check_type_tags(rhs, &.{.bool});
                break :get_result_type checker.type_id(.bool);
            },

            .cmp_lt,
            .cmp_gt,
            .cmp_lteq,
            .cmp_gteq,
            => {
                _ = try checker.check_type_tags(lhs, &.{.i64});
                _ = try checker.check_type_tags(rhs, &.{.i64});
                break :get_result_type checker.type_id(.bool);
            },

            .array_access,
            => {
                const loc = checker.ast.loc_of(node);
                return checker.todo(.loc(loc), "Analyze binary expression of kind '{t}'", .{binary_op.kind});
            },
        };

        annotate(node, .{
            .type = result_type,
            .value_kind = .non_lvalue,
            .comptime_value = result_comptime_value,
        });
    }

    fn check_type_tags(
        checker: *TypeChecker,
        node: *Ast.Node,
        comptime expected_tags: []const Type.Tag,
    ) InnerError!UnionSubsetOf(Type, expected_tags) {
        comptime assert(expected_tags.len != 0);
        const TypeInfoSubset = UnionSubsetOf(Type, expected_tags);

        const actual_type: *Type = node.type.?;
        inline for (expected_tags) |tag| {
            if (actual_type.* == tag) {
                const PayloadType = @FieldType(Type, @tagName(tag));
                const payload: PayloadType = @field(actual_type.*, @tagName(tag));
                return @unionInit(TypeInfoSubset, @tagName(tag), payload);
            }
        }

        const loc = checker.ast.loc_of(node);
        checker.reporter.err(
            .loc(loc),
            "This expression has unexpected type '{f}', expected {f}.",
            .{
                checker.fmt_type(actual_type),
                // Yummers (custom format struct to to print the expected tags)
                (struct {
                    pub fn format(_: @This(), w: *std.Io.Writer) std.Io.Writer.Error!void {
                        if (expected_tags.len > 1) {
                            try w.print("one of: ", .{});
                        }
                        for (expected_tags, 0..) |tag, idx| {
                            if (idx != 0) try w.print(", ", .{});
                            try w.print("{t}", .{tag});
                        }
                    }
                }){},
            },
        );

        return InnerError.already_reported; // Yup, "an error" has been reported xd
    }

    pub fn fmt_type(checker: *TypeChecker, typ: *Type) FmtType {
        return FmtType{ .checker = checker, .typ = typ };
    }

    pub const FmtType = struct {
        checker: *TypeChecker,
        typ: *Type,
        pub fn format(self: FmtType, w: *std.Io.Writer) std.Io.Writer.Error!void {
            switch (self.typ.*) {
                .i64,
                .void,
                .bool,
                .null,
                .type,
                .never,
                => try w.print("{t}", .{self.typ.*}),
                .pointer => |pointer| {
                    try w.print("^{f}", .{self.checker.fmt_type(pointer.child)});
                },
                .function_pointer => |function_ptr| {
                    try w.print("fn(", .{});
                    for (function_ptr.parameter_types, 0..) |parameter_type, idx| {
                        if (idx != 0) try w.print(", ", .{});
                        try w.print("{f}", .{self.checker.fmt_type(parameter_type)});
                    }
                    try w.print(") {f}", .{self.checker.fmt_type(function_ptr.return_type)});
                },
                .function => |fn_id| {
                    // We print function types in this format:
                    //      fn @anon32 (i64, bool) void
                    // or:
                    //      fn @main (i64, bool) void
                    try w.print("fn", .{});

                    const fn_def = self.checker.get_fn(fn_id);
                    if (fn_def.name) |fn_name_symbol| {
                        const fn_name: []const u8 = self.checker.get_symbol_text(fn_name_symbol);
                        try w.print(" @{s}", .{fn_name});
                    } else {
                        try w.print(" @anon{d}", .{fn_def.id.index});
                    }

                    try w.print("(", .{});
                    for (fn_def.parameter_types, 0..) |parameter_type, idx| {
                        if (idx != 0) try w.print(", ", .{});
                        try w.print("{f}", .{self.checker.fmt_type(parameter_type)});
                    }
                    try w.print(") {f}", .{self.checker.fmt_type(fn_def.return_type)});
                },
                .slice => |slice| {
                    try w.print("[]{f}", .{self.checker.fmt_type(slice.child)});
                },
                .@"struct" => |@"struct"| {
                    if (@"struct".name) |name| {
                        try w.print("struct {s}", .{self.checker.get_symbol_text(name)});
                    } else {
                        try w.print("struct {{ ", .{});
                        for (@"struct".members, 0..) |member, idx| {
                            if (idx != 0) try w.print(" ", .{});
                            try w.print("{s}: {f};", .{
                                self.checker.symbol_manager.text(member.name),
                                self.checker.fmt_type(member.type),
                            });
                        }
                        try w.print(" }}", .{});
                    }
                },
            }
        }
    };

    fn type_id(checker: *TypeChecker, typ: Type) *Type {
        switch (typ) {
            .@"struct",
            => {
                // All structs are of a unique type
                const typ_ptr: *Type = checker.arena.create(Type) catch |oom| oom_panic(oom);
                typ_ptr.* = typ;
                return typ_ptr;
            },

            .i64,
            .bool,
            .void,
            .null,
            .type,
            .pointer,
            .slice,
            .never,
            .function,
            .function_pointer,
            => {
                const gop = checker.types_lookup.getOrPut(checker.arena, @constCast(&typ)) catch |oom| oom_panic(oom);
                if (!gop.found_existing) {
                    const typ_ptr: *Type = checker.arena.create(Type) catch |oom| oom_panic(oom);
                    typ_ptr.* = typ;
                    gop.key_ptr.* = typ_ptr;
                }
                return gop.key_ptr.*;
            },
        }
    }

    fn analyze_integer_literal(checker: *TypeChecker, node: *Ast.Node) InnerError!void {
        assert(node.data.tag() == .integer_literal);

        const text: []const u8 = checker.ast.text_at(node);

        const value = std.fmt.parseInt(ComptimeValue.Integer, text, 10) catch |err| switch (err) {
            error.InvalidCharacter => std.debug.panic("The string '{s}' should not be an invalid integer literal.", .{text}),
            error.Overflow => {
                const loc = checker.ast.loc_of(node);
                checker.reporter.err(.loc(loc), "The value {s} is too big. Maximum for an integer literal is {d}.", .{ text, std.math.maxInt(ComptimeValue.Integer) });
                return InnerError.already_reported;
            },
        };

        annotate(node, .{
            .type = checker.type_id(.i64),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .integer = value },
        });
    }

    fn todo(checker: *TypeChecker, where: Reporter.Where, comptime fmt: []const u8, args: anytype) InnerError {
        checker.reporter.err(where, fmt, args);
        return InnerError.TODO;
    }

    pub const AnnotateOptions = struct {
        type: *Type,
        value_kind: ValueKind,
        comptime_value: ?ComptimeValue = null,
    };
    pub fn annotate(node: *Ast.Node, options: AnnotateOptions) void {
        assert(node.type == null);
        node.type = options.type;
        node.value_kind = options.value_kind;
        node.comptime_value = options.comptime_value;
    }

    // For semantic analysis of this Zig code
    comptime {
        for (@typeInfo(TypeChecker).@"struct".decls) |decl| {
            _ = &@field(TypeChecker, decl.name);
        }
    }
};

pub fn UnionSubsetOf(
    comptime TaggedUnion: type,
    comptime tags: []const (@typeInfo(TaggedUnion).@"union".tag_type.?),
) type {
    const FullTag = @typeInfo(TaggedUnion).@"union".tag_type.?;
    const TagInt = @typeInfo(FullTag).@"enum".tag_type;

    var field_names: [tags.len][]const u8 = undefined;
    var field_types: [tags.len]type = undefined;
    var field_tag_values: [tags.len]TagInt = undefined;
    for (tags, &field_names, &field_types, &field_tag_values) |tag, *field_name, *field_type, *field_tag_value| {
        field_name.* = @tagName(tag);
        field_type.* = @FieldType(TaggedUnion, @tagName(tag));
        field_tag_value.* = @intFromEnum(tag);
    }

    const Tag = @Enum(TagInt, .exhaustive, &field_names, &field_tag_values);
    const Subset = @Union(.auto, Tag, &field_names, &field_types, &@splat(.{ .@"align" = null }));

    return Subset;
}

pub inline fn oom_panic(_: Oom) noreturn {
    @branchHint(.cold);
    @panic("RUNTIME ERROR: Ran out of memory :(");
}

test "sema snapshot tests" {
    const snap = @import("snapshot_testing.zig");
    const test_options = @import("snapshot_test_options");

    const producer = struct {
        fn producer(input: []const u8, backing_allocator: std.mem.Allocator, out: *std.Io.Writer, err_out: *std.Io.Writer) anyerror!void {
            const source_code = input;
            var arena = std.heap.ArenaAllocator.init(backing_allocator);
            defer arena.deinit();
            const gpa = arena.allocator();

            const tokens: []const frontend.Token = try frontend.tokenize(
                .{ .gpa = gpa, .source_code = source_code },
            );
            var reporter = Reporter{
                .terminal = .{ .mode = .no_color, .writer = err_out },
                .source_code = source_code,
                .filepath = null,
            };
            var parser = frontend.Parser{
                .arena = gpa,
                .next_token_id = .{ .index = 0 },
                .nodes = .empty,
                .reporter = &reporter,
                .tokens = tokens,
            };
            const ast: Ast = parser.parse() catch |err| switch (err) {
                Oom.OutOfMemory => return err,
                frontend.ParseError.invalid_syntax => {
                    try err_out.print("Failed with error: {t}\n", .{err});
                    return;
                },
            };

            var interning_manager = SymbolManager{ .gpa = gpa };
            var lexical_context = LexicalContext.init(gpa);
            defer lexical_context.deinit_assert_empty();

            var type_checker = TypeChecker{
                .arena = arena.allocator(),
                .ast = ast,
                .symbol_manager = &interning_manager,
                .lexical_context = &lexical_context,
                .reporter = &reporter,
            };

            if (type_checker.type_check()) {
                try frontend.print_ast(gpa, .{ .mode = .no_color, .writer = out }, ast, &type_checker);
            } else |err| {
                try err_out.print("\n\nEncountered error: {t}.", .{err});
            }
        }
    }.producer;

    const options = test_options;
    try snap.run_snapshot_tests(.{
        .snapshots_dir = options.snapshots_dir ++ "/sema",
        .test_inputs_dir = options.test_inputs_dir ++ "/sema",
        .test_name = "semantic analysis",
        .producer = producer,
        .be_verbose = options.be_verbose,
        .show_diff = options.show_diff,
        .accept_new_snapshots = options.accept_new_snapshots,
    });
}
