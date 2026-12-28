const std = @import("std");
const assert = std.debug.assert;
const Oom = std.mem.Allocator.Error;

const ree = @import("root.zig");
const frontend = ree.frontend;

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

pub const BuiltinFunction = union(enum) {
    print: []Ast.Node,
    println: []Ast.Node,
    read_char: *Ast.Node,
    TypeOf: *Ast.Node,
    size_of: *Ast.Node,
    exit: *Ast.Node,

    pub const Tag = std.meta.Tag(BuiltinFunction);
    pub fn tag(builtin_function: BuiltinFunction) Tag {
        return std.meta.activeTag(builtin_function);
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
        pub fn header(fn_pointer: FunctionPointer) FnHeader {
            return .{
                .parameter_types = fn_pointer.parameter_types,
                .return_type = fn_pointer.return_type,
            };
        }
    };

    pub fn size(typ: *Type) i64 {
        return switch (typ.*) {
            .i64 => 8,
            .bool => 8, // Yuck, but what can you do in a toy-compiler :^)

            .pointer,
            .function_pointer,
            => 8,

            .slice => 16,

            .@"struct" => @panic("TODO: Figure out the size of structs"),

            .void => 0,
            .null => 0,
            .type => 0,
            .never => 0,
            .function => 0,
        };
    }
};

pub const FnHeader = struct {
    parameter_types: []*Type,
    return_type: *Type,

    pub fn eql(lhs: FnHeader, rhs: FnHeader) bool {
        return lhs.return_type == rhs.return_type and std.mem.eql(*Type, lhs.parameter_types, rhs.parameter_types);
    }
};

comptime {
    for (@typeInfo(Sema).@"struct".decls) |decl| {
        _ = &@field(Sema, decl.name);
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

    pub fn find_symbol(context: *LexicalContext, symbol: Symbol) ?*SymbolData {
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

        const boxed_data: *SymbolData = try context.gpa.create(SymbolData);
        errdefer context.gpa.destroy(boxed_data);
        boxed_data.* = data;

        const scope: *Scope = &context.scope_stack.items[context.scope_stack.items.len - 1];
        const gop = try scope.symbols.getOrPut(symbol);
        if (gop.found_existing) {
            context.gpa.destroy(boxed_data);
            return .{ .duplicate = gop.value_ptr.* };
        }
        gop.value_ptr.* = boxed_data;
        return .{ .ok = boxed_data };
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
        ok: *SymbolData,
        duplicate: *const SymbolData,
    };

    pub const Scope = struct {
        symbols: std.AutoHashMap(Symbol, *SymbolData),
    };
};

pub const SymbolData = struct {
    type: *Type,
    /// Guaranteed to be `Ast.Declaration` or `Ast.Parameter`.
    declaration_node: ?*Ast.Node,
    comptime_value: ?ComptimeValue,
    ir_value: ree.irgen.Ir.Value = undefined,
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

pub const ComptimeValue = union(enum) {
    void,
    integer: Integer,
    type: *Type,
    function: FunctionId,
    boolean: bool,

    pub const Integer = i64;

    pub fn as_integer(comptime_value: ComptimeValue) ?Integer {
        return switch (comptime_value) {
            .integer => |integer_value| integer_value,
            else => null,
        };
    }
    pub fn as_boolean(comptime_value: ComptimeValue) ?bool {
        return switch (comptime_value) {
            .boolean => |boolean_value| boolean_value,
            else => null,
        };
    }
};

const ComptimeValuePair: type = create_ComptimeValuePair: {
    // Yummy Zig's comptime :P
    const info = @typeInfo(ComptimeValue).@"union";
    var field_types: [info.fields.len]type = undefined;

    for (info.fields, &field_types) |source_field, *field| {
        field.* = struct { source_field.type, source_field.type };
    }

    break :create_ComptimeValuePair @Union( //
        .auto, std.meta.Tag(ComptimeValue), //
        std.meta.fieldNames(ComptimeValue), //
        &field_types, &@splat(.{ .@"align" = null }) //
    );
};
fn comptime_pair_of_same_value_kind(
    value1: ComptimeValue,
    value2: ComptimeValue,
) ?ComptimeValuePair {
    // Yummy Zig's inline else :P
    return switch (value1) {
        inline else => |payload1, tag| switch (value2) {
            tag => |payload2| @unionInit(
                ComptimeValuePair,
                @tagName(tag),
                .{ payload1, payload2 },
            ),
            inline else => null,
        },
    };
}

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
    /// Guaranteed to be `.function_literal`
    ast: *Ast.Node,
    as_ir_function: *ree.irgen.Ir.Function = undefined,

    pub fn header(fn_def: FunctionDefinition) FnHeader {
        return .{
            .parameter_types = fn_def.parameter_types,
            .return_type = fn_def.return_type,
        };
    }
};

pub const FunctionDefinitionWithId = struct {
    parameter_types: []*Type,
    return_type: *Type,
    name: ?Symbol,
    /// Guaranteed to be `.function_literal`
    ast: *Ast.Node,
    id: FunctionId,
    as_ir_function: *ree.irgen.Ir.Function = undefined,

    pub fn header(fn_def_with_id: FunctionDefinitionWithId) FnHeader {
        return .{
            .parameter_types = fn_def_with_id.parameter_types,
            .return_type = fn_def_with_id.return_type,
        };
    }
};

pub const Sema = struct {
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

    pub fn type_check(sema: *Sema) error{ type_check, TODO }!void {
        sema.analyze(sema.ast.root) catch |err| switch (err) {
            InnerError.already_reported => return error.type_check,
            InnerError.TODO => return error.TODO,
        };
    }

    pub fn get_fn_ptr(sema: Sema, fn_id: FunctionId) *FunctionDefinition {
        return &sema.function_definitions.items[fn_id.index];
    }
    pub fn get_fn(sema: Sema, fn_id: FunctionId) FunctionDefinitionWithId {
        const definition = sema.function_definitions.items[fn_id.index];
        return FunctionDefinitionWithId{
            .parameter_types = definition.parameter_types,
            .return_type = definition.return_type,
            .ast = definition.ast,
            .name = definition.name,
            .id = fn_id,
            .as_ir_function = definition.as_ir_function,
        };
    }
    pub fn register_fn(sema: *Sema, fn_def: FunctionDefinition) FunctionId {
        sema.function_definitions.append(sema.arena, fn_def) catch |oom| oom_panic(oom);
        return .from_int(@intCast(sema.function_definitions.items.len - 1));
    }

    fn analyze(sema: *Sema, node: *Ast.Node) InnerError!void {
        return switch (node.data) {
            .root => sema.analyze_root(node),

            // === Expressions ===
            .integer_literal => sema.analyze_integer_literal(node),
            .string_literal => sema.analyze_string_literal(node),
            .function_literal => sema.analyze_function_literal(node),
            // .struct_literal => TODO
            .identifier => sema.analyze_identifier(node),
            .binary_op => sema.analyze_binary_op(node),
            .unary_op => sema.analyze_unary_op(node),
            .function_call => sema.analyze_function_call(node),
            .parentheses => sema.analyze_parenthesis(node),
            // .field_access => TODO
            .@"if" => sema.analyze_if(node),
            // .deref => TODO,
            .return_statement => sema.analyze_return_statement(node),
            .pointer_to => sema.analyze_pointer_to(node),
            .builtin_call => sema.analyze_builtin_call(node),

            // === Statements ===
            .declaration => sema.analyze_declaration(node),
            .block => sema.analyze_block(node),
            .assignment => sema.analyze_assignment(node),
            // .assign_arith_op => TODO,
            // .@"while" => TODO,

            // === Types ===
            .type_slice => sema.analyze_type_slice(node),
            .type_function_ptr => sema.analyze_type_function_ptr(node),
            // .type_struct => TODO

            // === Msc ===
            .function_header => @panic("Unexpected node type"),
            .parameter => @panic("Unexpected node type"),
            .implicit_coersion => @panic("Unexpected node type implicit coersion - this node should not be present in the AST"),

            else => |_, tag| {
                sema.reporter.err(sema.loc_of(node), "TODO: semantic analysis of '{t}'", .{tag});
                return InnerError.already_reported;
            },
        };
    }

    fn analyze_builtin_call(sema: *Sema, node: *Ast.Node) InnerError!void {
        const builtin_call = &node.data.builtin_call;

        const builtin_name: []const u8 = sema.ast.text_at(builtin_call.builtin_identifier);
        assert(builtin_name.len >= 2);
        assert(builtin_name[0] == '@');

        var maybe_builtin_function: ?BuiltinFunction = null;

        const fields = @typeInfo(BuiltinFunction).@"union".fields;
        inline for (fields) |field| {
            if (str_eq(builtin_name[1..], field.name)) {
                switch (field.type) {
                    *Ast.Node => {
                        if (builtin_call.args.len != 1) {
                            sema.reporter.err(sema.loc_of(node), "The builtin '@{s}' expects a single argument, but got {d} arguments.", .{ builtin_name, builtin_call.args.len });
                            return InnerError.already_reported;
                        }
                        maybe_builtin_function = @unionInit(BuiltinFunction, field.name, &builtin_call.args[0]);
                    },
                    []Ast.Node => maybe_builtin_function = @unionInit(BuiltinFunction, field.name, builtin_call.args),
                    else => @compileError("Unexpected type '" ++ @typeName(field.type) ++ "'"),
                }
            }
        }

        const builtin_function = maybe_builtin_function orelse {
            sema.reporter.err(sema.loc_of(node), "Unknown builtin '@{s}'.", .{builtin_name});
            comptime var all_builtins_str: []const u8 = "";
            comptime for (std.meta.fieldNames(BuiltinFunction), 0..) |name, idx| {
                if (idx != 0) all_builtins_str = all_builtins_str ++ ", ";
                all_builtins_str = all_builtins_str ++ "@" ++ name;
            };
            sema.reporter.help(.no_location, "Available builtins are: {s}", .{all_builtins_str});
            return InnerError.already_reported;
        };

        builtin_call.resolved_sema_function = builtin_function;

        switch (builtin_function) {
            .print, .println => |args| {
                var encountered_never = false;
                for (args) |*arg| {
                    try sema.analyze(arg);
                    if (arg.type.?.* == .never) encountered_never = true;
                }
                annotate(node, .{
                    .type = sema.type_id(if (encountered_never) .never else .void),
                    .value_kind = .non_lvalue,
                    .comptime_value = null,
                });
            },
            .read_char => |arg, tag| {
                try sema.analyze(arg);
                if (arg.type != sema.type_id(.{ .pointer = .{ .child = sema.type_id(.i64) } })) {
                    sema.reporter.err(sema.loc_of(arg), "The builtin '@{t}' takes in a '^i64', got '{f}'", .{ tag, sema.fmt_type(arg.type) });
                    return InnerError.already_reported;
                }
                annotate(node, .{
                    .type = sema.type_id(.bool),
                    .value_kind = .non_lvalue,
                    .comptime_value = null,
                });
            },
            .TypeOf => |arg| {
                try sema.analyze(arg);
                annotate(node, .{
                    .type = sema.type_id(.type),
                    .value_kind = .non_lvalue,
                    .comptime_value = .{ .type = arg.type.? },
                });
            },
            .size_of => |arg, tag| {
                try sema.analyze(arg);
                if (arg.type != sema.type_id(.type)) {
                    sema.reporter.err(sema.loc_of(arg), "The builtin '@{t}' takes in an expression of type 'type', the expression '{s}' has the type '{f}'", .{
                        tag,
                        sema.ast.text_at(arg),
                        sema.fmt_type(arg.type),
                    });
                    sema.reporter.help(.no_location, "You can wrap the expression into the '@{[typeof]s}' builtin, like this:  '@{[sizeof]s}(@{[typeof]s}({[expr]s}))'", .{
                        .typeof = @tagName(BuiltinFunction.TypeOf),
                        .sizeof = @tagName(BuiltinFunction.size_of),
                        .expr = sema.ast.text_at(arg),
                    });
                    return InnerError.already_reported;
                }
                annotate(node, .{
                    .type = sema.type_id(.i64),
                    .value_kind = .non_lvalue,
                    .comptime_value = .{ .integer = arg.comptime_value.?.type.size() },
                });
            },
            .exit => |arg, tag| {
                try sema.analyze(arg);
                if (arg.type != sema.type_id(.i64)) {
                    sema.reporter.err(sema.loc_of(arg), "The builtin '@{t}' takes in 'i64', but got '{f}'", .{ tag, sema.fmt_type(arg.type) });
                    return InnerError.already_reported;
                }
                annotate(node, .{
                    .type = sema.type_id(.never),
                    .value_kind = .lvalue,
                    .comptime_value = null, // Yup, this definitelly does not have comptime value, the side-effect of '@exit(..)' is a pretty big one xd
                });
            },
        }

        assert(node.type != null); // The builtin call has been analyzed and anotated.
    }

    fn analyze_assignment(sema: *Sema, node: *Ast.Node) InnerError!void {
        const assignment: *Ast.Assignment = &node.data.assignment;
        try sema.analyze(assignment.dest);

        switch (assignment.dest.value_kind) {
            .lvalue => {
                // Ok, that's what we expect
            },
            .non_lvalue => {
                const loc = sema.loc_of(assignment.dest);
                sema.reporter.err(loc, "Cannot assign into this expression.", .{});
                return InnerError.already_reported;
            },
        }

        try sema.analyze(assignment.src);
        try sema.coerce(&assignment.src, assignment.dest.type.?);

        annotate(node, .{
            .type = sema.type_id(.void),
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_parenthesis(sema: *Sema, node: *Ast.Node) InnerError!void {
        const parentheses = node.data.parentheses;
        try sema.analyze(parentheses.inner);
        annotate(node, .from_annotated_node(parentheses.inner));
    }

    fn analyze_if(sema: *Sema, node: *Ast.Node) InnerError!void {
        const if_info: *Ast.If = &node.data.@"if";

        try sema.analyze(if_info.condition);
        _ = try sema.expect_type_tag(if_info.condition, &.{.bool});

        try sema.analyze(if_info.then_value);

        var value_kind: ValueKind = .non_lvalue;
        var comptime_value: ?ComptimeValue = null;
        var result_type: *Type = sema.type_id(.void);

        if (if_info.else_value) |*else_value| {
            try sema.analyze(else_value.*);

            const coersion_target_type = sema.get_common_coersion_upper_bound_type(if_info.then_value.type.?, else_value.*.type.?) orelse {
                sema.reporter.err(sema.loc_of(node), "The branches in this 'if' have types '{f}' and '{f}', which cannot coerce into each other.", .{
                    sema.fmt_type(if_info.then_value.type),
                    sema.fmt_type(else_value.*.type),
                });
                return InnerError.already_reported;
            };

            sema.coerce(else_value, coersion_target_type) catch @panic("This coersion should always succeed");
            sema.coerce(&if_info.then_value, coersion_target_type) catch @panic("This coersion should always succeed");

            result_type = coersion_target_type;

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
            _ = sema.expect_type_tag(if_info.then_value, &.{ .void, .never }) catch |err| {
                sema.reporter.info(.no_location, "The then-branch of 'if' without an else-branch must have a type void.", .{});
                return err;
            };
        }

        annotate(node, .{
            .type = result_type,
            .value_kind = value_kind,
            .comptime_value = comptime_value,
        });
    }

    fn analyze_type_function_ptr(sema: *Sema, node: *Ast.Node) InnerError!void {
        const header_node = node.data.type_function_ptr.header;
        const header: *Ast.FunctionHeader = header_node.data.function_header;

        const parameter_types: []*Type = sema.arena.alloc(*Type, header.params.len) catch |oom| oom_panic(oom);
        for (header.params, parameter_types) |*param_node, *result_param_type| {
            result_param_type.* = try sema.analyze_type(param_node.data.parameter.type);
        }
        var return_type: *Type = sema.type_id(.void);
        if (header.return_type) |explicit_return_type| {
            return_type = try sema.analyze_type(explicit_return_type);
        }

        const function_pointer_type: *Type = sema.type_id(.{ .function_pointer = .{
            .parameter_types = parameter_types,
            .return_type = return_type,
        } });

        annotate(node, .{
            .type = sema.type_id(.type),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .type = function_pointer_type },
        });
    }

    fn analyze_root(sema: *Sema, node: *Ast.Node) InnerError!void {
        const root: *Ast.Root = &node.data.root;

        var builtins_scope_guard = sema.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer builtins_scope_guard.end_scope();

        const builtin_values: []const struct { []const u8, ComptimeValue } = &.{
            .{ "void", .{ .type = sema.type_id(.void) } },
            .{ "i64", .{ .type = sema.type_id(.i64) } },
            .{ "bool", .{ .type = sema.type_id(.bool) } },
            .{ "type", .{ .type = sema.type_id(.type) } },
            .{ "never", .{ .type = sema.type_id(.never) } },
            .{ "true", .{ .boolean = true } },
            .{ "false", .{ .boolean = false } },
        };
        for (builtin_values) |builtin_type| {
            const identifier, const value = builtin_type;
            const data: SymbolData = switch (value) {
                .type => .init(sema.type_id(.type), null, value),
                .boolean => .init(sema.type_id(.bool), null, value),
                .integer, .function, .void => unreachable,
            };
            const register_result = sema.lexical_context.register_symbol(
                sema.get_symbol(identifier),
                data,
            ) catch |oom| oom_panic(oom);
            assert(register_result == .ok);
        }

        var globals_scope_guard = sema.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer globals_scope_guard.end_scope();

        for (root.declarations) |*decl| {
            try sema.analyze(decl);
        }
    }

    fn analyze_function_call(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const function_call: *Ast.FunctionCall = &node.data.function_call;

        try sema.analyze(function_call.function);
        const parameter_types: []*Type, const return_type: *Type = switch (function_call.function.type.?.*) {
            .function => |fn_id| blk: {
                const fn_def = sema.get_fn(fn_id);
                break :blk .{ fn_def.parameter_types, fn_def.return_type };
            },
            .function_pointer => |function_ptr| .{ function_ptr.parameter_types, function_ptr.return_type },
            // TODO: also consider `never` as a callable type
            // .never => TODO
            else => |*unexpected_type| {
                sema.reporter.err(sema.loc_of(function_call.function), "This expression has the type '{f}', which cannot be called as a function.", .{sema.fmt_type(unexpected_type)});
                return InnerError.already_reported;
            },
        };

        var got_arguments_error: bool = false;

        if (parameter_types.len != function_call.args.len) {
            sema.reporter.err(sema.loc_of(node), "There are {d} arguments, but the function expects {d}.", .{ parameter_types.len, function_call.args.len });
            got_arguments_error = true;
        }
        const len = @min(function_call.args.len, parameter_types.len);
        for (function_call.args[0..len], parameter_types[0..len]) |*argument, expected_type| {
            try sema.analyze(argument);
            sema.check_implicit_typecast(expected_type, argument) catch |err| {
                if (err == InnerError.already_reported) {
                    got_arguments_error = true;
                } else {
                    return err;
                }
            };
        }
        for (function_call.args[len..]) |*argument| {
            try sema.analyze(argument);
        }

        if (got_arguments_error) {
            if (function_call.function.comptime_value) |function| {
                const fn_def = sema.get_fn(function.function);
                const definition_header = fn_def.ast.data.function_literal.header;
                sema.reporter.help(sema.loc_of(definition_header), "The function is defined here:", .{});
            }
            return InnerError.already_reported;
        }

        annotate(node, .{
            .type = return_type,
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_return_statement(sema: *Sema, node: *Ast.Node) InnerError!void {
        const return_statement: *Ast.Return = &node.data.return_statement;

        const fn_header_node: *Ast.Node = sema.current_fn_header orelse {
            sema.reporter.err(sema.loc_of(node), "A 'return' outside of any function, what are you returning from? o.O", .{});
            return InnerError.already_reported;
        };
        const fn_header: *Ast.FunctionHeader = fn_header_node.data.function_header;
        const expected_return_type: *Type = if (fn_header.return_type) |ret| ret.comptime_value.?.type else sema.type_id(.void);

        const actual_return_type: *Type = actual_return_type: {
            const return_value_node: *Ast.Node = return_statement.return_value orelse {
                break :actual_return_type sema.type_id(.void);
            };
            try sema.analyze(return_value_node);
            break :actual_return_type return_value_node.type.?;
        };

        const coersion = sema.get_coersion(.{ .to = expected_return_type, .from = actual_return_type }) catch |err| {
            comptime assert(@TypeOf(err) == error{coersion_impossible});

            sema.reporter.err(sema.loc_of(node), "Returning '{f}' from a function with return type '{f}'.", .{ sema.fmt_type(actual_return_type), sema.fmt_type(expected_return_type) });
            if (fn_header.return_type) |return_type_decl| {
                sema.reporter.help(sema.loc_of(return_type_decl), "Return type '{f}' is declared here:", .{sema.fmt_type(expected_return_type)});
            } else {
                const span: TokenSpan = .init(fn_header_node.span.end, fn_header_node.span.end.plus(1));
                sema.reporter.help(sema.loc_of(span), "Return type '{f}' is implitly declared here.", .{sema.fmt_type(expected_return_type)});
            }

            return InnerError.already_reported;
        };

        if (return_statement.return_value) |*return_value_node| {
            sema.apply_coersion(return_value_node, coersion, expected_return_type);
        }

        annotate(node, .{
            .type = sema.type_id(.never),
            .value_kind = .lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_type_slice(sema: *Sema, node: *Ast.Node) InnerError!void {
        const type_slice: *Ast.TypeSlice = &node.data.type_slice;
        const child_type: *Type = try sema.analyze_type(type_slice.child_type);
        const slice_type: *Type = sema.type_id(.{ .slice = .{ .child = child_type } });
        annotate(node, .{
            .type = sema.type_id(.type),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .type = slice_type },
        });
    }

    fn analyze_string_literal(sema: *Sema, node: *Ast.Node) InnerError!void {
        assert(node.data == .string_literal);
        const string_type: *Type = sema.type_id(.{ .slice = .{ .child = sema.type_id(.i64) } });
        annotate(node, .{
            .type = string_type,
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn analyze_pointer_to(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const addressof: Ast.AddressOf = node.data.pointer_to;
        try sema.analyze(addressof.child);

        switch (addressof.child.type.?.*) {
            .type => {
                var comptime_value: ?ComptimeValue = null;
                if (addressof.child.comptime_value) |child_value| {
                    const pointer_to_child: Type = .{ .pointer = .{ .child = child_value.type } };
                    comptime_value = .{ .type = sema.type_id(pointer_to_child) };
                }
                annotate(node, .{
                    .type = sema.type_id(.type),
                    .value_kind = .non_lvalue,
                    .comptime_value = comptime_value,
                });
                return;
            },
            else => {
                if (addressof.child.value_kind != .lvalue) {
                    sema.reporter.err(sema.loc_of(node), "Cannot take address of a non-lvalue.", .{});
                    return InnerError.already_reported;
                }
                const new_type: Type = .{ .pointer = .{ .child = addressof.child.type.? } };
                annotate(node, .{
                    .type = sema.type_id(new_type),
                    .value_kind = .non_lvalue,
                    .comptime_value = null,
                });
                return;
            },
        }
    }

    fn analyze_unary_op(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const unary_op: Ast.UnaryOp = node.data.unary_op;

        try sema.analyze(unary_op.operand);

        var unary_op_value: ?ComptimeValue = null;

        switch (unary_op.kind) {
            inline .plus, .minus, .bit_negate => |arith_op_kind| {
                _ = try sema.expect_type_tag(unary_op.operand, &.{.i64});

                // Compute comptime value
                if (unary_op.operand.comptime_value) |comptime_value| switch (comptime_value) {
                    .integer => |value| switch (arith_op_kind) {
                        .plus => unary_op_value = .{ .integer = value },
                        .bit_negate => unary_op_value = .{ .integer = ~value },
                        .minus => {
                            var new_value: ComptimeValue.Integer = value;
                            new_value = std.math.negate(new_value) catch {
                                sema.reporter.err(sema.loc_of(node), "Cannot represent the value -{d} with the type '{f}'.", .{ new_value, sema.fmt_type(unary_op.operand.type) });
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
                _ = try sema.expect_type_tag(unary_op.operand, &.{.bool});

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

    fn analyze_identifier(sema: *Sema, node: *Ast.Node) InnerError!void {
        assert(node.data == .identifier);

        const identifier: Symbol = sema.get_symbol(node);
        const symbol_data = sema.lexical_context.find_symbol(identifier) orelse {
            sema.reporter.err(sema.loc_of(node), "Unknown identifer '{s}' :(", .{sema.ast.text_at(node)});
            return InnerError.already_reported;
        };
        node.data.identifier.symbol_data = symbol_data;
        annotate(node, .{
            .type = symbol_data.type,
            .value_kind = .lvalue,
            .comptime_value = symbol_data.comptime_value,
        });
    }

    fn analyze_block(sema: *Sema, node: *Ast.Node) InnerError!void {
        const block: *Ast.Block = &node.data.block;

        var scope_guard = sema.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer scope_guard.end_scope();

        for (block.statements) |*statement| {
            try sema.analyze(statement);
        }

        if (block.value_statement()) |value_node| {
            annotate(node, .{
                .type = value_node.type.?,
                .value_kind = .non_lvalue,
                .comptime_value = value_node.comptime_value,
            });
        } else if (block.statements.len >= 1 and block.statements[block.statements.len - 1].type.?.* == .never) {
            annotate(node, .{
                .type = sema.type_id(.never),
                .value_kind = .lvalue,
                .comptime_value = null,
            });
        } else {
            annotate(node, .{
                .type = sema.type_id(.void),
                .value_kind = .non_lvalue,
                .comptime_value = null,
            });
        }
    }

    fn analyze_function_literal(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const function_literal: *Ast.FunctionLiteral = node.data.function_literal;

        var scope_guard = sema.lexical_context.begin_scope() catch |oom| oom_panic(oom);
        defer scope_guard.end_scope();

        const header: *Ast.FunctionHeader = function_literal.header.data.function_header;

        const parameter_types = sema.arena.alloc(*Type, header.params.len) catch |oom| oom_panic(oom);

        // Register parameter identifiers into the lexical scope
        for (header.params, parameter_types) |*parameter_node, *result_parameter_type| {
            const parameter: *Ast.Parameter = &parameter_node.data.parameter;

            try sema.analyze(parameter.type);
            _ = try sema.expect_type_tag(parameter.type, &.{.type});
            const parameters_type: *Type = parameter.type.comptime_value.?.type;
            result_parameter_type.* = parameters_type;

            const identifier_token: frontend.TokenId = parameter.identifier orelse {
                // The parameter is unnamed => we don't have to register any identifier
                continue;
            };
            const identifier: Symbol = sema.get_symbol(identifier_token);

            const data: SymbolData = .init(parameters_type, parameter_node, null);
            const register_result = sema.lexical_context.register_symbol(identifier, data) catch |oom| oom_panic(oom);
            switch (register_result) {
                .ok => |registered_symbol_data| {
                    parameter.symbol_data = registered_symbol_data;
                },
                .duplicate => |duplicate| {
                    const identifier_text = sema.get_symbol_text(identifier);
                    if (duplicate.declaration_node) |decl_node| {
                        sema.reporter.err(sema.loc_of(identifier_token), "Duplicate parameter '{s}'.", .{identifier_text});
                        sema.reporter.err(sema.loc_of(decl_node), "Parameter with the identifier '{s}' has already been declared here:", .{identifier_text});
                    } else {
                        sema.reporter.err(sema.loc_of(identifier_token), "Parameter '{s}' shadows a builtin with the same name.", .{identifier_text});
                    }
                    return InnerError.already_reported;
                },
            }
        }

        const return_type: *Type = return_type: {
            const return_type_node: *Ast.Node = header.return_type orelse break :return_type sema.type_id(.void);
            break :return_type try sema.analyze_type(return_type_node);
        };

        {
            const previous_fn_header = sema.current_fn_header;
            sema.current_fn_header = function_literal.header;

            try sema.analyze(function_literal.body);
            try sema.coerce(&function_literal.body, return_type);

            sema.current_fn_header = previous_fn_header;
        }

        const fn_id: FunctionId = sema.register_fn(FunctionDefinition{
            .ast = node,
            .parameter_types = parameter_types,
            .return_type = return_type,
            .name = null,
        });

        const function_literal_type: *Type = sema.type_id(.{ .function = fn_id });

        annotate(node, .{
            .type = function_literal_type,
            .value_kind = .non_lvalue,
            .comptime_value = .{ .function = fn_id },
        });
    }

    pub fn get_symbol_text(sema: Sema, symbol: Symbol) []const u8 {
        return sema.symbol_manager.text(symbol);
    }

    pub fn get_symbol(sema: *Sema, piece_of_ast_or_string: anytype) Symbol {
        const T = @TypeOf(piece_of_ast_or_string);
        var text: []const u8 = undefined;
        if (comptime T == []const u8 or T == []u8) {
            text = piece_of_ast_or_string;
        } else {
            text = sema.ast.text_at(piece_of_ast_or_string);
        }
        const symbol = sema.symbol_manager.get(text) catch |oom| oom_panic(oom);
        return symbol;
    }

    fn analyze_type(sema: *Sema, node: *Ast.Node) InnerError!*Type {
        try sema.analyze(node);
        _ = try sema.expect_type_tag(node, &.{.type});
        return node.comptime_value.?.type;
    }

    fn analyze_declaration(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const declaration: *Ast.Declaration = &node.data.declaration;

        const identifier = sema.get_symbol(declaration.identifier);

        var maybe_decl_type: ?*Type = null;
        if (declaration.explicit_type) |type_node| {
            maybe_decl_type = try sema.analyze_type(type_node);
        }

        var comptime_value: ?ComptimeValue = null;

        if (declaration.inital_value) |initial_value_node| {
            try sema.analyze(initial_value_node);

            // Assign names to things that expect it.
            if (initial_value_node.comptime_value) |*value| {
                switch (value.*) {
                    .void, .integer, .boolean => {
                        // Do nothing
                    },
                    .type => |typ| switch (typ.*) {
                        .@"struct" => |*struct_info| {
                            //  TODO: the name should be "namespaced"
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
                            //  TODO: the name should be "namespaced"
                            const fn_def: *FunctionDefinition = sema.get_fn_ptr(fn_id);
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
            const identifier_text = sema.get_symbol_text(identifier);
            sema.reporter.err(sema.loc_of(declaration.identifier), "Could not deduce the type of '{s}', please annotate the type.", .{identifier_text});
            return InnerError.already_reported;
        };

        if (declaration.inital_value) |initial_value| {
            sema.check_implicit_typecast(decl_type, initial_value) catch |err| {
                sema.reporter.help(sema.loc_of(declaration.explicit_type.?), "Type '{f}' required from here:", .{sema.fmt_type(decl_type)});
                return err;
            };
        }

        switch (declaration.kind) {
            .compiletime => {
                if (comptime_value == null) {
                    sema.reporter.err(
                        sema.loc_of(declaration.inital_value.?),
                        "Could not figure out the compile-time-known value for the constant '{s}' out of this expression:",
                        .{sema.ast.text_at(declaration.identifier)},
                    );
                    sema.reporter.help(.no_location, "Identifiers declared with ':' are compile-time-known constants.", .{});
                    return InnerError.already_reported;
                }
            },
            .runtime => comptime_value = null,
        }

        const register_result = sema.lexical_context.register_symbol(
            identifier,
            .init(decl_type, node, comptime_value),
        ) catch |oom| oom_panic(oom);

        switch (register_result) {
            .ok => |registered_symbol_data| {
                declaration.symbol_data = registered_symbol_data;
            },
            .duplicate => |duplicate| {
                const identifier_text = sema.get_symbol_text(identifier);
                if (duplicate.declaration_node) |previous_declaration| {
                    sema.reporter.err(sema.loc_of(declaration.identifier), "Duplicate definition of '{s}':", .{identifier_text});
                    sema.reporter.help(sema.loc_of(previous_declaration), "Previous definition of '{s}' is here:", .{identifier_text});
                } else {
                    sema.reporter.err(sema.loc_of(declaration.identifier), "The identifier '{s}' shadows a builtin of the same name.", .{identifier_text});
                }
                return InnerError.already_reported;
            },
        }

        annotate(node, .{
            .type = sema.type_id(.void),
            .value_kind = .non_lvalue,
            .comptime_value = null,
        });
    }

    fn can_coerce_to_type_tag(sema: *Sema, options: struct { to: Type.Tag, from: *Type }) bool {
        _ = sema;

        const to: Type.Tag = options.to;
        const from: *Type = options.from;

        if (from.* == to) return true;

        // The 'never' type coerces into any other type.
        if (from.* == .never) return true;

        // Functions can coerce into function pointers.
        if (from.* == .function and to == .function_pointer) {
            return true;
        }

        //  TODO: We should handle different integer types with implicit casting, if we end-up with multiple integer types

        return null;
    }

    /// Returns `null` when the coersion would have been an identity.
    fn get_coersion(sema: *Sema, options: struct { to: *Type, from: *Type }) error{coersion_impossible}!?Coersion {
        const to = options.to;
        const from = options.from;

        if (from == to) return null;

        // The 'never' type coerces into any other type.
        if (from.* == .never) return Coersion.from_never;

        // Functions can coerce into function pointers.
        if (from.* == .function and to.* == .function_pointer) {
            const def = sema.get_fn(from.function);
            const ptr = to.function_pointer;
            return if (FnHeader.eql(def.header(), ptr.header())) Coersion.fn_to_fn_pointer else null;
        }

        //  TODO: We should handle different integer types with implicit casting, if we end-up with multiple integer types

        return error.coersion_impossible;
    }

    fn coerce_to_any_of(sema: *Sema, node_ptr: **Ast.Node, possible_types: []const *Type) InnerError!void {
        for (possible_types) |target_type| {
            const maybe_coersion = sema.get_coersion(.{ .from = node_ptr.*.type.?, .to = target_type }) catch |err| {
                comptime assert(@TypeOf(err) == error{coersion_impossible});
                continue;
            };
            sema.apply_coersion(node_ptr, maybe_coersion, target_type);
            return;
        }

        // Could not find the appropriate type, write out an error

        const ErrorFmt = struct {
            expected_types: []const *Type,
            sema: *Sema,
            pub fn format(error_fmt: @This(), w: *std.Io.Writer) std.Io.Writer.Error!void {
                if (error_fmt.expected_types.len > 1) {
                    try w.print("one of: ", .{});
                }
                for (error_fmt.expected_types, 0..) |typ, idx| {
                    if (idx != 0) try w.print(", ", .{});
                    try w.print("'{f}'", .{error_fmt.sema.fmt_type(typ)});
                }
            }
        };

        sema.reporter.err(sema.loc_of(node_ptr.*), "This expression has the type '{f}', but {f} is expected here.", .{
            sema.fmt_type(node_ptr.*.type),
            ErrorFmt{ .expected_types = possible_types, .sema = sema },
        });
        return InnerError.already_reported;
    }

    fn coerce(sema: *Sema, node_ptr: **Ast.Node, target_type: *Type) InnerError!void {
        return sema.coerce_to_any_of(node_ptr, &.{target_type});
    }

    fn apply_coersion(sema: *Sema, node_ptr: **Ast.Node, maybe_coersion: ?Coersion, target_type: *Type) void {
        const coersion: Coersion = maybe_coersion orelse return;

        const coersion_node: *Ast.Node = sema.arena.create(Ast.Node) catch |oom| oom_panic(oom);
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

    fn coerce_to_common_upper_bound_type(sema: *Sema, node1_ptr: **Ast.Node, node2_ptr: **Ast.Node) error{coersion_impossible}!*Type {
        const common_type: *Type = get_common_coersion_upper_bound_type(sema, node1_ptr.*.type.?, node2_ptr.*.type.?) orelse {
            return error.coersion_impossible;
        };
        sema.coerce(node1_ptr, common_type) catch @panic("Coersion here should be possible");
        sema.coerce(node2_ptr, common_type) catch @panic("Coersion here should be possible");
        return common_type;
    }

    fn get_common_coersion_upper_bound_type(sema: *Sema, type1: *Type, type2: *Type) ?*Type {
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

            const def = sema.get_fn(function.function);
            const ptr = fn_pointer.function_pointer;
            if (ptr.return_type != def.return_type) return null;
            const same_param_types: bool = std.mem.eql(*Type, def.parameter_types, ptr.parameter_types);

            if (same_param_types) {
                return fn_pointer;
            } else {
                return null;
            }
        }

        return null;
    }

    fn is_implicit_cast_possible(sema: *Sema, options: struct { to: *Type, from: *Type }) bool {
        const to = options.to;
        const from = options.from;

        if (from == to) return true;

        // The 'never' type coerces into any other type.
        if (from.* == .never) return true;

        // Functions can coerce into function pointers.
        if (from.* == .function and to.* == .function_pointer) {
            const def = sema.get_fn(from.function);
            const ptr = to.function_pointer;
            if (ptr.return_type != def.return_type) return false;
            return std.mem.eql(*Type, def.parameter_types, ptr.parameter_types);
        }

        // TODO: We should handle different integer types with implicit casting, if we end-up with multiple integer types

        return false;
    }

    fn check_implicit_typecast(
        sema: *Sema,
        destination_type: *Type,
        source: *Ast.Node,
    ) InnerError!void {
        if (sema.is_implicit_cast_possible(.{ .from = source.type.?, .to = destination_type })) {
            return;
        }

        sema.reporter.err(sema.loc_of(source), "Type mismatch, expected '{f}', got '{f}'.", .{
            sema.fmt_type(destination_type),
            sema.fmt_type(source.type),
        });
        return InnerError.already_reported;
    }

    fn analyze_binary_op(
        sema: *Sema,
        node: *Ast.Node,
    ) InnerError!void {
        const binary_op: *Ast.BinaryOp = &node.data.binary_op;

        try sema.analyze(binary_op.lhs);
        try sema.analyze(binary_op.rhs);

        if (binary_op.lhs.type.?.* == .never or binary_op.rhs.type.?.* == .never) {
            annotate(node, .{
                .type = sema.type_id(.never),
                .value_kind = .non_lvalue,
                .comptime_value = null,
            });
            return;
        }

        const result_type: *Type = get_result_type: switch (binary_op.kind) {
            .add => {
                switch (binary_op.lhs.type.?.*) {
                    .i64 => switch (binary_op.rhs.type.?.*) {
                        .i64 => break :get_result_type sema.type_id(.i64),
                        .pointer => break :get_result_type binary_op.rhs.type.?,
                        else => {}, // Handle the error below
                    },

                    .pointer => switch (binary_op.rhs.type.?.*) {
                        .i64 => break :get_result_type binary_op.lhs.type.?,
                        .pointer => {
                            sema.reporter.err(
                                sema.loc_of(node),
                                "You are trying to add two pointers (of types '{f}' and '{f}'). Adding pointers together is not allowed (what should even be the result type?).",
                                .{ sema.fmt_type(binary_op.lhs), sema.fmt_type(binary_op.rhs) },
                            );
                            return InnerError.already_reported;
                        },
                        else => {}, // Handle the error below
                    },

                    else => {}, // Handle the error below
                }

                sema.reporter.err(
                    sema.loc_of(node),
                    "Trying to add types '{f}' and '{f}', which is not allowed.",
                    .{ sema.fmt_type(binary_op.lhs), sema.fmt_type(binary_op.rhs) },
                );
                return InnerError.already_reported;
            },

            .sub => {
                switch (binary_op.lhs.type.?.*) {
                    .i64 => switch (binary_op.rhs.type.?.*) {
                        .i64 => break :get_result_type sema.type_id(.i64),
                        .pointer => break :get_result_type binary_op.rhs.type.?,
                        else => {}, // Handle the error below
                    },

                    .pointer => switch (binary_op.rhs.type.?.*) {
                        .i64 => break :get_result_type binary_op.lhs.type.?,
                        .pointer => {
                            const coerced_type = sema.coerce_to_common_upper_bound_type(&binary_op.lhs, &binary_op.rhs) catch |err| {
                                comptime assert(@TypeOf(err) == error{coersion_impossible});
                                sema.reporter.err(
                                    sema.loc_of(node),
                                    "Subtraction of non-compatible pointers - '{f}' and '{f}'.",
                                    .{ sema.fmt_type(binary_op.lhs), sema.fmt_type(binary_op.rhs) },
                                );
                                return InnerError.already_reported;
                            };
                            break :get_result_type coerced_type;
                        },
                        else => {}, // Handle the error below
                    },

                    else => {}, // Handle the error below
                }

                sema.reporter.err(
                    sema.loc_of(node),
                    "Trying to subtract types '{f}' and '{f}', which is not allowed.",
                    .{ sema.fmt_type(binary_op.lhs), sema.fmt_type(binary_op.rhs) },
                );
                return InnerError.already_reported;
            },

            .mul,
            .div,
            .mod,
            .bit_and,
            .bit_or,
            .bit_xor,
            => {
                _ = try sema.expect_type_tag(binary_op.lhs, &.{.i64});
                _ = try sema.expect_type_tag(binary_op.rhs, &.{.i64});
                break :get_result_type binary_op.lhs.type.?;
            },

            .cmp_eq,
            .cmp_neq,
            => {
                // Here we just check wheter the types have a common supertype, checking whether the
                // comparison is possible will be done later in IR generation.
                _ = coerce_to_common_upper_bound_type(sema, &binary_op.lhs, &binary_op.rhs) catch {
                    sema.reporter.err(sema.loc_of(node), "Cannot compare types '{f}' and '{f}'.", .{
                        sema.fmt_type(binary_op.lhs.type),
                        sema.fmt_type(binary_op.rhs.type),
                    });
                    return InnerError.already_reported;
                };
                break :get_result_type sema.type_id(.bool);
            },

            .logic_and,
            .logic_or,
            => {
                _ = try sema.expect_type_tag(binary_op.lhs, &.{.bool});
                _ = try sema.expect_type_tag(binary_op.rhs, &.{.bool});
                break :get_result_type sema.type_id(.bool);
            },

            .cmp_lt,
            .cmp_gt,
            .cmp_lteq,
            .cmp_gteq,
            => {
                _ = try sema.expect_type_tag(binary_op.lhs, &.{.i64});
                _ = try sema.expect_type_tag(binary_op.rhs, &.{.i64});
                break :get_result_type sema.type_id(.bool);
            },

            .array_access,
            => {
                return sema.todo(sema.loc_of(node), "Analyze binary expression of kind '{t}'", .{binary_op.kind});
            },
        };

        var result_comptime_value: ?ComptimeValue = null;

        comptute_comptime_value: {
            const rhs_value = binary_op.rhs.comptime_value orelse break :comptute_comptime_value;

            if (rhs_value.as_integer()) |rhs| if (rhs == 0) {
                switch (binary_op.kind) {
                    .div => sema.reporter.warn(sema.loc_of(node), "You are dividing by zero here, this will crash at runtime ;)", .{}),
                    .mod => sema.reporter.warn(sema.loc_of(node), "You are \"modul-ing\" by zero here, this will crash at runtime ;)", .{}),
                    else => {},
                }
            };

            const lhs_value = binary_op.lhs.comptime_value orelse break :comptute_comptime_value;

            switch (binary_op.kind) {
                inline //
                .add,
                .sub,
                .mul,
                .div,
                .mod,
                .bit_and,
                .bit_or,
                .bit_xor,
                .cmp_lt,
                .cmp_gt,
                .cmp_lteq,
                .cmp_gteq,
                => |op_kind| {
                    const lhs = lhs_value.as_integer() orelse break :comptute_comptime_value;
                    const rhs = rhs_value.as_integer() orelse break :comptute_comptime_value;
                    result_comptime_value = switch (comptime op_kind) {
                        .add => .{ .integer = lhs +% rhs },
                        .sub => .{ .integer = lhs -% rhs },
                        .mul => .{ .integer = lhs *% rhs },
                        .div => blk: {
                            if (rhs == 0) break :blk null;
                            break :blk .{ .integer = @divTrunc(lhs, rhs) };
                        },
                        .mod => blk: {
                            if (rhs == 0) break :blk null;
                            break :blk .{ .integer = @rem(lhs, rhs) };
                        },
                        .bit_and => .{ .integer = lhs & rhs },
                        .bit_or => .{ .integer = lhs | rhs },
                        .bit_xor => .{ .integer = lhs ^ rhs },
                        .cmp_lt => .{ .boolean = lhs < rhs },
                        .cmp_gt => .{ .boolean = lhs > rhs },
                        .cmp_lteq => .{ .boolean = lhs <= rhs },
                        .cmp_gteq => .{ .boolean = lhs >= rhs },
                        else => comptime unreachable,
                    };
                },

                .cmp_eq,
                .cmp_neq,
                => {
                    const pair = comptime_pair_of_same_value_kind(lhs_value, rhs_value) orelse break :comptute_comptime_value;
                    switch (pair) {
                        inline else => |lhs_and_rhs| {
                            const lhs, const rhs = lhs_and_rhs;
                            result_comptime_value = .{ .boolean = lhs == rhs };
                        },
                    }
                },

                inline //
                .logic_and,
                .logic_or,
                => |op_kind| {
                    const lhs = lhs_value.as_boolean() orelse break :comptute_comptime_value;
                    const rhs = rhs_value.as_boolean() orelse break :comptute_comptime_value;
                    result_comptime_value = switch (comptime op_kind) {
                        .logic_and => .{ .boolean = lhs and rhs },
                        .logic_or => .{ .boolean = lhs or rhs },
                        else => comptime unreachable,
                    };
                },

                .array_access,
                => {
                    // TODO:
                },
            }
        }

        annotate(node, .{
            .type = result_type,
            .value_kind = .non_lvalue,
            .comptime_value = result_comptime_value,
        });
    }

    pub fn loc_of(sema: *Sema, piece_of_ast: anytype) Reporter.Where {
        return Reporter.Where{ .location = sema.ast.loc_of(piece_of_ast) };
    }

    fn expect_type_tag(
        sema: *Sema,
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

        sema.reporter.err(
            sema.loc_of(node),
            "This expression has unexpected type '{f}', expected {f}.",
            .{
                sema.fmt_type(actual_type),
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

    pub fn fmt_type(sema: *const Sema, type_or_ast_node: anytype) FmtType {
        const T = @TypeOf(type_or_ast_node);
        return switch (comptime T) {
            **Ast.Node => sema.fmt_type(type_or_ast_node.*.type),
            inline Ast.Node, *Ast.Node => sema.fmt_type(type_or_ast_node.type),
            Type => FmtType{ .sema = sema, .typ = &type_or_ast_node },
            ?*Type, *Type => FmtType{ .sema = sema, .typ = type_or_ast_node },
            else => @compileError("Unexpected type '" ++ @typeName(T) ++ "'"),
        };
    }

    pub const FmtType = struct {
        sema: *const Sema,
        typ: ?*Type,
        pub fn format(self: FmtType, w: *std.Io.Writer) std.Io.Writer.Error!void {
            const typ: *Type = self.typ orelse {
                try w.print("(untyped)", .{});
                return;
            };

            switch (typ.*) {
                .i64,
                .void,
                .bool,
                .null,
                .type,
                .never,
                => try w.print("{t}", .{typ.*}),
                .pointer => |pointer| {
                    try w.print("^{f}", .{self.sema.fmt_type(pointer.child)});
                },
                .function_pointer => |function_ptr| {
                    try w.print("fn(", .{});
                    for (function_ptr.parameter_types, 0..) |parameter_type, idx| {
                        if (idx != 0) try w.print(", ", .{});
                        try w.print("{f}", .{self.sema.fmt_type(parameter_type)});
                    }
                    try w.print(") {f}", .{self.sema.fmt_type(function_ptr.return_type)});
                },
                .function => |fn_id| {
                    // We print function types in this format:
                    //      fn @anon32 (i64, bool) void
                    // or:
                    //      fn @main (i64, bool) void
                    try w.print("fn", .{});

                    const fn_def = self.sema.get_fn(fn_id);
                    if (fn_def.name) |fn_name_symbol| {
                        const fn_name: []const u8 = self.sema.get_symbol_text(fn_name_symbol);
                        try w.print(" @{s}", .{fn_name});
                    } else {
                        try w.print(" @anon{d}", .{fn_def.id.index});
                    }

                    try w.print("(", .{});
                    for (fn_def.parameter_types, 0..) |parameter_type, idx| {
                        if (idx != 0) try w.print(", ", .{});
                        try w.print("{f}", .{self.sema.fmt_type(parameter_type)});
                    }
                    try w.print(") {f}", .{self.sema.fmt_type(fn_def.return_type)});
                },
                .slice => |slice| {
                    try w.print("[]{f}", .{self.sema.fmt_type(slice.child)});
                },
                .@"struct" => |@"struct"| {
                    if (@"struct".name) |name| {
                        try w.print("struct {s}", .{self.sema.get_symbol_text(name)});
                    } else {
                        try w.print("struct {{ ", .{});
                        for (@"struct".members, 0..) |member, idx| {
                            if (idx != 0) try w.print(" ", .{});
                            try w.print("{s}: {f};", .{
                                self.sema.symbol_manager.text(member.name),
                                self.sema.fmt_type(member.type),
                            });
                        }
                        try w.print(" }}", .{});
                    }
                },
            }
        }
    };

    fn type_id(sema: *Sema, typ: Type) *Type {
        switch (typ) {
            .@"struct",
            => {
                // All structs are of a unique type
                const typ_ptr: *Type = sema.arena.create(Type) catch |oom| oom_panic(oom);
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
                const gop = sema.types_lookup.getOrPut(sema.arena, @constCast(&typ)) catch |oom| oom_panic(oom);
                if (!gop.found_existing) {
                    const typ_ptr: *Type = sema.arena.create(Type) catch |oom| oom_panic(oom);
                    typ_ptr.* = typ;
                    gop.key_ptr.* = typ_ptr;
                }
                return gop.key_ptr.*;
            },
        }
    }

    fn analyze_integer_literal(sema: *Sema, node: *Ast.Node) InnerError!void {
        assert(node.data.tag() == .integer_literal);

        const text: []const u8 = sema.ast.text_at(node);

        const value = std.fmt.parseInt(ComptimeValue.Integer, text, 10) catch |err| switch (err) {
            error.InvalidCharacter => std.debug.panic("The string '{s}' should not be an invalid integer literal.", .{text}),
            error.Overflow => {
                sema.reporter.err(sema.loc_of(node), "The value {s} is too big. Maximum for an integer literal is {d}.", .{ text, std.math.maxInt(ComptimeValue.Integer) });
                return InnerError.already_reported;
            },
        };

        annotate(node, .{
            .type = sema.type_id(.i64),
            .value_kind = .non_lvalue,
            .comptime_value = .{ .integer = value },
        });
    }

    fn todo(sema: *Sema, where: Reporter.Where, comptime fmt: []const u8, args: anytype) InnerError {
        sema.reporter.err(where, fmt, args);
        return InnerError.TODO;
    }

    pub const AnnotateOptions = struct {
        type: *Type,
        value_kind: ValueKind,
        comptime_value: ?ComptimeValue = null,
        pub fn from_annotated_node(node: *Ast.Node) AnnotateOptions {
            return .{
                .type = node.type.?,
                .value_kind = node.value_kind,
                .comptime_value = node.comptime_value,
            };
        }
    };
    pub fn annotate(node: *Ast.Node, options: AnnotateOptions) void {
        assert(node.type == null);
        node.type = options.type;
        node.value_kind = options.value_kind;
        node.comptime_value = options.comptime_value;
    }

    // For semantic analysis of this Zig code
    comptime {
        for (@typeInfo(Sema).@"struct".decls) |decl| {
            _ = &@field(Sema, decl.name);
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
    @panic("ERROR: The compiler ran out of memory :(");
}

fn str_eq(lhs: []const u8, rhs: []const u8) bool {
    return std.mem.eql(u8, lhs, rhs);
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

            var sema = Sema{
                .arena = arena.allocator(),
                .ast = ast,
                .symbol_manager = &interning_manager,
                .lexical_context = &lexical_context,
                .reporter = &reporter,
            };

            if (sema.type_check()) {
                try frontend.print_ast(gpa, .{ .mode = .no_color, .writer = out }, ast, &sema);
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
