const std = @import("std");
const Oom = std.mem.Allocator.Error;
const assert = std.debug.assert;

const ree = @import("root.zig");

const FmtTerminal = ree.FmtTerminal;

const Ast = ree.frontend.Ast;
const Reporter = ree.frontend.Reporter;

const Sema = ree.sema.Sema;
const oom_panic = ree.sema.oom_panic;
const Type = ree.sema.Type;

pub const IrGen = struct {
    arena: std.mem.Allocator,
    next_register_index: u64 = 0,
    ir: Ir,
    sema: *const Sema,
    reporter: *Reporter,
    ast: Ast,

    current_function: *Ir.Function = undefined,
    current_basic_block: *Ir.BasicBlock = undefined,
    next_instruction_index: usize = undefined,

    pub const LoweringError = error{ semantic_error, TODO };
    pub fn do_lowering(irgen: *IrGen) LoweringError!void {
        irgen.do_lowering_inner() catch |err| switch (err) {
            error.already_reported => return LoweringError.semantic_error,
            error.TODO => return error.TODO,
        };
    }

    const InnerError = error{ already_reported, TODO };

    const LoweredExpr = union(enum) {
        value: Ir.Value,
        /// In case the of the lowered expression is zero-sized.
        /// This includes the types `void`, `struct {}`, `[0]T`, `struct { only zero sized fields }`.
        zero_sized,

        pub fn from(ir_value: Ir.Value) LoweredExpr {
            return .{ .value = ir_value };
        }
        pub fn int_constant(value: i64) LoweredExpr {
            return .from((Ir.Value.from(value)));
        }
        pub fn get_value(lowered_expr: LoweredExpr) ?Ir.Value {
            return switch (lowered_expr) {
                .value => |value| value,
                .zero_sized => null,
            };
        }
    };

    fn do_lowering_inner(irgen: *IrGen) InnerError!void {
        const root = &irgen.ast.root.data.root;

        // Forward declare all functions //  TODO: declare other globals and constants as well
        for (root.declarations) |*declaration_node| {
            assert(declaration_node.data == .declaration);
            const declaration = &declaration_node.data.declaration;
            if (declaration.kind == .runtime) {
                return irgen.todo(declaration_node, "Lower global VARiables.", .{});
            }
            const comptime_value = declaration.symbol_data.?.comptime_value.?;
            switch (comptime_value) {
                .function => try irgen.register_function(declaration_node),
                else => return irgen.todo(declaration_node, "Lower non-function globals.", .{}),
            }
        }

        for (root.declarations) |*declaration_node| {
            assert(declaration_node.data == .declaration);
            const declaration = &declaration_node.data.declaration;
            if (declaration.kind == .runtime) {
                return irgen.todo(declaration_node, "Lower global VARiables.", .{});
            }
            const comptime_value = declaration.symbol_data.?.comptime_value.?;
            switch (comptime_value) {
                .function => |function_id| try irgen.lower_function_body(function_id),
                else => return irgen.todo(declaration_node, "Lower non-function globals.", .{}),
            }
        }
    }

    fn register_function(irgen: *IrGen, declaration_node: *Ast.Node) InnerError!void {
        const declaration = declaration_node.data.declaration;
        if (declaration.kind == .runtime) {
            return irgen.todo(declaration_node, "Lower declaration of function pointer variables.", .{});
        }
        const function_definition = irgen.sema.get_fn(declaration.symbol_data.?.comptime_value.?.function);
        const function_ast = function_definition.ast.data.function_literal;

        const function_name: []const u8 = function_name: {
            if (function_definition.name) |name_symbol| {
                break :function_name irgen.sema.get_symbol_text(name_symbol);
            }
            break :function_name irgen.str_fmt("AnonFunction_{d}_TODO_make_anon_function_names_better__generate_them_at_SEMA_step", .{
                function_definition.id.as_int(),
            });
        };

        const parameters: std.ArrayList(Ir.Register) = parameters: {
            var ir_parameters = std.ArrayList(Ir.Register).empty;

            for (function_ast.header.data.function_header.params) |*parameter_node| {
                const parameter = parameter_node.data.parameter;
                const parameter_type = parameter.symbol_data.?.type;

                //  NOTE: put this `switch` into probably another function... maybe
                switch (parameter_type.*) {
                    .i64,
                    .bool,
                    => irgen.append_to(&ir_parameters, irgen.new_register_in_current_function()),

                    .never,
                    => {},

                    // These types have singleton values, they are not present in the IR.
                    .void,
                    .null,
                    => {},

                    .type,
                    .function,
                    => {
                        irgen.report_err(
                            parameter_node,
                            "Function parameter sadly cannot be of the type '{f}', as it is a compile-time-only type.",
                            .{irgen.sema.fmt_type(parameter_type)},
                        );
                        return InnerError.already_reported;
                    },

                    .pointer,
                    .function_pointer,
                    .slice,
                    .@"struct",
                    => return irgen.todo(parameter_node, "Lowering of parameters of type '{f}'.", .{irgen.sema.fmt_type(parameter_type)}),
                }
            }

            break :parameters ir_parameters;
        };

        const function = irgen.box(Ir.Function{
            .id = function_definition.id,
            .name = function_name,
            .slots = .empty,
            .basic_blocks = .empty,
            .parameters = parameters,
        });

        irgen.sema.get_fn_ptr(function.id).as_ir_function = function;
        irgen.append_to(&irgen.ir.functions, function);
        if (std.mem.eql(u8, function_name, "main")) {
            irgen.ir.main_fn = function;
        }
    }

    fn lower_function_body(irgen: *IrGen, function_id: ree.sema.FunctionId) InnerError!void {
        const function_definition = irgen.sema.get_fn(function_id);
        const function_body: *Ast.Node = function_definition.ast.data.function_literal.body;

        irgen.current_function = function_definition.as_ir_function;

        irgen.append_to(&irgen.current_function.basic_blocks, irgen.box(Ir.BasicBlock{
            .instructions = .empty,
            .name = irgen.str_concat(&.{ irgen.current_function.name, ".entry" }),
        }));

        irgen.current_basic_block = irgen.current_function.basic_blocks.items[0];
        irgen.next_instruction_index = 0;

        const body = try irgen.lower_expression(function_body) orelse return;
        switch (body) {
            .value => |ir_value| irgen.emit_instruction(.{ .ret = .{ .return_value = ir_value } }),
            .zero_sized => irgen.emit_instruction(.{ .ret = .{ .return_value = null } }),
        }
    }

    fn lower_assignment(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const assignment = node.data.assignment;
        const destination: Ir.Value = try irgen.lower_lvalue(assignment.dest);
        const source: LoweredExpr = try irgen.lower_expression(assignment.src) orelse return null;
        irgen.emit_write_operation(.{ .destination = destination, .value = source, .typ = assignment.src.type.? });

        assert(node.type.?.* == .void);
        return .zero_sized;
    }

    fn lower_lvalue(irgen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
        switch (node.data) {
            .identifier => |identifier| return identifier.symbol_data.?.ir_value,
            else => {
                if (node.value_kind == .lvalue) return irgen.todo(node, "Lower '{t}' as lvalue.", .{node.data});
                irgen.report_internal_err(node, "This expression in not an lvalue.", .{});
            },
        }
    }

    fn lower_declaration(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const declaration = node.data.declaration;

        if (declaration.kind == .compiletime) {
            return irgen.todo(node, "implement lowering of 'val' declarations (these could be pretty trivial i think?)", .{});
        }

        const slot = irgen.new_slot(
            irgen.current_function,
            .{ .name = irgen.ast.text_at(declaration.identifier), .size = switch (declaration.symbol_data.?.type.*) {
                .i64 => 8,
                else => return irgen.todo(node, "Figure out the size of for the type of kind '{t}'", .{node.type.?.*}),
            }, .alignment = switch (declaration.symbol_data.?.type.*) {
                .i64 => 8,
                else => return irgen.todo(node, "Figure out the alignment of for the type of kind '{t}'", .{node.type.?.*}),
            } },
        );
        declaration.symbol_data.?.ir_value = slot.as_value();

        if (declaration.inital_value) |initial_value_node| {
            const initial_value = try irgen.lower_expression(initial_value_node) orelse return null;
            irgen.emit_write_operation(.{
                .destination = slot.as_value(),
                .value = initial_value,
                .typ = initial_value_node.type.?,
            });
        }

        assert(node.type.?.* == .void);
        return .zero_sized;
    }

    /// Lowers the `node` into the IR and returns the value representing the `node`'s result.
    ///
    /// If a `null` is returned, it means the value gets never constructed in the control-flow.
    /// This happens when the expression has the type `never` (such as a `return` or a `break` expression).
    fn lower_expression(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        if (node.comptime_value) |comptime_value| {
            switch (comptime_value) {
                .integer => |integer| return .int_constant(integer),
                .boolean => |boolean| return .int_constant(@intFromBool(boolean)),

                .type,
                .function,
                .void,
                => return .zero_sized,
            }
        }

        return switch (node.data) {
            .integer_literal => irgen.report_internal_err(node, "Integer literal has a comptime known value", .{}),
            .string_literal => irgen.todo(node, "Lowering of string_literal node (will be an array presumably)", .{}),
            .function_literal => irgen.report_internal_err(node, "Function literal has a comptime known value", .{}),
            .struct_literal => irgen.todo(node, "Lowering of struct_literals", .{}),
            .identifier => irgen.lower_identifier(node),
            .binary_op => irgen.lower_binary_op_expression(node),
            .implicit_coersion => irgen.lower_implicit_coersion(node),
            .block => irgen.lower_block(node),
            .declaration => irgen.lower_declaration(node),
            .assignment => irgen.lower_assignment(node),
            .builtin_call => irgen.lower_builtin_call(node),
            .return_statement => irgen.lower_return_statement(node),
            .unary_op,
            .function_call,
            .parentheses,
            .field_access,
            .@"if",
            .deref,
            .pointer_to,
            => irgen.todo(node, "Lowering of the expression of kind '{t}'", .{node.data}),
            else => irgen.report_internal_err(node, "Tried to lower '{t}' (not an expression) as an expreesion.", .{node.data}),
        };
    }

    fn lower_return_statement(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const return_statement = node.data.return_statement;
        if (return_statement.return_value) |return_value_node| {
            const return_value = try irgen.lower_expression(return_value_node) orelse return null;
            irgen.emit_instruction(.{ .ret = .{ .return_value = return_value.get_value() orelse null } });
        } else {
            irgen.emit_instruction(.{ .ret = .{ .return_value = null } });
        }
        return null;
    }

    fn lower_builtin_call(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const builtin_call = node.data.builtin_call;
        switch (builtin_call.resolved_sema_function) {
            .print, .println => |args, tag| {
                var encountered_never = false;
                for (args) |*arg| {
                    const lowered_arg = try irgen.lower_expression(arg) orelse {
                        encountered_never = true;
                        break;
                    };
                    switch (arg.type.?.*) {
                        .i64 => irgen.emit_instruction(.{ .print_int = .{ .argument = lowered_arg.value } }),
                        .never => irgen.report_internal_err(arg, "Unrecheable", .{}),
                        else => return irgen.todo(arg, "Lowering of printing of expressions of type '{f}'.", .{irgen.sema.fmt_type(arg.type)}),
                    }
                }
                if (tag == .println and !encountered_never) {
                    irgen.emit_instruction(.print_newline);
                }
                if (encountered_never) {
                    return null;
                } else {
                    return .zero_sized;
                }
            },
            .read_char => |arg| {
                const address = try irgen.lower_expression(arg) orelse return null;
                const result_register = irgen.new_register_in_current_function();
                irgen.emit_instruction(.{ .read_char = .{ .result = result_register, .address = address.value } });
                return result_register.as_lowered_expr();
            },
            .TypeOf => {
                assert(node.comptime_value != null);
                assert(node.type.?.* == .type);
                return null;
            },
            .size_of => {
                assert(node.comptime_value != null);
                assert(node.type.?.* == .i64);
                return .int_constant(node.comptime_value.?.integer);
            },
            .exit => |arg| {
                const exit_code = try irgen.lower_expression(arg) orelse return null;
                irgen.emit_instruction(.{ .exit = .{ .exit_code = exit_code.value } });
                assert(node.type.?.* == .never);
                return null;
            },
        }
    }

    fn lower_block(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const block = &node.data.block;

        var ended_in_the_middle_of_the_block = false;

        for (block.non_value_statements()) |*statement| {
            const result_value: ?LoweredExpr = try irgen.lower_expression(statement);
            if (result_value == null) {
                ended_in_the_middle_of_the_block = true;
                break;
            }
        }

        if (ended_in_the_middle_of_the_block) return null;

        if (block.value_statement()) |value_statement| {
            return try irgen.lower_expression(value_statement);
        } else {
            assert(node.type.?.* == .void);
            return .zero_sized;
        }
    }

    fn lower_implicit_coersion(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const implicit_coersion = node.data.implicit_coersion;
        return switch (implicit_coersion.coersion) {
            .from_never => {
                const result = try irgen.lower_expression(implicit_coersion.from_expr);
                assert(result == null);
                return null;
            },
            .fn_to_fn_pointer => return irgen.todo(node, "Lower implicit coersion from fn to a fn pointer.", .{}),
        };
    }

    fn lower_identifier(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const identifier = node.data.identifier;
        return irgen.emit_read_operation(identifier.symbol_data.?.ir_value, node.type.?);
    }

    fn lower_binary_op_expression(irgen: *IrGen, node: *Ast.Node) InnerError!?LoweredExpr {
        const binary_op = node.data.binary_op;
        const lhs = try irgen.lower_expression(binary_op.lhs) orelse return null;
        const rhs = try irgen.lower_expression(binary_op.rhs) orelse return null;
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
            => |ast_op_kind| {
                const op_kind = comptime std.meta.stringToEnum(Ir.BinaryOpKind, @tagName(ast_op_kind)).?;
                const result_register = irgen.new_register_in_current_function();
                irgen.emit_instruction(.{ .binary_op = .{
                    .kind = op_kind,
                    .lhs = lhs.value,
                    .rhs = rhs.value,
                    .result = result_register,
                } });
                return result_register.as_lowered_expr();
            },

            .cmp_lt,
            .cmp_gt,
            .cmp_eq,
            .cmp_neq,
            .cmp_lteq,
            .cmp_gteq,

            .logic_and,
            .logic_or,

            .array_access,
            => return irgen.todo(node, "Lowering of the binary op of kind '{t}'.", .{binary_op.kind}),
        }
    }

    fn new_register_in_current_function(irgen: *IrGen) Ir.Register {
        irgen.next_register_index += 1;
        const register = Ir.Register{ .index = irgen.next_register_index - 1 };
        if (irgen.current_function.smallest_register == irgen.current_function.largest_register_exclusive) {
            irgen.current_function.smallest_register = register;
            irgen.current_function.largest_register_exclusive = register.plus(1);
        } else {
            irgen.current_function.largest_register_exclusive.index += 1;
        }
        return register;
    }

    fn emit_read_operation(irgen: *IrGen, address: Ir.Value, typ: *Type) LoweredExpr {
        if (typ.size() == 0) return .zero_sized;
        const result_register = irgen.new_register_in_current_function();
        irgen.emit_instruction(.{ .load = .{ .result = result_register, .address = address } });
        return result_register.as_lowered_expr();
    }

    fn emit_write_operation(irgen: *IrGen, options: struct { destination: Ir.Value, value: LoweredExpr, typ: *Type }) void {
        if (options.typ.size() == 0) return;
        assert(options.value == .value);
        irgen.emit_instruction(.{ .store = .{ .value = options.value.value, .destination = options.destination } });
    }

    fn emit_instruction(irgen: *IrGen, instruction: Ir.Instruction) void {
        if (irgen.current_basic_block.instructions.getLastOrNull()) |prev_instruction| {
            if (prev_instruction.is_terminating()) {
                irgen.report_internal_err(null, "Tried to generate an instruction after having already generated a terminating instruction.", .{});
            }
        }

        const boxed_instruction = irgen.arena.create(Ir.Instruction) catch |oom| oom_panic(oom);
        boxed_instruction.* = instruction;

        irgen.current_basic_block.instructions.insert(
            irgen.arena,
            irgen.next_instruction_index,
            boxed_instruction,
        ) catch |oom| oom_panic(oom);

        irgen.next_instruction_index += 1;
    }

    fn new_slot(irgen: *IrGen, function: *Ir.Function, options: struct {
        name: []const u8,
        alignment: u64,
        size: u64,
    }) *Ir.Slot {
        const slot = irgen.box(Ir.Slot{
            .name = irgen.arena.dupe(u8, options.name) catch |oom| oom_panic(oom),
            .size = options.size,
            .alignment = options.alignment,
        });
        function.slots.append(irgen.arena, slot) catch |oom| oom_panic(oom);
        return slot;
    }

    fn box(irgen: *IrGen, value: anytype) *@TypeOf(value) {
        const ptr = irgen.arena.create(@TypeOf(value)) catch |oom| oom_panic(oom);
        ptr.* = value;
        return ptr;
    }

    fn todo(ir_gen: *IrGen, where: anytype, comptime fmt: []const u8, args: anytype) error{TODO} {
        ir_gen.report_err(where, "TODO: " ++ fmt, args);
        return error.TODO;
    }

    fn report_err(irgen: *IrGen, where: anytype, comptime fmt: []const u8, args: anytype) void {
        irgen.reporter.err(irgen.get_where(where), fmt, args);
    }

    fn report_info(irgen: *IrGen, where: anytype, comptime fmt: []const u8, args: anytype) void {
        irgen.reporter.info(irgen.get_where(where), fmt, args);
    }

    fn report_internal_err(irgen: *IrGen, where: anytype, comptime fmt: []const u8, args: anytype) noreturn {
        irgen.reporter.err(irgen.get_where(where), "INTERNAL COMPILER ERROR: " ++ fmt, args);
        @panic("encountered internal compiler error, sorry! :(");
    }

    fn get_where(irgen: *IrGen, where_any: anytype) Reporter.Where {
        return switch (comptime @TypeOf(where_any)) {
            @TypeOf(null) => .no_location,
            else => .loc(irgen.ast.loc_of(where_any)),
        };
    }

    fn str_concat(irgen: *IrGen, strings: []const []const u8) []u8 {
        return std.mem.concat(irgen.arena, u8, strings) catch |oom| oom_panic(oom);
    }

    fn str_fmt(irgen: *IrGen, comptime format: []const u8, args: anytype) []u8 {
        return std.fmt.allocPrint(irgen.arena, format, args) catch |oom| oom_panic(oom);
    }

    fn append_to(irgen: *IrGen, array_list: anytype, to_append: anytype) void {
        switch (comptime @typeInfo(@TypeOf(array_list))) {
            .pointer => {}, // Ok
            else => |unexpected| @compileError(
                "Expected *std.ArrayList (note the pointer) got '" ++
                    @typeName(@TypeOf(array_list)) ++ "' (which is a " ++
                    @tagName(unexpected) ++ ")",
            ),
        }
        array_list.append(irgen.arena, to_append) catch |oom| oom_panic(oom);
    }
};

pub const Ir = struct {
    functions: std.ArrayList(*Function),
    main_fn: ?*Function = null,

    pub const Function = struct {
        name: []const u8,
        id: ree.sema.FunctionId,
        slots: std.ArrayList(*Slot),
        basic_blocks: std.ArrayList(*BasicBlock),
        parameters: std.ArrayList(Register),
        smallest_register: Ir.Register = .{ .index = 0 },
        largest_register_exclusive: Ir.Register = .{ .index = 0 },
        //  TODO: fix this to report the actual number of registers and not the range
        pub fn required_ir_register_range_TODO_this_is_only_a_range(function: Function) u64 {
            return function.largest_register_exclusive.index - function.smallest_register;
        }
    };

    pub const BasicBlock = struct {
        name: []const u8,
        instructions: std.ArrayList(*Instruction),
    };

    pub const Instruction = union(enum) {
        store: Store,
        load: Load,
        binary_op: BinaryOp,
        ret: Ret,
        exit: Exit,
        print_int: PrintInt,
        read_char: ReadChar,
        print_newline,

        pub fn is_terminating(instruction: Instruction) bool {
            return switch (instruction) {
                .store,
                .load,
                .binary_op,
                .print_int,
                .print_newline,
                .read_char,
                => false,
                //
                .ret,
                .exit,
                => true,
            };
        }

        pub const PrintInt = struct {
            argument: Ir.Value,
        };

        pub const Exit = struct {
            exit_code: Ir.Value,
        };

        pub const Ret = struct {
            return_value: ?Ir.Value,
        };

        pub const Store = struct {
            destination: Value,
            value: Value,
        };

        pub const ReadChar = struct {
            result: Register,
            /// The adress of 'i64' into which to read the char into.
            address: Value,
        };

        pub const Load = struct {
            result: Register,
            address: Value,
        };

        pub const BinaryOp = struct {
            kind: BinaryOpKind,
            result: Register,
            lhs: Value,
            rhs: Value,
        };
    };

    pub const BinaryOpKind = enum {
        add,
        sub,
        mul,
        div,
        mod,
        bit_and,
        bit_or,
        bit_xor,
    };

    pub const Value = union(enum) {
        register: Ir.Register,
        int_constant: i64,
        slot_address: *Slot,
        pub fn from(any: anytype) Value {
            inline for (@typeInfo(Value).@"union".fields) |field| {
                if (comptime field.type == @TypeOf(any)) {
                    return @unionInit(Value, field.name, any);
                }
            }
            @compileError("Unexpected type '" ++ @typeName(@TypeOf(any)) ++ "'");
        }
    };

    pub const Slot = struct {
        name: []const u8,
        size: u64,
        alignment: u64,
        pub fn as_value(slot_ptr: *Slot) Ir.Value {
            return .from(slot_ptr);
        }
        pub fn as_lowered_expr(slot_ptr: *Slot) IrGen.LoweredExpr {
            return .from(.from(slot_ptr));
        }
    };

    pub const Register = packed struct {
        index: u64,
        pub fn as_value(register: Register) Ir.Value {
            return .from(register);
        }
        pub fn as_lowered_expr(register: Register) IrGen.LoweredExpr {
            return .from(.from(register));
        }
        pub fn plus(register: Register, amount: u64) Register {
            return .{ .index = register.index + amount };
        }
        pub fn format(register: Register, w: *std.Io.Writer) std.Io.Writer.Error!void {
            try w.print("Ř{d}", .{register.index});
        }
    };
};

pub fn print_ir(ir: Ir, terminal: std.Io.Terminal) !void {
    var printer = IrPrinter{ .ir = ir, .out = .from_std_terminal(terminal) };
    _ = &printer;
    const out: FmtTerminal = printer.out;

    try out.print("<IR with {d} function{s}>\n\n", .{
        ir.functions.items.len,
        if (ir.functions.items.len == 1) "" else "s",
    });

    for (ir.functions.items, 0..) |function, function_idx| {
        if (function_idx != 0) try out.print("\n", .{});

        // Print the header
        try out.print("{BOLD}{MAGENTA}fn{RESET} {s}(", .{function.name});
        for (function.parameters.items, 0..) |parameter, idx| {
            if (idx != 0) try out.print(", ", .{});
            try out.print("{f}", .{fmt_value(parameter.as_value())});
        }
        try out.print("):\n", .{});
        try out.writer.flush();

        // Print the slots
        try out.print("  slots:\n", .{});
        for (function.slots.items) |slot| {
            try out.print("    ", .{});
            try out.print("{f}", .{fmt_value(slot.as_value())});
            try out.print(": size {d}, align {d}\n", .{ slot.size, slot.alignment });
        }

        // Print the basic blocks:
        for (function.basic_blocks.items) |basic_block| {
            try out.print("  {s}:\n", .{basic_block.name});
            for (basic_block.instructions.items) |instruction| {
                try out.print("    ", .{});

                switch (instruction.*) {
                    inline else => |payload| {
                        if (@TypeOf(payload) != void and @hasField(@TypeOf(payload), "result")) {
                            try out.print("{f}", .{fmt_value(payload.result.as_value())});
                            try out.print(" = ", .{});
                        }
                    },
                }

                switch (instruction.*) {
                    .binary_op => {}, // skip
                    else => {
                        try out.print("{BOLD}{MAGENTA}{t}{RESET}", .{instruction.*});
                    },
                }

                switch (instruction.*) {
                    .binary_op => |binary_op| {
                        try out.print(" {BOLD}{MAGENTA}{t}{RESET} {f} {f}", .{
                            binary_op.kind,
                            fmt_value(binary_op.lhs),
                            fmt_value(binary_op.rhs),
                        });
                    },
                    .store => |store| {
                        try out.print(" {f} {BOLD}{MAGENTA}into{RESET} {f}", .{
                            fmt_value(store.value),
                            fmt_value(store.destination),
                        });
                    },
                    inline else => |maybe_payload, tag| print_payload: {
                        const MaybePayload = @TypeOf(maybe_payload);
                        const Payload, const payload = if (@typeInfo(MaybePayload) != .optional)
                            .{ MaybePayload, maybe_payload }
                        else
                            .{ @typeInfo(MaybePayload).optional.child, maybe_payload orelse break :print_payload };

                        switch (@typeInfo(Payload)) {
                            .void => {},
                            .@"struct" => |payload_info| {
                                inline for (payload_info.fields) |field| iteration: {
                                    if (comptime std.mem.eql(u8, field.name, "result")) break :iteration;
                                    switch (comptime field.type) {
                                        ?Ir.Value => {
                                            const value: Ir.Value = @field(payload, field.name) orelse break :iteration;
                                            try out.print(" {f}", .{fmt_value(value)});
                                        },
                                        Ir.Value => {
                                            const value: Ir.Value = @field(payload, field.name);
                                            try out.print(" {f}", .{fmt_value(value)});
                                        },
                                        Ir.Register => {
                                            const value: Ir.Value = (@field(payload, field.name)).as_value();
                                            try out.print(" {f}", .{fmt_value(value)});
                                        },
                                        else => |Unexpected| @compileError(
                                            "Unexpected type '" ++ @typeName(Unexpected) ++ "' of 'Ir.Instruction." ++ @tagName(tag) ++ "." ++ field.name ++ "'",
                                        ),
                                    }
                                }
                            },
                            else => @compileError(
                                "Unexpected type '" ++ @typeName(Payload) ++ "' in 'Ir.Instruction." ++ @tagName(tag) ++ "'",
                            ),
                        }
                    },
                }

                try out.print("\n", .{});
                try out.writer.flush();
            }
        }
    }

    try out.writer.flush();
}

pub fn fmt_value(value: Ir.Value) FmtValue {
    return .{ .value = value };
}

pub const FmtValue = struct {
    value: Ir.Value,
    pub fn format(fmt: FmtValue, w: *std.Io.Writer) std.Io.Writer.Error!void {
        switch (fmt.value) {
            .register => |register| try w.print("r{d}", .{register.index}),
            .int_constant => |int_constant| try w.print("{d}", .{int_constant}),
            .slot_address => |slot_address| try w.print("${s}", .{slot_address.name}),
        }
    }
};

const IrPrinter = struct {
    ir: Ir,
    out: FmtTerminal,
};

test {
    const snap = @import("snapshot_testing.zig");
    const test_options = @import("snapshot_test_options");

    const producer = struct {
        fn producer(input: []const u8, backing_allocator: std.mem.Allocator, out: *std.Io.Writer, err_out: *std.Io.Writer) anyerror!void {
            const source_code = input;
            var arena = std.heap.ArenaAllocator.init(backing_allocator);
            defer arena.deinit();
            const gpa = arena.allocator();

            const tokens: []const ree.frontend.Token = try ree.frontend.tokenize(
                .{ .gpa = gpa, .source_code = source_code },
            );
            var reporter = Reporter{
                .terminal = .{ .mode = .no_color, .writer = err_out },
                .source_code = source_code,
                .filepath = null,
            };
            var parser = ree.frontend.Parser{
                .arena = gpa,
                .next_token_id = .{ .index = 0 },
                .nodes = .empty,
                .reporter = &reporter,
                .tokens = tokens,
            };
            const ast: Ast = parser.parse() catch |err| switch (err) {
                Oom.OutOfMemory => return err,
                ree.frontend.ParseError.invalid_syntax => {
                    try err_out.print("Failed with error: {t}\n", .{err});
                    return;
                },
            };

            var interning_manager = ree.sema.SymbolManager{ .gpa = gpa };
            var lexical_context = ree.sema.LexicalContext.init(gpa);
            defer lexical_context.deinit_assert_empty();

            var sema = Sema{
                .arena = arena.allocator(),
                .ast = ast,
                .symbol_manager = &interning_manager,
                .lexical_context = &lexical_context,
                .reporter = &reporter,
            };

            const terminal = std.Io.Terminal{ .mode = .no_color, .writer = out };

            try out.print("Semantic analysis:\n\n", .{});
            try out.flush();

            sema.type_check() catch |err| {
                try err_out.print("\n\nEncountered error: {t}.", .{err});
                try err_out.flush();
                return;
            };

            try ree.frontend.print_ast(arena.allocator(), terminal, sema.ast, &sema);

            var irgen: IrGen = IrGen{
                .arena = arena.allocator(),
                .ir = .{ .functions = .empty },
                .sema = &sema,
                .reporter = &reporter,
                .ast = sema.ast,
            };

            try out.print("\n\nLowering to IR:\n\n", .{});
            try out.flush();

            irgen.do_lowering() catch |err| {
                try err_out.print("\n\nEncountered error: {t}.", .{err});
                try err_out.flush();
                return;
            };

            try print_ir(irgen.ir, terminal);
        }
    }.producer;

    const options = test_options;
    try snap.run_snapshot_tests(.{
        .snapshots_dir = options.snapshots_dir ++ "/irgen",
        .test_inputs_dir = options.test_inputs_dir ++ "/irgen",
        .test_name = "lowering to IR",
        .producer = producer,
        .be_verbose = options.be_verbose,
        .show_diff = options.show_diff,
        .accept_new_snapshots = options.accept_new_snapshots,
    });
}
