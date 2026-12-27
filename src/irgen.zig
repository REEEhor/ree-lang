const std = @import("std");
const Oom = std.mem.Allocator.Error;
const assert = std.debug.assert;

const ree = @import("root.zig");

const FmtTerminal = ree.FmtTerminal;

const Ast = ree.frontend.Ast;
const Reporter = ree.frontend.Reporter;

const Sema = ree.sema.Sema;
const oom_panic = ree.sema.oom_panic;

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

    pub const InnerError = error{ already_reported, TODO };

    fn do_lowering_inner(irgen: *IrGen) InnerError!void {
        const root = irgen.ast.root.data.root;
        assert(root.declarations.len == 1);
        const main_fn = root.declarations[0].data.declaration.inital_value.?.data.function_literal;
        const body_statements = main_fn.body.data.block.statements;

        irgen.ir.functions.append(irgen.arena, function: {
            const ptr = irgen.arena.create(Ir.Function) catch |oom| oom_panic(oom);
            ptr.* = Ir.Function{
                .basic_blocks = .empty,
                .slots = .empty,
                .name = irgen.ast.text_at(root.declarations[0].data.declaration.identifier),
                .parameters = .empty,
            };
            break :function ptr;
        }) catch |oom| oom_panic(oom);

        irgen.current_function = irgen.ir.functions.items[0];

        irgen.current_function.basic_blocks.append(irgen.arena, bb: {
            const ptr = irgen.arena.create(Ir.BasicBlock) catch |oom| oom_panic(oom);
            ptr.* = Ir.BasicBlock{
                .instructions = .empty,
                .name = irgen.str_concat(&.{ irgen.current_function.name, ".bb0" }),
            };
            break :bb ptr;
        }) catch |oom| oom_panic(oom);

        irgen.current_basic_block = irgen.current_function.basic_blocks.items[0];
        irgen.next_instruction_index = 0;
        for (body_statements) |*statement| {
            _ = try irgen.lower_statement(statement);
        }
    }

    fn lower_statement(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        switch (node.data) {
            .declaration => try irgen.lower_declaration(node),
            .assignment => try irgen.lower_assignment(node),
            else => return irgen.todo(node, "Implement lowering of the '{t}' AST node", .{node.data}),
        }
    }

    fn lower_assignment(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        const assignment = node.data.assignment;
        const destination: Ir.Value = try irgen.lower_lvalue(assignment.dest);
        const source: Ir.Value = try irgen.lower_expression(assignment.src);
        irgen.emit_instruction(.{ .store = .{ .destination = destination, .value = source } });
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

    fn lower_declaration(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        const declaration = node.data.declaration;

        if (declaration.kind == .val) {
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
            const initial_value: Ir.Value = try irgen.lower_expression(initial_value_node);
            irgen.emit_instruction(.{ .store = .{ .destination = .from(slot), .value = initial_value } });
        }
    }

    fn lower_expression(irgen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
        if (node.comptime_value) |comptime_value| {
            switch (comptime_value) {
                .integer => |integer| return Ir.Value{ .int_constant = integer },
                .boolean => |boolean| return Ir.Value{ .int_constant = @intFromBool(boolean) },
                .type => @panic("unreachable"),
                .function => @panic("unreachable"),
                .void => @panic("unreachable"),
            }
        }

        return switch (node.data) {
            .integer_literal => irgen.report_internal_err(node, "Integer literal has a comptime known value", .{}),
            .string_literal => irgen.todo(node, "Lowering of string_literal node (will be an array presumably)", .{}),
            .function_literal => irgen.report_internal_err(node, "Function literal has a comptime known value", .{}),
            .struct_literal => irgen.todo(node, "Lowering of struct_literals", .{}),
            .identifier => irgen.lower_identifier_expression(node),
            .binary_op => irgen.lower_binary_op_expression(node),
            .unary_op,
            .function_call,
            .parentheses,
            .field_access,
            .@"if",
            .deref,
            .return_statement,
            .pointer_to,
            .implicit_coersion,
            => irgen.todo(node, "Lowering of the expression of kind '{t}'", .{node.data}),
            else => irgen.report_internal_err(node, "Tried to lower '{t}' (not an expression) as an expreesion.", .{node.data}),
        };
    }

    fn lower_identifier_expression(irgen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
        const identifier = node.data.identifier;
        const result_register = irgen.new_register();
        irgen.emit_instruction(.{ .load = .{ .result = result_register, .address = identifier.symbol_data.?.ir_value } });
        return result_register.as_value();
    }

    fn lower_binary_op_expression(irgen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
        const binary_op = node.data.binary_op;
        const lhs = try irgen.lower_expression(binary_op.lhs);
        const rhs = try irgen.lower_expression(binary_op.rhs);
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
                const result_register = irgen.new_register();
                irgen.emit_instruction(.{ .binary_op = .{
                    .kind = op_kind,
                    .lhs = lhs,
                    .rhs = rhs,
                    .result = result_register,
                } });
                return result_register.as_value();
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

    fn new_register(irgen: *IrGen) Ir.Register {
        irgen.next_register_index += 1;
        return .{ .index = irgen.next_register_index - 1 };
    }

    fn emit_instruction(irgen: *IrGen, instruction: Ir.Instruction) void {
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

    // fn lower_lvalue(ir_gen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
    //     //
    // }
};

pub const Ir = struct {
    functions: std.ArrayList(*Function),

    pub const Function = struct {
        name: []const u8,
        slots: std.ArrayList(*Slot),
        basic_blocks: std.ArrayList(*BasicBlock),
        parameters: std.ArrayList(Register),
    };

    pub const BasicBlock = struct {
        name: []const u8,
        instructions: std.ArrayList(*Instruction),
    };

    pub const Instruction = union(enum) {
        store: Store,
        load: Load,
        binary_op: BinaryOp,

        pub const Store = struct {
            destination: Value,
            value: Value,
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
    };

    pub const Register = packed struct {
        index: u64,
        pub fn as_value(register: Register) Ir.Value {
            return .from(register);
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

    for (ir.functions.items) |function| {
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
                        if (@hasField(@TypeOf(payload), "result")) {
                            try out.print("{f}", .{fmt_value(payload.result.as_value())});
                            try out.print(" = ", .{});
                        }
                    },
                }

                switch (instruction.*) {
                    .binary_op => {}, // skip
                    else => {
                        try out.print("{BOLD}{MAGENTA}{t}{RESET} ", .{instruction.*});
                    },
                }

                switch (instruction.*) {
                    .binary_op => |binary_op| {
                        try out.print("{BOLD}{MAGENTA}{t}{RESET} {f} {f}", .{
                            binary_op.kind,
                            fmt_value(binary_op.lhs),
                            fmt_value(binary_op.rhs),
                        });
                    },
                    .store => |store| {
                        try out.print("{f} {BOLD}{MAGENTA}into{RESET} {f}", .{
                            fmt_value(store.value),
                            fmt_value(store.destination),
                        });
                    },
                    .load => |load| {
                        try out.print("{f}", .{fmt_value(load.address)});
                    },
                }

                try out.print("\n", .{});
                try out.writer.flush();
            }
        }
    }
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
