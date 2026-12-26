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
        irgen.ir.functions.append(irgen.arena, function: {
            const ptr = irgen.arena.create(Ir.Function) catch |oom| oom_panic(oom);
            ptr.* = Ir.Function{ .basic_blocks = .empty };
            break :function ptr;
        }) catch |oom| oom_panic(oom);

        irgen.current_function = irgen.ir.functions.items[0];

        irgen.current_function.basic_blocks.append(irgen.arena, bb: {
            const ptr = irgen.arena.create(Ir.BasicBlock) catch |oom| oom_panic(oom);
            ptr.* = Ir.BasicBlock{ .instructions = .empty };
            break :bb ptr;
        }) catch |oom| oom_panic(oom);

        irgen.current_basic_block = irgen.current_function.basic_blocks.items[0];
        irgen.next_instruction_index = 0;

        const root = irgen.ast.root.data.root;
        assert(root.declarations.len == 1);
        const main_fn = root.declarations[0].data.declaration.inital_value.?.data.function_literal;
        const body_statements = main_fn.body.data.block.statements;
        for (body_statements) |*statement| {
            _ = try irgen.lower_statement(statement);
        }
    }

    fn lower_statement(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        switch (node.data) {
            .declaration => try irgen.lower_declaration(node),
            .assignment => try irgen.lower_assignment(node),
            else => return irgen.todo(node, "implement lowering of the '{t}' AST node", .{node.data}),
        }
    }

    fn lower_assignment(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        const assignment = node.data.assignment;
        // assignment.
        //  TODO: continue here after you are done below ↓
    }

    fn lower_lvalue(irgen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
        //  TODO: continue here, then continue above 🢰
    }

    fn lower_declaration(irgen: *IrGen, node: *Ast.Node) InnerError!void {
        const declaration = node.data.declaration;

        if (declaration.kind == .val) {
            return irgen.todo(node, "implement lowering of 'val' declarations (these could be pretty trivial i think?)", .{});
        }

        const register = irgen.new_register();
        irgen.emit_instruction(.{ .alloca = .{ .result = register } });

        if (declaration.inital_value) |initial_value_node| {
            const initial_value: Ir.Value = try irgen.lower_expression(initial_value_node);
            irgen.emit_instruction(.{ .store = .{ .destination = .from(register), .value = initial_value } });
        }

        // declaration.inital_value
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
        //  TODO:
        return irgen.todo(node, "lowering of expression without comptime-known value", .{});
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

    // fn lower_lvalue(ir_gen: *IrGen, node: *Ast.Node) InnerError!Ir.Value {
    //     //
    // }
};

pub const Position = struct {
    function_index: usize,
    basic_block_index: usize,
    instruction_index: usize,
};

pub const Ir = struct {
    functions: std.ArrayList(*Function),

    pub const Function = struct {
        basic_blocks: std.ArrayList(*BasicBlock),
    };

    pub const BasicBlock = struct {
        instructions: std.ArrayList(*Instruction),
    };

    pub const Instruction = union(enum) {
        // print_int: Value,

        /// Allocates 64 bits on the stack
        alloca: Alloca,
        store: Store,
        binary_op: BinaryOp,

        pub const Store = struct {
            /// Address (pointer) where to store the value.
            destination: Value,
            value: Value,
        };

        pub const Alloca = struct {
            result: Register,
        };
        pub const BinaryOp = struct {
            kind: Kind,
            result: Register,
            lhs: Value,
            rhs: Value,
            pub const Kind = enum {
                add,
                sub,
                mul,
                div,
                mod,
                bit_and,
                bit_or,
                bit_xor,
            };
        };
    };

    pub const Value = union(enum) {
        register: Register,
        int_constant: i64,
        pub fn from(any: anytype) Value {
            const T = @TypeOf(any);
            switch (T) {
                Register => return .{ .register = any },
                i64 => return .{ .int_constant = any },
                else => @compileError("Unexpected type '" ++ @typeName(T) ++ "'"),
            }
        }
    };

    pub const Register = packed struct {
        index: u64,
    };
};

pub fn print_ir(ir: Ir, terminal: std.Io.Terminal) !void {
    var printer = IrPrinter{ .ir = ir, .out = .from_std_terminal(terminal) };
    try printer.out.print("<IR with {d} functions> (todo: implement proper printing)\n", .{ir.functions.items.len});
    try printer.out.writer.flush();
}

const IrPrinter = struct {
    ir: Ir,
    out: FmtTerminal,
};
