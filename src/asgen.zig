const std = @import("std");
const assert = std.debug.assert;

const ree = @import("root.zig");

const FmtTerminal = ree.FmtTerminal;
const oom_panic = ree.sema.oom_panic;

const Ir = ree.irgen.Ir;

pub const AsGen = struct {
    arena: std.mem.Allocator,
    generated_functions: std.ArrayList(Assembly.Function),
    ir: Ir,
    error_writer: *std.Io.Writer,
    slot_offset_map: std.AutoHashMap(*Ir.Slot, i64),
    current_function: *Assembly.Function = undefined,
    first_function_register_TODO_remove_this: Ir.Register = undefined,
    symbol_map: std.StringArrayHashMapUnmanaged(void) = .empty,

    pub fn generate_assembly(asgen: *AsGen) !Assembly {
        asgen.current_function = asgen.generated_functions.addOne(asgen.arena) catch |oom| oom_panic(oom);
        asgen.current_function.* = Assembly.Function{
            .name_symbol = asgen.get_symbol("_start"),
            .instructions = .empty,
            .label_map = .empty,
        };

        asgen.emit_instruction(.{ .xor = .{ .dest = .ebp, .operand = .ebp } });
        asgen.emit_instruction(.{ .call = .{ .symbol = asgen.get_symbol("ree.main") } });

        asgen.emit_instruction(.{ .mov = .{ .dest = .rdi, .src = .rax } }); // Set the main's return value as the exit code

        asgen.emit_instruction(.{ .mov = .{ .dest = .eax, .src = .imm(60) } }); // 60 = syscall for exit
        asgen.emit_instruction(.syscall);

        asgen.current_function = undefined;

        try asgen.generate_function(asgen.ir.main_fn.?);

        return Assembly{
            .symbol_map = asgen.symbol_map,
            .functions = asgen.generated_functions,
        };
    }

    fn get_symbol(asgen: *AsGen, text: []const u8) Assembly.Symbol {
        return asgen.get_symbol_fmt("{s}", .{text});
    }
    fn get_symbol_fmt(asgen: *AsGen, comptime fmt: []const u8, args: anytype) Assembly.Symbol {
        const text = std.fmt.allocPrint(asgen.arena, fmt, args) catch |oom| oom_panic(oom);
        const gop = asgen.symbol_map.getOrPut(asgen.arena, text) catch |oom| oom_panic(oom);
        if (gop.found_existing) {
            asgen.arena.free(text);
        }
        return .from_int(gop.index);
    }
    fn get_symbol_text(asgen: *AsGen, symbol: Assembly.Symbol) []const u8 {
        return asgen.symbol_map.keys()[symbol.as_int()];
    }

    fn generate_function(asgen: *AsGen, ir_function: *Ir.Function) !void {

        // Register the new function

        asgen.current_function = asgen.generated_functions.addOne(asgen.arena) catch |oom| oom_panic(oom);
        asgen.current_function.* = Assembly.Function{
            .name_symbol = asgen.get_symbol_fmt("ree.{s}", .{ir_function.name}),
            .instructions = .empty,
            .label_map = .empty,
        };
        defer asgen.current_function = undefined;
        const saved_functions_len = asgen.generated_functions.items.len;
        assert(asgen.generated_functions.items.len == saved_functions_len);

        asgen.first_function_register_TODO_remove_this = ir_function.smallest_register;
        defer asgen.first_function_register_TODO_remove_this = undefined;

        // Handle stack slots allocation

        asgen.slot_offset_map.clearRetainingCapacity();

        const is_sorted = std.sort.isSorted(*Ir.Slot, ir_function.slots.items, {}, comparator_slots_by_alignment_descending);
        assert(is_sorted);

        const stack_pointer_offset = stack_pointer_offset: {
            const size_of_previous_base_pointer = 8;

            // At "[rbp - 0]", there will be the previous base pointer stored, locals start after this.
            var current_base_ptr_offset: i64 = -size_of_previous_base_pointer;

            for (ir_function.slots.items) |slot| {
                current_base_ptr_offset = -std.mem.alignForward(i64, -current_base_ptr_offset, @intCast(slot.alignment));

                if (slot.alignment != 8) {
                    return asgen.todo("Slots with alignment of '{d}' bytes.", .{slot.alignment});
                }
                asgen.slot_offset_map.putNoClobber(slot, current_base_ptr_offset) catch |oom| oom_panic(oom);

                current_base_ptr_offset += @intCast(slot.size);
            }

            const minimum_required_stack_pointer_alignment_for_some_reason = 16;
            current_base_ptr_offset = -std.mem.alignForward(i64, -current_base_ptr_offset, minimum_required_stack_pointer_alignment_for_some_reason);

            break :stack_pointer_offset current_base_ptr_offset;
        };

        // Generate the function prelude

        asgen.emit_instruction(.{ .push = .{ .operand = .rbp } });
        asgen.emit_instruction(.{ .mov = .{ .dest = .rbp, .src = .rsp } });
        asgen.emit_instruction(.{ .sub = .{ .dest = .rsp, .operand = .imm(-stack_pointer_offset) } });

        // Generate the body of the function

        const entry_bb: *Ir.BasicBlock = ir_function.basic_blocks.items[0];
        for (entry_bb.instructions.items) |ir_instruction| {
            switch (ir_instruction.*) {
                .ret => |ret| try asgen.generate_ret(ret),
                inline else => {
                    return asgen.todo("Generate assembly for the '{t}' IR instruction.", .{ir_instruction.*});
                },
            }
        }

        // Generate the function epilogue

        // asgen.emit_instruction(.{ .mov = .{ .dest = .rsp, .src = .rbp } });
        // asgen.emit_instruction(.{ .pop = .{ .operand = .rbp } });
        // asgen.emit_instruction(.ret);
    }

    fn generate_ret(asgen: *AsGen, ret: Ir.Instruction.Ret) !void {
        if (ret.return_value) |return_value| {
            // Set the return value
            switch (return_value) {
                .register => |register| {
                    const source = try asgen.operand_from_ir_register(register);
                    asgen.emit_instruction(.{ .mov = .{ .dest = .rax, .src = source } });
                },
                .int_constant => |int_constant| {
                    asgen.emit_instruction(.{ .mov = .{ .dest = .rax, .src = .imm(int_constant) } });
                },
                .slot_address => |slot| {
                    const offset = asgen.slot_offset_map.get(slot).?;
                    asgen.emit_instruction(.{ .mov = .{ .dest = .rax, .src = .mem(.rbp, offset) } });
                },
            }
        }

        // Pop locals from the stack by setting the stack pointer to the base pointer
        asgen.emit_instruction(.{ .mov = .{ .dest = .rsp, .src = .rbp } });
        // Restore the previuos base pointer
        asgen.emit_instruction(.{ .pop = .{ .operand = .rbp } });
        asgen.emit_instruction(.ret);
    }

    fn operand_from_ir_register(asgen: *AsGen, ir_register: Ir.Register) !Assembly.Instruction.Operand {
        const index = asgen.first_function_register_TODO_remove_this.index - ir_register.index;
        if (!(8 <= index and index <= 15)) {
            return asgen.todo("Ir register index too large: {d}", .{index});
        }
        const register = Assembly.Register{
            .id = @enumFromInt(index),
            .width = .@"64",
        };
        return register.as_operand();
    }

    fn emit_instruction(asgen: *AsGen, instruction: Assembly.Instruction) void {
        asgen.current_function.instructions.append(asgen.arena, instruction) catch |oom| oom_panic(oom);
    }

    fn todo(asgen: *AsGen, comptime format: []const u8, args: anytype) error{TODO} {
        _ = &asgen;
        asgen.error_writer.print("TODO[assembly generation]: " ++ format ++ "\n", args) catch {};
        asgen.error_writer.flush() catch {};
        return error.TODO;
    }

    comptime {
        for (std.meta.declarations(AsGen)) |decl| {
            _ = &@field(AsGen, decl.name);
        }
    }
};

/// Representation of the x86_64 assembly.
pub const Assembly = struct {
    functions: std.ArrayList(Function),
    symbol_map: std.StringArrayHashMapUnmanaged(void),

    fn get_symbol_text(assembly: Assembly, symbol: Assembly.Symbol) []const u8 {
        return assembly.symbol_map.keys()[symbol.as_int()];
    }

    pub const Function = struct {
        name_symbol: Assembly.Symbol,
        instructions: std.ArrayList(Instruction),
        label_map: std.AutoHashMapUnmanaged(Symbol, Label),
    };

    pub const Symbol = enum(u64) {
        _,
        pub fn from_int(int: u64) Symbol {
            return @enumFromInt(int);
        }
        pub fn as_int(symbol: Symbol) u64 {
            return @intFromEnum(symbol);
        }
    };

    pub const Label = struct {
        instruction: InstructionId,
        symbol: Assembly.Symbol,
    };

    pub const InstructionId = enum(u64) { _ };

    pub const Instruction = union(enum) {
        mov: Mov,
        lea: Lea,
        add: Add,
        sub: Sub,
        imul: IMul,
        idiv: IDiv,
        neg: Neg,
        call: Call,
        push: Push,
        pop: Pop,
        xor: Xor,
        syscall,
        ret,

        pub const Pop = struct {
            operand: Operand,
        };

        pub const Push = struct {
            operand: Operand,
        };

        pub const Call = struct {
            symbol: Assembly.Symbol,
        };

        pub const Neg = struct {
            operand_and_dest: Operand,
        };

        pub const IMul = struct {
            operand: Operand,
            pub const lhs: RegisterId = .ax;
        };

        pub const IDiv = struct {
            operand: Operand,
            pub const quotient: RegisterId = .ax;
            pub const remainder: RegisterId = .dx;
        };

        pub const Add = struct {
            dest: Operand,
            operand: Operand,
        };

        pub const Sub = struct {
            dest: Operand,
            operand: Operand,
        };

        pub const Xor = struct {
            dest: Operand,
            operand: Operand,
        };

        /// Represents
        /// ` lea dest, [base + index*scale + offset] `
        pub const Lea = struct {
            dest: Register,
            base: ?Register = null,
            index: ?Register = null,
            scale: Scale = .@"1",
            offset: u32 = 0,
            pub const Scale = enum(u32) {
                @"1" = 1,
                @"2" = 2,
                @"4" = 4,
                @"8" = 8,
            };
        };

        pub const Mov = struct {
            dest: Operand,
            src: Operand,
        };

        pub const Operand = union(enum) {
            immediate: i64,
            register: Register,
            memory: Memory,

            pub fn imm(value: i64) Operand {
                return .{ .immediate = value };
            }

            pub fn mem(register: Register, offset: i64) Operand {
                return .{ .memory = .{ .register = register, .offset = offset } };
            }

            // zig fmt: off
            pub const eax     = Register.eax.as_operand();
            pub const ecx     = Register.ecx.as_operand();
            pub const edx     = Register.edx.as_operand();
            pub const ebx     = Register.ebx.as_operand();
            pub const esp     = Register.esp.as_operand();
            pub const esi     = Register.esi.as_operand();
            pub const edi     = Register.edi.as_operand();
            pub const ebp     = Register.ebp.as_operand();
            pub const eip     = Register.eip.as_operand();
            pub const @"r8d"  = Register.@"r8d".as_operand();
            pub const @"r9d"  = Register.@"r9d".as_operand();
            pub const @"r10d" = Register.@"r10d".as_operand();
            pub const @"r11d" = Register.@"r11d".as_operand();
            pub const @"r12d" = Register.@"r12d".as_operand();
            pub const @"r13d" = Register.@"r13d".as_operand();
            pub const @"r14d" = Register.@"r14d".as_operand();
            pub const @"r15d" = Register.@"r15d".as_operand();

            pub const rax   = Register.rax.as_operand();
            pub const rcx   = Register.rcx.as_operand();
            pub const rdx   = Register.rdx.as_operand();
            pub const rbx   = Register.rbx.as_operand();
            pub const rsp   = Register.rsp.as_operand();
            pub const rsi   = Register.rsi.as_operand();
            pub const rdi   = Register.rdi.as_operand();
            pub const rbp   = Register.rbp.as_operand();
            pub const rip   = Register.rip.as_operand();
            pub const @"r8"  = Register.@"r8".as_operand();
            pub const @"r9"  = Register.@"r9".as_operand();
            pub const @"r10" = Register.@"r10".as_operand();
            pub const @"r11" = Register.@"r11".as_operand();
            pub const @"r12" = Register.@"r12".as_operand();
            pub const @"r13" = Register.@"r13".as_operand();
            pub const @"r14" = Register.@"r14".as_operand();
            pub const @"r15" = Register.@"r15".as_operand();
            // zig fmt: on

            pub fn format(operand: Operand, w: *std.Io.Writer) !void {
                switch (operand) {
                    .immediate => |value| try w.print("{d}", .{value}),
                    .register => |register| try w.print("{f}", .{register}),
                    .memory => |memory| {
                        const register = memory.register;
                        const offset = memory.offset;
                        const sign: []const u8 = if (offset >= 0) "+" else "-";
                        //  WARN:  Here we assume 'qword' always - not correct probably.
                        try w.print(
                            "qword ptr [{f}{s}{d}]",
                            .{ register, sign, @abs(offset) },
                        );
                    },
                }
            }
        };

        pub const Memory = struct {
            register: Register,
            offset: i64,
            pub fn as_operand(register_with_offset: Memory) Instruction.Operand {
                return .{ .memory = register_with_offset };
            }
        };
    };

    pub const Register = struct {
        id: RegisterId,
        width: RegisterWidth,

        // zig fmt: off
        pub const eax     = RegisterId.ax   .of_width(.@"32");
        pub const ecx     = RegisterId.cx   .of_width(.@"32");
        pub const edx     = RegisterId.dx   .of_width(.@"32");
        pub const ebx     = RegisterId.bx   .of_width(.@"32");
        pub const esp     = RegisterId.sp   .of_width(.@"32");
        pub const esi     = RegisterId.si   .of_width(.@"32");
        pub const edi     = RegisterId.di   .of_width(.@"32");
        pub const ebp     = RegisterId.bp   .of_width(.@"32");
        pub const eip     = RegisterId.ip   .of_width(.@"32");
        pub const @"r8d"  = RegisterId.@"8" .of_width(.@"32");
        pub const @"r9d"  = RegisterId.@"9" .of_width(.@"32");
        pub const @"r10d" = RegisterId.@"10".of_width(.@"32");
        pub const @"r11d" = RegisterId.@"11".of_width(.@"32");
        pub const @"r12d" = RegisterId.@"12".of_width(.@"32");
        pub const @"r13d" = RegisterId.@"13".of_width(.@"32");
        pub const @"r14d" = RegisterId.@"14".of_width(.@"32");
        pub const @"r15d" = RegisterId.@"15".of_width(.@"32");

        pub const rax   = RegisterId.ax   .of_width(.@"64");
        pub const rcx   = RegisterId.cx   .of_width(.@"64");
        pub const rdx   = RegisterId.dx   .of_width(.@"64");
        pub const rbx   = RegisterId.bx   .of_width(.@"64");
        pub const rsp   = RegisterId.sp   .of_width(.@"64");
        pub const rsi   = RegisterId.si   .of_width(.@"64");
        pub const rdi   = RegisterId.di   .of_width(.@"64");
        pub const rbp   = RegisterId.bp   .of_width(.@"64");
        pub const rip   = RegisterId.ip   .of_width(.@"64");
        pub const @"r8"  = RegisterId.@"8" .of_width(.@"64");
        pub const @"r9"  = RegisterId.@"9" .of_width(.@"64");
        pub const @"r10" = RegisterId.@"10".of_width(.@"64");
        pub const @"r11" = RegisterId.@"11".of_width(.@"64");
        pub const @"r12" = RegisterId.@"12".of_width(.@"64");
        pub const @"r13" = RegisterId.@"13".of_width(.@"64");
        pub const @"r14" = RegisterId.@"14".of_width(.@"64");
        pub const @"r15" = RegisterId.@"15".of_width(.@"64");
        // zig fmt: on

        pub fn as_operand(register: Register) Instruction.Operand {
            return .{ .register = register };
        }
        pub fn with_offset(register: Register, offset: i64) Instruction.Operand {
            return .{ .memory = .{ .register = register, .offset = offset } };
        }
        pub fn format(register: Register, w: *std.Io.Writer) !void {
            const name = @tagName(register.id);
            switch (register.id) {
                .ax, .cx, .dx, .bx => switch (register.width) {
                    .@"8" => try w.print("{c}l", .{name[0]}),
                    .@"16" => try w.writeAll(name),
                    .@"32" => try w.print("e{s}", .{name}),
                    .@"64" => try w.print("r{s}", .{name}),
                },
                .sp, .bp, .si, .di, .ip => switch (register.width) {
                    .@"8" => {
                        assert(register.id != .ip); // ip has no 8-bit form
                        try w.print("{s}l", .{name});
                    },
                    .@"16" => try w.writeAll(name),
                    .@"32" => try w.print("e{s}", .{name}),
                    .@"64" => try w.print("r{s}", .{name}),
                },
                .@"8", .@"9", .@"10", .@"11", .@"12", .@"13", .@"14", .@"15" => {
                    const suffix = switch (register.width) {
                        .@"8" => "b",
                        .@"16" => "w",
                        .@"32" => "d",
                        .@"64" => "",
                    };
                    try w.print("r{s}{s}", .{ name, suffix });
                },
            }
        }
    };
    pub const RegisterWidth = enum(u8) {
        @"8" = 8,
        @"16" = 16,
        @"32" = 32,
        @"64" = 64,
    };

    pub const RegisterId = enum(u5) {
        ax,
        cx,
        dx,
        bx,
        sp,
        bp,
        si,
        di,
        @"8" = 8,
        @"9" = 9,
        @"10" = 10,
        @"11" = 11,
        @"12" = 12,
        @"13" = 13,
        @"14" = 14,
        @"15" = 15,
        ip,
        pub fn of_width(reg_id: RegisterId, width: RegisterWidth) Register {
            return .{ .id = reg_id, .width = width };
        }
    };
};

pub fn print_assembly(assembly: Assembly, terminal: std.Io.Terminal) !void {
    const out = FmtTerminal.from_std_terminal(terminal);

    try out.print(".intel_syntax noprefix   # we want to be sane\n", .{});
    try out.println();

    try out.print(".section .text\n", .{});
    try out.println();

    try out.print(".globl _start\n", .{});
    try out.println();

    for (assembly.functions.items) |function| {
        try print_function(assembly, function, out);
        try out.println();
    }

    try out.writer.flush();
}

fn print_function(as: Assembly, function: Assembly.Function, out: FmtTerminal) !void {
    try out.print("{s}:\n", .{as.get_symbol_text(function.name_symbol)});

    //  TODO: don't ignore labels

    try out.writer.flush();

    for (function.instructions.items) |instruction| {
        try out.print("    ", .{}); // print indent
        switch (instruction) {
            else => try out.print("{t}", .{instruction}),
        }
        switch (instruction) {
            inline .xor, .add, .sub => |arith| try out.print(" {f}, {f}", .{ arith.dest, arith.operand }),
            .mov => |mov| try out.print(" {f}, {f}", .{ mov.dest, mov.src }),
            .call => |call| try out.print(" {s}", .{as.get_symbol_text(call.symbol)}),

            inline else => |payload| {
                switch (comptime @typeInfo(@TypeOf(payload))) {
                    .void => {
                        // We presume there is nothing to do...
                    },
                    .@"struct" => |payload_info| {
                        inline for (payload_info.fields, 0..) |field, field_index| {
                            if (field_index != 0) try out.print(",", .{});
                            switch (field.type) {
                                i64 => try out.print(" {d}", .{@field(payload, field.name)}),
                                Assembly.Instruction.Operand => try out.print(" {f}", .{@field(payload, field.name)}),
                                else => {
                                    std.debug.print("TODO: printing of the '{t}' instruction \n", .{instruction});
                                    return error.TODO;
                                },
                            }
                        }
                    },
                    else => {
                        std.debug.print("TODO: printing of the '{t}' instruction \n", .{instruction});
                        return error.TODO;
                    },
                }
            },
        }
        try out.print("\n", .{});
        try out.writer.flush();
    }
}

fn comparator_slots_by_alignment_descending(_: void, lhs: *Ir.Slot, rhs: *Ir.Slot) bool {
    return lhs.alignment > rhs.alignment;
}
