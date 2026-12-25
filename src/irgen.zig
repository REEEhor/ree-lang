const std = @import("std");
const Oom = std.mem.Allocator.Error;
const assert = std.debug.assert;

const ree = @import("root.zig");

const FmtTerminal = ree.FmtTerminal;

const Ast = ree.frontend.Ast;

const Sema = ree.sema.Sema;
const oom_panic = ree.sema.oom_panic;

pub const IrGen = struct {
    arena: std.mem.Allocator,
    //
};

pub const Ir = struct {
    functions: std.ArrayList(Function),

    pub const Function = struct {
        basic_blocks: std.ArrayList(BasicBlock),
    };

    pub const BasicBlock = struct {
        instructions: std.ArrayList(Instruction),
    };

    pub const Instruction = union(enum) {
        print_int: Val,
    };

    pub const Val = union(enum) {
        xd,
    };
};
