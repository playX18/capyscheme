# Debugging

There are two ways to debug a Scheme program.

| | `capy --debugger FILE`, `capy --dap` | lldb or gdb with `tools/debugger/capy.py` |
|---|---|---|
| What runs | bytecode, on the interpreter | compiled code, as in a normal run |
| Breakpoints | any line of code compiled for debugging | any compiled procedure or line |
| For | Scheme programs | machine code, and Scheme programs where the compiled code matters |

## lldb and gdb

Load the script before the program runs, on the runtime executable (`capy-rt`):

```sh
lldb -o 'command script import tools/debugger/capy.py' -- stage-2/capy-rt -g -O0 -s program.scm
gdb -x tools/debugger/capy.py --args stage-2/capy-rt -g -O0 -s program.scm
```

The script sets `CAPY_JIT_GDB=1`, which makes the runtime register each piece of
compiled code with the debugger, with its name and a DWARF line table. It works on
Linux and on macOS (lldb, whose `plugin.jit-loader.gdb.enable` setting the script
turns on).

### Native commands

A compiled procedure is a function named `scm_NAME`, an unnamed one
`scm_lambda@FILE_LINE`. Breakpoints by function or by `file.scm:LINE`,
`disassemble --mixed` (`disassemble /s` in gdb), instruction stepping and register
reads work as for any native code. A breakpoint stays pending until the code is
compiled, which happens once a procedure is hot.

### Scheme commands

| Command | |
|---|---|
| `capy bt [-v]` | the Scheme backtrace, with `-v` the variables of its frames |
| `capy locals [FRAME]` | the variables of one frame |
| `capy print NAME` | a variable, from the innermost frame that has it; `-f N` picks the frame |
| `capy print 0xBITS` or `$REG` | the value a word or a register holds |
| `capy eval EXPR` | run on to the next safepoint and evaluate there |
| `capy break NAME` or `FILE:LINE` | a breakpoint in compiled code |
| `capy disasm` | the machine code of the innermost Scheme frame |

### What to expect

- **Variables** need code compiled with `-g`, at level 0 or 1. They are known in
  the frame stopped at the start of an expression and in the frames that are
  waiting for a call.
- **`capy eval` moves the program on.** A debugger can stop between two machine
  instructions, where the collector cannot run, so the thread evaluates at its next
  safepoint: a procedure entry or a loop iteration. Other breakpoints are passed
  over meanwhile. The expression sees the global environment and the variables of
  the frame at the safepoint, which may not be the frame you were looking at. A
  thread waiting for input reaches no safepoint.
- **The commands call into the stopped program.** Stopped inside the allocator or
  the collector, such a call can hang; the debugger gives up after ten seconds.
- **Where a frame is.** `capy bt` reads the Scheme stack from the innermost frame
  when that is compiled code. Stopped elsewhere, such as inside a primitive, it
  starts at the frame the runtime last parked, which may be older.
- **Optimized code** has lines at its checks and calls only, shows inlined code
  under the name of the procedure it was inlined into, and has no variables.
- **Cost.** Every compiled procedure becomes a module of the debugger, which makes
  loading symbols slow in a large program.
