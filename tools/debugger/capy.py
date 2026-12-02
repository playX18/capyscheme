"""Scheme support for lldb and gdb.

    (lldb) command script import tools/debugger/capy.py
    (gdb)  source tools/debugger/capy.py

Load it before the program runs: it asks the runtime to describe its compiled
code to the debugger (CAPY_JIT_GDB=1). Compiled procedures are then functions
named scm_NAME with source lines, so breakpoints by name or FILE:LINE,
disassembly and stepping work as for native code. `capy help` lists the commands
that speak Scheme.
"""

import os
import re
import shlex

HELP = """\
capy bt [-v]           the Scheme backtrace, with -v the variables of its frames
capy locals [FRAME]    the variables of a frame (compile with -g)
capy print NAME        a variable; -f FRAME looks in that frame
capy print 0xBITS      the value a word is, such as a register: capy print $x0
capy eval EXPR         run on to the next safepoint and evaluate EXPR there,
                       passing over breakpoints
capy break NAME        stop in the compiled code of a procedure
capy break FILE:LINE   stop at a line of compiled code
capy disasm            the machine code of the innermost Scheme frame, with sources
"""

# The register compiled code keeps the Scheme frame in, and the one the
# interpreter keeps the bytecode address in.
REGISTERS = {
    "aarch64": ("x20", "x23"),
    "arm64": ("x20", "x23"),
    "x86_64": ("rbp", "r8"),
}


def c_string(text):
    return '"%s"' % "".join(
        chr(b) if 32 <= b < 127 and chr(b) not in '"\\' else "\\%03o" % b
        for b in text.encode()
    )


class Failure(Exception):
    pass


class Scheme:
    """The commands, over a debugger that gives `frames`, `call`, `string`,
    `evaluate_word`, `continue_to`, `native_break` and `disassemble`."""

    def state(self):
        """(frame register, machine address, bytecode address, source) when the
        program is stopped in compiled code, all zero for the frame the runtime
        parked when it is stopped elsewhere."""
        fp_name, ip_name = self.registers()
        frame = next(iter(self.frames()))
        if not frame.compiled:
            return (0, 0, 0, None)
        interpreter = not frame.name.startswith("scm_")
        return (
            frame.register(fp_name),
            frame.pc,
            frame.register(ip_name) if interpreter else 0,
            None if interpreter else frame.source,
        )

    def backtrace(self, verbose):
        fp, address, ip, source = self.state()
        return self.string(
            self.call(
                "capy_debug_backtrace",
                "const char *(*)(unsigned long, unsigned long long, unsigned long, const char *, int)",
                "%#x, %#x, %#x, %s, %d"
                % (fp, address, ip, c_string(source) if source else "0", verbose),
            )
        )

    def variable(self, name, number):
        fp, address, ip, _ = self.state()
        return self.string(
            self.call(
                "capy_debug_variable",
                "const char *(*)(unsigned long, unsigned long long, unsigned long, unsigned long, const char *)",
                "%#x, %#x, %#x, %d, %s" % (fp, address, ip, number, c_string(name)),
            )
        )

    def value(self, bits):
        return self.string(
            self.call(
                "capy_debug_value",
                "const char *(*)(unsigned long long)",
                "%#x" % bits,
            )
        )

    def eval(self, expression):
        refused = self.string(
            self.call(
                "capy_debug_eval",
                "const char *(*)(const char *)",
                c_string(expression),
            )
        )
        if refused:
            return refused
        if not self.continue_to("capy_debug_eval_done"):
            return (
                "the program stopped before a safepoint; `capy result` shows the "
                "result once it has passed one\n"
            )
        return self.result()

    def result(self):
        return self.string(self.call("capy_debug_reply", "const char *(*)(void)", ""))

    def run(self, line):
        words = line.split(None, 1)
        command = words[0] if words else "help"
        rest = words[1].strip() if len(words) > 1 else ""
        if command == "bt":
            return self.backtrace(1 if rest == "-v" else 0)
        if command == "locals":
            wanted = int(rest or 0)
            lines, number = [], -1
            for text in self.backtrace(1).splitlines():
                if text.startswith("#"):
                    number += 1
                if number == wanted:
                    lines.append(text)
            return "\n".join(lines) + "\n" if lines else "no such frame\n"
        if command == "print" and rest:
            args = shlex.split(rest) if rest.startswith("-f") else rest.split()
            frame = None
            if len(args) > 2 and args[0] == "-f":
                frame, args = int(args[1]), args[2:]
            what = " ".join(args)
            if what.startswith("$") or re.fullmatch(r"0x[0-9a-fA-F]+", what):
                return self.value(self.evaluate_word(what))
            if frame is not None:
                return self.variable(what, frame)
            frames = self.backtrace(0).count("\n#") + 1
            answer = ""
            for number in range(frames):
                answer = self.variable(what, number)
                if not answer.startswith(("no variable", "the variables")):
                    return answer
            return (
                "no frame here has a variable %s (variables need code compiled "
                "with -g)\n" % what
            )
        if command == "eval" and rest:
            return self.eval(rest)
        if command == "result":
            return self.result()
        if command == "break" and rest:
            place = re.fullmatch(r"(.+):(\d+)", rest)
            if place:
                return self.native_break(None, place.group(1), int(place.group(2)))
            return self.native_break("scm_" + rest, None, None)
        if command == "disasm":
            return self.disassemble()
        return HELP


class Frame:
    def __init__(self, name, pc, compiled, source, register):
        self.name, self.pc, self.compiled = name, pc, compiled
        self.source, self.register = source, register


try:
    import lldb
except ImportError:
    lldb = None

if lldb is not None:

    class Lldb(Scheme):
        def __init__(self, debugger):
            self.debugger = debugger
            self.target = debugger.GetSelectedTarget()
            process = self.target.GetProcess()
            if not process or process.GetState() != lldb.eStateStopped:
                self.thread = None
            else:
                self.thread = process.GetSelectedThread()

        def stopped(self):
            if self.thread is None:
                raise Failure("the program is not stopped")
            return self.thread

        def registers(self):
            arch = self.target.GetTriple().split("-")[0]
            return REGISTERS[arch]

        def frames(self):
            for index, frame in enumerate(self.stopped()):
                module = frame.GetModule().GetFileSpec().GetFilename() or ""
                entry = frame.GetLineEntry()
                source = None
                if entry.IsValid() and entry.GetLine():
                    # Scheme counts columns from zero.
                    path = str(entry.GetFileSpec()).removeprefix(os.getcwd() + os.sep)
                    source = "%s:%d:%d" % (
                        path,
                        entry.GetLine(),
                        max(entry.GetColumn() - 1, 0),
                    )
                yield Frame(
                    frame.GetFunctionName() or "",
                    frame.GetPC(),
                    module.startswith("JIT("),
                    source,
                    lambda name, frame=frame: frame.FindRegister(name).GetValueAsUnsigned(),
                )

        def address_of(self, symbol):
            for context in self.target.FindSymbols(symbol):
                address = context.GetSymbol().GetStartAddress().GetLoadAddress(self.target)
                if address != lldb.LLDB_INVALID_ADDRESS:
                    return address
            raise Failure("the program has no %s" % symbol)

        def expression(self, text):
            options = lldb.SBExpressionOptions()
            options.SetLanguage(lldb.eLanguageTypeC99)
            options.SetUnwindOnError(True)
            options.SetIgnoreBreakpoints(True)
            options.SetTimeoutInMicroSeconds(10_000_000)
            value = self.stopped().GetFrameAtIndex(0).EvaluateExpression(text, options)
            if not value.GetError().Success():
                raise Failure(str(value.GetError()))
            return value.GetValueAsUnsigned()

        def call(self, symbol, signature, arguments):
            return self.expression(
                "((%s)%#x)(%s)" % (signature, self.address_of(symbol), arguments)
            )

        def evaluate_word(self, text):
            return self.expression("(unsigned long long)(%s)" % text)

        def string(self, address):
            error = lldb.SBError()
            text = self.target.GetProcess().ReadCStringFromMemory(address, 1 << 20, error)
            if not error.Success():
                raise Failure(str(error))
            return text

        def continue_to(self, symbol):
            suspended = [
                other for other in self.target.breakpoint_iter() if other.IsEnabled()
            ]
            for other in suspended:
                other.SetEnabled(False)
            point = self.target.BreakpointCreateByAddress(self.address_of(symbol))
            was_async = self.debugger.GetAsync()
            self.debugger.SetAsync(False)
            try:
                process = self.target.GetProcess()
                process.Continue()
                for thread in process:
                    if (
                        thread.GetStopReason() == lldb.eStopReasonBreakpoint
                        and thread.GetStopReasonDataAtIndex(0) == point.GetID()
                    ):
                        process.SetSelectedThread(thread)
                        self.thread = thread
                        return True
                return False
            finally:
                self.debugger.SetAsync(was_async)
                self.target.BreakpointDelete(point.GetID())
                for other in suspended:
                    other.SetEnabled(True)

        def native_break(self, name, file, line):
            if name:
                point = self.target.BreakpointCreateByRegex("^%s$" % re.escape(name))
            else:
                point = self.target.BreakpointCreateByLocation(file, line)
            return "breakpoint %d, %d locations so far\n" % (
                point.GetID(),
                point.GetNumLocations(),
            )

        def disassemble(self):
            for index, frame in enumerate(self.stopped()):
                module = frame.GetModule().GetFileSpec().GetFilename() or ""
                if module.startswith("JIT("):
                    self.thread.SetSelectedFrame(index)
                    result = lldb.SBCommandReturnObject()
                    self.debugger.GetCommandInterpreter().HandleCommand(
                        "disassemble --frame --mixed", result
                    )
                    return result.GetOutput() or result.GetError()
            return "no compiled frame here\n"

    def capy_command(debugger, command, result, internal_dict):
        try:
            result.AppendMessage(Lldb(debugger).run(command).rstrip("\n"))
        except (Failure, ValueError, KeyError) as error:
            result.SetError(str(error))

    def __lldb_init_module(debugger, internal_dict):
        debugger.HandleCommand("settings set plugin.jit-loader.gdb.enable on")
        debugger.HandleCommand("settings append target.env-vars CAPY_JIT_GDB=1")
        debugger.HandleCommand(
            "command script add --overwrite -f %s.capy_command capy" % __name__
        )

else:
    import gdb

    class Gdb(Scheme):
        def registers(self):
            return REGISTERS[gdb.selected_inferior().architecture().name().split(":")[-1].replace("-", "_")]

        def native_frames(self):
            if gdb.selected_thread() is None:
                raise Failure("the program is not stopped")
            frame = gdb.newest_frame()
            while frame is not None:
                yield frame
                frame = frame.older()

        def frames(self):
            for frame in self.native_frames():
                sal = frame.find_sal()
                source = None
                if sal.symtab is not None and sal.line:
                    source = "%s:%d" % (sal.symtab.filename, sal.line)
                name = frame.name() or ""
                yield Frame(
                    name,
                    frame.pc(),
                    name.startswith(("scm_", "op_")),
                    source,
                    lambda register, frame=frame: int(frame.read_register(register))
                    & (1 << 64) - 1,
                )

        def address_of(self, symbol):
            return int(gdb.parse_and_eval("(unsigned long)&%s" % symbol))

        def call(self, symbol, signature, arguments):
            return int(
                gdb.parse_and_eval(
                    "((%s)%#x)(%s)" % (signature, self.address_of(symbol), arguments)
                )
            )

        def evaluate_word(self, text):
            return int(gdb.parse_and_eval("(unsigned long long)(%s)" % text)) & (1 << 64) - 1

        def string(self, address):
            pointer = gdb.Value(address).cast(gdb.lookup_type("char").pointer())
            return pointer.string("utf-8", "replace")

        def continue_to(self, symbol):
            suspended = [other for other in gdb.breakpoints() or () if other.enabled]
            for other in suspended:
                other.enabled = False
            point = gdb.Breakpoint("*%#x" % self.address_of(symbol), internal=True)
            point.silent = True
            try:
                hits = point.hit_count
                gdb.execute("continue", to_string=True)
                return point.hit_count > hits
            finally:
                point.delete()
                for other in suspended:
                    other.enabled = True

        def native_break(self, name, file, line):
            spec = "'%s'" % name if name else "%s:%d" % (file, line)
            return gdb.execute("break %s" % spec, to_string=True)

        def disassemble(self):
            for frame in self.native_frames():
                if (frame.name() or "").startswith(("scm_", "op_")):
                    frame.select()
                    return gdb.execute("disassemble /s", to_string=True)
            return "no compiled frame here\n"

    class CapyCommand(gdb.Command):
        """Scheme commands: see `capy help`."""

        def __init__(self):
            super().__init__("capy", gdb.COMMAND_USER)

        def invoke(self, argument, from_tty):
            try:
                gdb.write(Gdb().run(argument))
            except (Failure, ValueError, KeyError) as error:
                raise gdb.GdbError(str(error))

    gdb.execute("set breakpoint pending on")
    gdb.execute("set environment CAPY_JIT_GDB=1")
    CapyCommand()
