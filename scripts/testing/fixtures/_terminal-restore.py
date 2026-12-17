"""A terminal UI session ended by a key, TERM, INT or a runtime error, fullscreen and inline,
leaves the terminal as it found it: the session's restore sequence after its last frame, and the
pty's mode back. Usage: _terminal-restore.py <cli> <verb>... (the expression is appended)."""
import fcntl, os, pty, select, signal, subprocess, sys, termios, time

ESC = "\x1b"
RESTORE = {
    "Fullscreen": ESC + "[?2026l" + ESC + "[0m" + ESC + "[r" + ESC + "[?25h" + ESC + "[?1006l"
    + ESC + "[?1003l" + ESC + "[?1000l" + ESC + "[?2004l" + ESC + "[?1049l" + ESC + "[?25h",
    "Inline": ESC + "[?2026l" + ESC + "[0m" + ESC + "[r" + ESC + "[?25h",
}


def expression(mode, ending):
    last = "Builtin.unwrap(Stdlib.Option.Option.None)" if ending == "error" else "0"
    return "\n".join([
        f'let v = Stdlib.Cli.Tui.View {{ rows = [ "probe" ], cursor = Stdlib.Cli.Tui.Cursor.Hidden, mode = Stdlib.Cli.Tui.ViewMode.{mode} }}',
        "let _ = Stdlib.Cli.Tui.TerminalSession.start(v)",
        "let (k, _) = Stdlib.Cli.Stdin.readKey(Stdlib.Cli.Stdin.Input.nothing())",
        last])


def run(command, mode, ending):
    master, slave = pty.openpty()
    original = termios.tcgetattr(slave)
    process = subprocess.Popen(command + [expression(mode, ending)], stdin=slave, stdout=slave,
                               stderr=slave, start_new_session=True,
                               preexec_fn=lambda: fcntl.ioctl(0, termios.TIOCSCTTY, 0))
    out = b""

    def drain(seconds):
        nonlocal out
        end = time.monotonic() + seconds
        while time.monotonic() < end:
            if select.select([master], [], [], 0.05)[0]:
                try:
                    out += os.read(master, 65536)
                except OSError:
                    return

    try:
        # up once the frame is drawn and the terminal is raw
        deadline = time.monotonic() + 120
        while b"probe" not in out or termios.tcgetattr(slave)[3] & termios.ICANON:
            drain(0.1)
            if process.poll() is not None or time.monotonic() > deadline:
                break
        drain(0.3)
        if ending == "TERM":
            process.send_signal(signal.SIGTERM)
        elif ending == "INT":
            process.send_signal(signal.SIGINT)
        else:
            os.write(master, b"\x03")
        process.wait(timeout=120)
        drain(0.5)
        restored = termios.tcgetattr(slave) == original
    finally:
        if process.poll() is None:
            process.kill()
            process.wait()
        os.close(master)
        os.close(slave)
    text = out.decode(errors="replace")
    after = text[text.find("probe"):] if "probe" in text else text
    if restored and RESTORE[mode] in after:
        return None
    shown = after[-200:].replace(ESC, "\\e").replace("\r", "\\r").replace("\n", "\\n")
    return f"{mode} ended by {ending}: exit {process.returncode}, mode restored: {restored}, last output: {shown}"


failures = [f for mode in RESTORE for ending in ["Ctrl+C", "TERM", "INT", "error"]
            if (f := run(sys.argv[1:], mode, ending))]
for failure in failures:
    print("FAIL:", failure, file=sys.stderr)
print(f"terminal-restore: {8 - len(failures)} of 8 endings left the terminal as they found it.")
sys.exit(1 if failures else 0)
