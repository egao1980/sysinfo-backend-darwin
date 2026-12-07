# sysinfo-backend-darwin

macOS backend for [sysinfo-protocol](https://github.com/egao1980/sysinfo-protocol):
CPU, memory, disks, network and processes through sysctl, Mach host statistics
and libproc. Uses libSystem only, so there is nothing native to install.

```lisp
(asdf:load-system "sysinfo-backend-darwin")   ; on macOS sets *sysinfo-backend*
(sysinfo-protocol:virtual-memory)
(sysinfo-protocol:process-info nil)
```

- Loads on every OS; supports nothing off macOS.
- `cpu-frequency` signals `unsupported-metric` on Apple silicon.
- Process status follows psutil: `p_stat` is SRUN for nearly everything, so flags decide (session leader → `:sleeping`, system / exiting → `:idle`).
- Tests run the protocol suite and compare with psutil on the same Mac (`uv run --with psutil`; skipped without uv).

Alpha quality. MIT.
