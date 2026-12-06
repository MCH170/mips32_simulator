# mips32_simulator

A MIPS32 cycle-accurate CPU simulator in C++ with three implementations:

- **Single-cycle** — `mips_sim_sc.cpp`
- **Multicycle** — `mips_sim_mc.cpp`
- **Pipelined** — `mips_sim_ppl.cpp` (with hazard detection and forwarding)

## How to run

1. Compile one of the simulators:

   ```sh
   g++ mips_sim_ppl.cpp -o mips_sim
   ```

2. Run it and enter:
   - the **command file name** (see `commands.txt` for a sample)
   - the **cycles to print** in ascending order (`-1` to skip, `0` for all)

3. Results are written to `output.txt`. A cleaned-up copy of the program is generated as `instr.txt`.

## Input format

- The command file is preprocessed into `instr.txt`: tabs, spaces, comments (`#`), empty lines, and labels are removed (labels are resolved to instruction indices).
- Execution starts at `main:` and stops at the mandatory end instruction `sll $0, $0, 0`.

## Supported instructions

- R-type: `add addu and nor or slt sltu sub subu`
- I-type: `addi addiu andi ori slti sltiu sll srl`
- Load/store: `lw sw` (`lui` in multicycle only)
- Branches: `beq bne`
- Jumps: `j jal jr` (see limitations below)

## Limitations

- Single-cycle does not implement: `jr`, `jal`, `lui`
- Pipelined does not implement: `j`, `jr`, `jal`, `lui`
