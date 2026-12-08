# VPK180 Core RTL

Run the FPGA generator from the XiangShan checkout.

```sh
python3 scripts/fpga-core.py build/vpk180-rtl
```

The generator uses `FpgaBackendV2NoL3NoRVVConfig` with the R25 FPGA options.
It applies the validated L1D distributed RAM, AXI user queue block RAM and
TileLink FIFO source decode adaptations to each new generation. The output
directory is published after all three patches apply. To reapply the same
transformations to an existing split generation, pass `--raw-rtl <directory>`.

## Post-opt non-clock fanout

Run Vivado in a fresh output directory with the optimized VPK180 checkpoint
and its high-fanout report. Generate the report with the same checkpoint using
the following Tcl command.

    report_high_fanout_nets -fanout_greater_than 4000 -load_types -max_nets 10000 -file whole-fanout.rpt

Use the absolute paths to the checkpoint, report, and script.

    vivado -mode batch -source /path/to/XiangShan/scripts/fpga-rtl/vivado-fanout.tcl -tclargs /path/to/whole-opt.dcp /path/to/whole-fanout.rpt

Vivado preserves the IP and macro connections it needs to keep, partitions the
remaining loads through LUT1 buffers, and checks the original nets and new
branches. It writes the resulting checkpoint and the fanout and timing reports
into the output directory. Clock nets are excluded from the 4,000-load limit.
