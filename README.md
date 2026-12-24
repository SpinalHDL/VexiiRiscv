# VexiiRiscv

VexiiRiscv (Vex2Risc5) is the successor of VexRiscv. Work in progress, here are its currently implemented features :

- RV32/64 I[M][A][F][D][C][S][U][B]
- Up to 5.24 coremark/MHz 2.50 dhystone/MHz
- In-order execution
- early [late-alu]
- single/dual issue (can be asymmetric)
- BTB, GShare, RAS branch prediction
- cacheless fetch/load/store
- Optional I$, D$
- Optional SV32/SV39 MMU
- Can run linux / buildroot / Debian
- Pipeline visualisation in simulation via Konata
- Lock step simulation via RVLS and Spike
- AXI4, Wishbone, Tilelink memory busses (RVA is not available in some configs, see the RTD doc SoC main page)
- [Bit-manipulation extensions](https://docs.riscv.org/reference/isa/extensions/bitmanip/_attachments/bitmanip.pdf) [Zba][Zbb][Zbc][Zbs]
- [Cryptography scalar & entropy source instructions](https://docs.riscv.org/reference/isa/extensions/crypto-scalar/_attachments/riscv-crypto-spec-scalar.pdf)
  [Zbkb][Zbkc][Zbkx][Zbs][Zknd][Zkne][Zknh][Zksed][Zksh]
- [Hypervisor extension](https://docs.riscv.org/reference/isa/priv/hypervisor.html) [H]
- [Advanced Interrupt Architecture specification](https://docs.riscv.org/reference/aia/_attachments/riscv-interrupts.pdf) (AIA with APLIC and IMSIC controllers)
- ... and many other things

Here is a demonstration of a quad core VexiiRiscv running debian on FPGA : https://youtu.be/dR_jqS13D2c?t=112

Overall the goal is to have a design which can stretch (through configuration) from Cortex M0 up to a Cortex A53 and potentially beyond.

Here is the online documentation : 

- https://spinalhdl.github.io/VexiiRiscv-RTD/master/VexiiRiscv/Introduction/#
- https://spinalhdl.github.io/VexiiRiscv-RTD/master/VexiiRiscv/HowToUse/index.html

Here is the VexiiRiscv's scala doc (auto-generated from the source code) :

- https://spinalhdl.github.io/VexiiRiscv/doc/vexiiriscv/index.html

A roadmap is available here : 

- https://github.com/SpinalHDL/VexiiRiscv/issues/1

## Various features status

- Bit manipulation extensions and cryptography scalar & entropy source instructions
passed the [RISC-V Architectural Certification Tests](https://github.com/riscv/riscv-arch-test), but may need further improvement
- The H extension is experimental, and was tested by running linux on the core,
  executing QEMU with the [KVM-unit-tests](https://www.linux-kvm.org/page/KVM-unit-tests)
- The AIA is experimental

## TL;DR Getting started

The quickest way for getting started is to pull the Docker image with all the dependencies installed.

Please refer to the self contained tutorial for a comprehensive step by step instruction manual with
screenshots: https://spinalhdl.github.io/VexiiRiscv-RTD/master/VexiiRiscv/Tutorial/index.html

After running the generation you'll find a file named "VexiiRiscv.v" in the root
of the repository folder, which you can drag into your Quartus or whatever.

We decided to not start covering FPGA boards because there's just too many, so it's up to you
to define your pin configuration for your specific FPGA board.

If you want to know what else you can do with sbt, please refer to the complete documentation.

## Contributing

Read the [contribution policy](doc/contributing/ai-policy.md) and check
[known limitations](doc/contributing/known-limitations.md).

- [Fuzzer report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=fuzzer-report.yml) for findings from deliberate searches with AI or automated tools. See the [report guide](doc/contributing/ai-scan-report.md).
- [Bug report](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=bug-report.yml) for failures during normal use, builds or routine regression tests.
- [Feature request](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=feature-request.yml) for new capabilities, such as ISA extensions or peripheral integration.
- [Discussion](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=discussion.yml) for ideas, design tradeoffs and project direction.
- [Questions](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=questions.yml) for help using VexiiRiscv. Beginners are welcome.
- [Others](https://github.com/SpinalHDL/VexiiRiscv/issues/new?template=other.yml) for topics that do not fit these categories.

## Rebuild the Docker container

In case you wanna rebuild leviathan's Docker container you can run:

    docker build . -f docker/Dockerfile -t vexiiriscv --progress=plain
