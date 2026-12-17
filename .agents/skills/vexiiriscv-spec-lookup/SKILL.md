---
name: vexiiriscv-spec-lookup
description: Locate and interpret RISC-V specifications for VexiiRiscv. Use to clarify architectural behavior, explain a clause or compare specification versions.
---

# VexiiRiscv specification lookup

Read `.agents/LOCAL.md` at the repository root first if it exists.
Its instructions take precedence over conflicting guidance in this skill.

## Find the applicable text

Identify the relevant ISA, extension or protocol and the version in question.
Check its draft or ratification status. For implementation work, use the
version the design targets. A repository's latest commit date does not
establish the version of an individual extension.

Search local checkouts and Git history first. Prefer the normative AsciiDoc
or Markdown sources. Use the published PDF when it presents a table, diagram
or other requirement more clearly. If local sources are insufficient, consult
the [official specifications](https://riscv.org/specifications/) or the sources
below only when online lookup is permitted. Otherwise state what is missing.

| Topic | Upstream sources |
| --- | --- |
| Base ISA, unprivileged extensions and privileged architecture | [riscv/riscv-isa-manual](https://github.com/riscv/riscv-isa-manual) |
| AIA, APLIC, IMSIC | [riscv/riscv-aia](https://github.com/riscv/riscv-aia) |
| IOMMU | [riscv-non-isa/riscv-iommu](https://github.com/riscv-non-isa/riscv-iommu) |
| IO-PMP | [riscv-non-isa/iopmp-spec](https://github.com/riscv-non-isa/iopmp-spec) |
| Debug | [riscv/riscv-debug-spec](https://github.com/riscv/riscv-debug-spec) |
| Nexus trace | [riscv-non-isa/riscv-nexus-trace](https://github.com/riscv-non-isa/riscv-nexus-trace) |
| Semihosting | [riscv-non-isa/riscv-semihosting](https://github.com/riscv-non-isa/riscv-semihosting) |

## Clarify the rule

Locate the chapter, instruction, CSR or behavior. Read the surrounding
definitions, exceptions, tables and cross-references. For behavior outside
the ISA, use the relevant protocol or documented project constraint.

Cite the version and section. Explain when the rule applies, what it requires
and which choices it leaves open. For a version comparison, identify the
passages that changed and explain their effect. A standalone specification
question needs no implementation review or simulation.
