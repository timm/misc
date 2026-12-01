paper: eurosys2022-vmsh
title: VMSH: Hypervisor-agnostic Guest Overlays for VMs
venue: EuroSys 2022
system: VMSH
name: system VMSH — side-loads a guest overlay (tools, shell, block device) into a running VM without hypervisor cooperation
name: term overlay — the guest environment VMSH attaches to a VM from the outside, served through its own virtio block device (vmsh-blk)
name: baseline Qemu — QEMU's built-in virtio block device (qemu-blk) serving the same guest
name: baseline Docker — the unmodified top-40 Docker Hub images
name: benchmark phoronix — the Phoronix Test Suite run from the overlay's block device
name: benchmark fio — fio block-device benchmark, direct I/O, sequential, 256 KiB and 4 KiB blocks
name: benchmark xfstests — the xfstests file-system regression suite, quick group, on XFS
name: benchmark console — echo round trip through the VMSH console (compared to SSH)
name: benchmark docker — shrinking the top-40 Docker Hub images to the files they open, traced with sysdig under runq
name: config blk — the vmsh-blk block device (the overlay's device, attached to the guest)
name: config ioregionfd — device attachment through the ioregionfd kernel interface
name: config wrapsyscall — device attachment by wrapping the hypervisor's syscalls (the fallback mode)
paper-file: appendix-paper-examples/3492321.3519589.pdf
artifact-dir: appendix-paper-examples/artifacts/eurosys2022-vmsh/repo
appendix: in-paper §A, pp. 695-696; claims C1-C3, experiments E1-E10; single entry point tests/reproduce.py (steps named in its experiments dict, l209-220), results as TSV under tests/measurements/, plots by tests/graphs.py
note: static inspection 2026-09-16; no expected values are encoded anywhere in the artifact — the appendix says to compare the produced graphs with the paper's

improve(generality)
  improve(generality(vm, tooling))
    hypervisors(vm, tooling, VMSH) = 4 @ C1 E2 §6.2 table1 p686 -- QEMU, kvmtool, Firecracker (seccomp disabled), crosvm; Cloud Hypervisor unsupported (MSI-X interrupts)
      artifact: script tests/reproduce.py (step generality_hypervisors)
      artifact: test tests/test_hypervisor.py (test_firecracker, test_crosvm, test_kvmtool, test_qemu_and_change_password; Cloud Hypervisor is not tested)
    kernels(vm, tooling, VMSH) = 6 @ C1 E3 §6.2 table1 p686 -- LTS guests v4.4, v4.9, v4.14, v4.19, v5.4, v5.10 under QEMU; porting from the 5.12 development kernel took one person-week
      artifact: script tests/reproduce.py (step generality_kernels)
      ! artifact: test tests/test_attach.py = 5 kernels (4.4, 4.19, 5.10, 5.15, 5.16 — not Table 1's LTS set)

bound(overhead)
  bound(overhead(vm, tooling))
    bound(overhead(vm, tooling, attached))
      slowdown(vm, tooling, attached, phoronix, VMSH[blk]) = 1.5× vs Qemu @ C2 E4 §6.3 fig5 p687 -- mean over the Phoronix Test Suite, ±0.6, 4 vCPUs; worst case fio 2 MB direct at 3.7×
        artifact: script tests/measure_phoronix.py (≈5 h; writes phoronix-stats.tsv; plotted by tests/graphs.py; no comparison to 1.5×)
    bound(overhead(vm, tooling, unattached))
      slowdown(vm, tooling, unattached, fio, VMSH[ioregionfd]) = 1× vs Qemu @ C2 E5 §6.3 fig6 p688 -- "no slowdown" for the VM and devices not connected to VMSH; holds in ioregionfd mode
        ! slowdown(vm, tooling, unattached, fio, op=read, VMSH[wrapsyscall]) = 1.5× vs Qemu @ fig6 p688 l68-69 -- throughput at 256 KiB blocks
        ! slowdown(vm, tooling, unattached, fio, iops, VMSH[wrapsyscall]) = 6× vs Qemu @ fig6 p688 l69 -- at 4 KiB blocks
        artifact: script tests/measure_block.py (step block; dedicated NVMe via fresh_fs_ssd; writes fio-latest.tsv)
    latency(vm, tooling, console, VMSH) ≈ 0.9 ms @ E6 fig7 p689 l64-68 -- echo round trip; "very similar" to SSH and an order of magnitude below human perception; no appendix claim
      artifact: script tests/measure_console.py (step console; the figure title in reproduce.py still uses the system's former name)

preserve(correctness)
  preserve(correctness(vm, tooling))
    regressions(vm, tooling, xfstests, VMSH[blk]) = 0 vs Qemu @ C3 E1 §6.1 p686 l40-48 -- quick group, 619 tests on XFS; the same 3 quota-reporting failures for vmsh-blk and qemu-blk
      artifact: script tests/xfstests.py (step robustness; no expected count stated)
    use-cases(vm, tooling, VMSH) = 3 @ C3 E8 E9 E10 §6.5 p690 -- serverless debug shell (vHive on Firecracker), VM rescue system, package security scanner
      ! artifact: script tests/reproduce.py l209-220 = 2 use-cases (usecase1 is `pass` and commented out of the experiments dict; E8 is interactive and delegated to the project page)
      artifact: test tests/test_hypervisor.py::test_qemu_and_change_password (E9, VM rescue system)
      artifact: test tests/test_alpine.py (E10, package security scanner on Alpine)

reduce(footprint)
  reduce(footprint(vm, image))
    size(vm, image, docker, VMSH) = -60% vs Docker @ C3 E7 §6.4 fig8 p689 l49-54 -- mean over the top-40 Docker Hub images; per image -97% to -50%, yet three static Go images shrink by <10% (not reconciled in the paper)
      artifact: script tests/reproduce.py (step docker_hub; needs Docker Hub at run time)
      artifact: ext https://github.com/Mic92/runq (cloned unpinned at run time; shrink_containers.py and export_tsv.py write docker-images.tsv; the 60% mean is computed in tests/graphs.py, not compared)
      artifact: data tests/docker-images.json (the image list)
