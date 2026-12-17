#!/bin/bash
#===> Uncomment correct LOCAL_RANK definition
#===> and device selector for your system:
# => SLURM:
# LOCAL_RANK=${SLURM_LOCALID}
# => PBS / Torque:
# LOCAL_RANK=${PBS_VNODENUM}
# => OpenMPI:
LOCAL_RANK=${OMPI_COMM_WORLD_LOCAL_RANK}
# => MPICH / Intel MPI / Hydra:
# LOCAL_RANK=${PMI_LOCAL_RANK}
# => Intel OneAPI MPI >=25:
# LOCAL_RANK=${MPI_LOCALRANKID}
#===> Make local MPI rank see the GPU to use:
# => NVIDIA:
export CUDA_VISIBLE_DEVICES=${LOCAL_RANK}
# => AMD ROCm:
#export ROCR_VISIBLE_DEVICES=${LOCAL_RANK}
# => AMD HIP:
#export HIP_VISIBLE_DEVICES=${LOCAL_RANK}
# => LLVM:
#export OMP_DEFAULT_DEVICE=${LOCAL_RANK}
# => Intel: Either use oneAPI / SYCL ...
#export ONEAPI_DEVICE_SELECTOR=level_zero:${LOCAL_RANK}
# => ... or Level Zero:
#export ZE_AFFINITY_MASK=${LOCAL_RANK}
#export I_MPI_OFFLOAD_PIN=0 (Intel)
#===> Launch:
exec "$@"
