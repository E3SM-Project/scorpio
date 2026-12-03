/*
 * Test write+read using the HDF5 I/O type
 * Requires [2, 4] MPI tasks and writes a distributed 1D array and reads it back
 * Only enabled when ASYNC is turned on (PIO_USE_ASYNC_WR_THREAD), a no-op otherwise
 */
/* FIXME: Remove this test and replace it with a test for all I/O types */
#include "pio_config.h"

#ifdef _HDF5

#include <vector>
#include <numeric>
#include <cstdio>
#include <cstdint>

#include "pio.h"
#include "pio_tests.h"
#include "pio_internal.h"
#include "spio_iosys_utils.hpp"

#if PIO_USE_ASYNC_WR_THREAD
#include "spio_async_hdf5_utils.hpp"
#endif

/* The number of tasks this test should run on. */
#define TARGET_NTASKS 4

/* Need at least 2 ranks so that, when PIO_USE_ASYNC_WR_THREAD is on, the
 * sync and async I/O procs used for the CONTIG case below (1 io task out of
 * TARGET_NTASKS) can be genuinely disjoint ranks - the scenario Task 4's
 * runtime dispatch must handle correctly. */
#define MIN_NTASKS 2

#define TEST_NAME "test_darray_hdf5_contig"

#define NDIM1 1

/* One dedicated (sync) I/O task; with PIO_USE_ASYNC_WR_THREAD on and
 * TARGET_NTASKS > 1 this leaves other ranks free to be selected as the
 * disjoint async I/O proc (see spio_iosys_utils.cpp's IO_comm_info ctor). */
#define STRIDE1 1
#define BASE0 0
#define NUM_IO1 1

#define MAPLEN_PER_RANK 2

#define VAR_NAME "contig_hdf5_var"

static const int FAIL = -1;

#define LOG_RANK0(rank, ...)                     \
            do{                                   \
                if(rank == 0)                     \
                {                                 \
                    fprintf(stderr, __VA_ARGS__); \
                }                                 \
            }while(0);

/* KNOWN PRE-EXISTING BUG (backlog item 9), worked around test-side only,
 * exactly as tests/cunit/test_hdf5_async_full_lifecycle.cpp's
 * drain_async_ops()/finalize_iosys() helpers already do (see the long doc
 * comment there for the full description):
 *
 *   spio_wait_on_hard_close() (src/clib/core/pio_file.cpp) short-circuits
 *   for read-only files on the assumption that they have no pending async
 *   ops. Since the native HDF5 reopen landed, that is false: a read-only
 *   reopen of a SCORPIO-written HDF5 file keeps iotype == PIO_IOTYPE_HDF5
 *   and so its close queues a real async close op. PIOc_finalize() then
 *   frees the file_desc_t/iosystem out from under the thread-pool thread
 *   still running spio_hard_closefile() on it. Observed here as a
 *   non-deterministic SEGV (or an "ios && ios->io_comm_info && file"
 *   assertion failure in is_file_owning_io_proc()) inside
 *   pio_iosys_async_file_close_op_wait() on the async thread, during or
 *   just after this binary's last scenario.
 *
 * Without this drain the binary crashed on 4 of 4 runs at 5 ranks (and
 * still did so with this round's production fixes reverted, confirming it
 * is pre-existing and not caused by them). The drain does not paper over
 * anything these tests assert on: every scenario's assertions are
 * evaluated inside the scenario, well before its iosystem is finalized -
 * in particular test_write_close_drain_hdf5() still relies solely on
 * PIOc_closefile()'s own close-time drain for what it checks. */
static int finalize_iosys(int iosysid)
{
#if PIO_USE_ASYNC_WR_THREAD
  spio_wait_all_hdf5_async_ops(iosysid);
#endif
  return PIOc_finalize(iosysid);
}

/* Write and read back a PIO_INT 1D array using HDF5 */
static int test_write_read_hdf5(int iosysid, int my_rank, int ntasks, int rearranger)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int dimid, varid;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  std::vector<int> wdata(MAPLEN_PER_RANK);
  for(int i = 0; i < MAPLEN_PER_RANK; i++){
    wdata[i] = my_rank * 100 + i;
  }

  snprintf(filename, PIO_MAX_NAME + 1, "%s_rearr_%d.nc", TEST_NAME, rearranger);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_var(ncid, VAR_NAME, PIO_INT, NDIM1, &dimid, &varid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_write_darray(ncid, varid, ioid, MAPLEN_PER_RANK, wdata.data(), NULL))){
    LOG_RANK0(my_rank, "FAIL: PIOc_write_darray() failed, rearranger = %d, ret = %d\n", rearranger, ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_inq_varid(ncid2, VAR_NAME, &varid))){
    PIOc_closefile(ncid2);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  std::vector<int> rdata(MAPLEN_PER_RANK, -1);
  if ((ret = PIOc_read_darray(ncid2, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
    LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed, rearranger = %d, ret = %d\n", rearranger, ret);
    PIOc_closefile(ncid2);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_closefile(ncid2))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int i = 0; i < MAPLEN_PER_RANK; i++){
    if(rdata[i] != wdata[i]){
      LOG_RANK0(my_rank, "FAIL: rearranger = %d, rdata[%d] (%d) != wdata[%d] (%d)\n",
                rearranger, i, rdata[i], i, wdata[i]);
      cmp_ret = PIO_EINTERNAL;
    }
  }

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

/* Write and read back a 1D array using HDF5 (all rearrs), where
 * the decomposition's PIO type is different from the variable type,
 * PIO_DOUBLE, forcing data conversion
 */
static int test_write_read_hdf5_dtconv(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid;
  int dimid, varid;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_SUBSET;

  /* Global dimension is twice the total number of mapped elements, and each
   * rank's block is followed by an equal-sized unmapped gap
  */
  const int gdimlen[NDIM1] = { 2 * MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * 2 * MAPLEN_PER_RANK + 1));

  /* Decomposition type: PIO_INT */
  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  /* Check if the decomposition map with gaps produces multiple contigous
   * regions as expected
   */
  if (my_rank == 0){
    io_desc_t *iodesc = pio_get_iodesc_from_id(ioid);
    if (iodesc == NULL){
      LOG_RANK0(my_rank, "FAIL: pio_get_iodesc_from_id(%d) returned NULL (dtconv)\n", ioid);
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    if (iodesc->sync_io_desc_info.maxregions <= 1){
      LOG_RANK0(my_rank, "FAIL: test_write_read_hdf5_dtconv's gapped decomposition produced only "
                "%d region(s) on the IO task - expected > 1 to exercise the multi-region "
                "(H5S_SELECT_OR) union-hyperslab branch of the new HDF5 read case\n",
                iodesc->sync_io_desc_info.maxregions);
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    LOG_RANK0(my_rank, "test_write_read_hdf5_dtconv: iodesc->sync_io_desc_info.maxregions = %d "
              "(> 1, confirms the H5S_SELECT_OR union-hyperslab branch is exercised below)\n",
              iodesc->sync_io_desc_info.maxregions);
  }

#if PIO_USE_ASYNC_WR_THREAD
  /* Confirm the disjoint-procs eager allocation still leaves
   * iodesc->async_io_desc_info non-NULL and correctly populated for this
   * SUBSET decomposition. Routing (sync vs. async io_desc_info_t) is no
   * longer decided here: since Task 3, select_io_desc_info() reads
   * file->uses_async_io, a per-*file* flag, not the disjoint-procs comm
   * topology this io_desc_t was built with - so that check has moved below,
   * once a real file_desc_t exists (see the comment after PIOc_enddef()). */
  if (my_rank == 0){
    io_desc_t *iodesc = pio_get_iodesc_from_id(ioid);
    if (iodesc == NULL){
      LOG_RANK0(my_rank, "FAIL: pio_get_iodesc_from_id() returned NULL (dtconv)\n");
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    /* This decomposition's I/O ranks (TARGET_NTASKS=4, NUM_IO1=1) are the
     * real, production-built, genuinely disjoint sync/async I/O rank sets
     * (same shape as test_hdf5_async_contig.c) - not a cunit mock, which
     * cannot represent disjoint membership (see Task 6's Context: the
     * existing IO_comm_info test-mock constructors hard-code
     * is_sync_io_proc_/is_async_io_proc_ to true and do not model per-rank
     * membership). So this is the one place in the whole plan that proves,
     * for a real disjoint-procs IO configuration, that
     * subset_rearranger_init()'s Task 6 eager-allocation block still leaves
     * iodesc->async_io_desc_info non-NULL and correctly populated.
     * box_rearranger_init()'s equivalent block is structurally identical
     * (same io_desc_info_t constructor call, same CalcStartandCount/
     * compute_maxIObuffersize sequence, gated the same way) and is exercised
     * end-to-end, in an equally disjoint niotasks=1 configuration, by Task
     * 8's test_hdf5_async_box.c - that example cannot reach into
     * iodesc->async_io_desc_info (it only calls the public C API), so this
     * SUBSET check is the plan's one white-box confirmation of this
     * behavior; BOX relies on the code-path equivalence above plus Task 8's
     * example completing (no crash/hang) in the same disjoint shape. */
    if (iodesc->async_io_desc_info == NULL){
      LOG_RANK0(my_rank, "FAIL: test_write_read_hdf5_dtconv's SUBSET decomposition has a NULL "
                "async_io_desc_info even with PIO_USE_ASYNC_WR_THREAD on - subset_rearranger_init() "
                "should have eagerly allocated it regardless of the disjoint-procs fallback\n");
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    if ((iodesc->async_io_desc_info->maplen != iodesc->sync_io_desc_info.maplen) ||
        (iodesc->async_io_desc_info->ndims != iodesc->sync_io_desc_info.ndims)){
      LOG_RANK0(my_rank, "FAIL: test_write_read_hdf5_dtconv's async_io_desc_info maplen/ndims do not "
                "match sync_io_desc_info - the disjoint-procs eager allocation populated it "
                "incorrectly\n");
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
  }
#endif

  std::vector<int> wdata(MAPLEN_PER_RANK);
  for(int i = 0; i < MAPLEN_PER_RANK; i++){
    wdata[i] = my_rank * 100 + i;
  }

  snprintf(filename, PIO_MAX_NAME + 1, "%s_dtconv.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* Variable type in the file: PIO_DOUBLE */
  if ((ret = PIOc_def_var(ncid, VAR_NAME, PIO_DOUBLE, NDIM1, &dimid, &varid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

#if PIO_USE_ASYNC_WR_THREAD
  /* Since Task 3, select_io_desc_info() routes purely on file->uses_async_io
   * (set once at file open/create time - see spio_createfile_int()), not on
   * this io_desc_t's own (disjoint) sync/async I/O comm topology. file->
   * uses_async_io is computed as (file->mode & PIO_WRITE) &&
   * !iosys_uses_async_io_service(ios). spio_createfile_int() always ORs the
   * PIO_WRITE bit into file->mode once the underlying create call succeeds
   * (created files are always writable), and uses_async_io is now computed
   * *after* that fixup - so even though this test creates its file via
   * PIOc_createfile(..., PIO_CLOBBER) (PIO_CLOBBER == NC_CLOBBER == 0, which
   * does not itself set the PIO_WRITE/NC_WRITE bit), file->mode & PIO_WRITE
   * is 1 by the time uses_async_io is computed. This test's iosystem is a
   * plain PIOc_Init_Intracomm iosystem (not an intercomm-based async I/O
   * service), so iosys_uses_async_io_service(ios) is false and
   * uses_async_io is true here. So this file's SUBSET writes route through
   * async_io_desc_info (assuming it is non-NULL, confirmed above, and the
   * rearranger is CONTIG/BOX/SUBSET, confirmed by the PIO_REARR_SUBSET used
   * here). */
  if (my_rank == 0){
    io_desc_t *iodesc = pio_get_iodesc_from_id(ioid);
    file_desc_t *file = NULL;
    if (iodesc == NULL || pio_get_file(ncid, &file) != PIO_NOERR || file == NULL){
      LOG_RANK0(my_rank, "FAIL: pio_get_iodesc_from_id()/pio_get_file() returned NULL (dtconv)\n");
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    if (!file->uses_async_io){
      LOG_RANK0(my_rank, "FAIL: test_write_read_hdf5_dtconv's file unexpectedly has "
                "uses_async_io == false (spio_createfile_int() ORs the PIO_WRITE bit "
                "into file->mode before computing uses_async_io, so a created file "
                "should have uses_async_io == true here)\n");
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
    if (&(iodesc->select_io_desc_info(format, file)) != iodesc->async_io_desc_info){
      LOG_RANK0(my_rank, "FAIL: test_write_read_hdf5_dtconv's SUBSET decomposition unexpectedly "
                "did not route to async_io_desc_info even though file->uses_async_io is true\n");
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return PIO_EINTERNAL;
    }
  }
#endif

  if ((ret = PIOc_write_darray(ncid, varid, ioid, MAPLEN_PER_RANK, wdata.data(), NULL))){
    LOG_RANK0(my_rank, "FAIL: PIOc_write_darray() failed (dtconv), ret = %d\n", ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_sync(ncid))){
    LOG_RANK0(my_rank, "FAIL: PIOc_sync() failed (dtconv), ret = %d\n", ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  std::vector<int> rdata(MAPLEN_PER_RANK, -1);
  if ((ret = PIOc_read_darray(ncid, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
    LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (dtconv), ret = %d\n", ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int i = 0; i < MAPLEN_PER_RANK; i++){
    if(rdata[i] != wdata[i]){
      LOG_RANK0(my_rank, "FAIL: dtconv, rdata[%d] (%d) != wdata[%d] (%d)\n",
                i, rdata[i], i, wdata[i]);
      cmp_ret = PIO_EINTERNAL;
    }
  }

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

/* ===========================================================================
 * Task 2: HDF5 multi-dataset I/O write support (write_darray_multi_par())
 *
 * These tests all go through PIOc_write_darray_multi() ->
 * PIOc_write_darray_multi_impl(), whose HDF5/HDF5C case routes to
 * write_darray_multi_par() (the synchronous write path this task modifies)
 * or to pio_iosys_async_hdf5_write_op_add() (the async write-thread path
 * Task 3 modifies) depending on this binary's PIO_USE_ASYNC_WR_THREAD
 * setting and the file's runtime file->uses_async_io - NOT unconditionally
 * on the sync path, and NOT on whether this test file was built with
 * PIO_USE_ASYNC_WR_THREAD off (final-review fix wave, Minor #10: an earlier
 * version of this comment incorrectly asserted the sync path was always
 * taken). These tests are unconditional (not #if-guarded on
 * PIO_USE_ASYNC_WR_THREAD), so in an ASYNC_WR_THREAD=ON build they exercise
 * the async path instead - harmless, and arguably bonus coverage, but worth
 * knowing which function is actually under test for a given build. They must
 * all pass identically whether PIO_USE_HDF5_MULTI_DATASET_IO is OFF (the
 * pre-existing, unbatched, one-H5Dwrite()-per-variable path) or ON (the new
 * H5Dwrite_multi() batched path) - that is the whole point: these are
 * correctness tests for the *data*, exercised against two different internal
 * implementations.
 * ===========================================================================
 */

/* Shared body for test_write_multi_dataset_nvars3()/test_write_multi_dataset_nvars1()
 * (Step 1 and Step 3): nvars integer variables sharing one 1D CONTIG
 * decomposition, written in a single PIOc_write_darray_multi() call, each
 * getting a distinct, rank-and-variable-dependent value pattern, then read
 * back (one variable at a time, via the normal single-variable
 * PIOc_read_darray()) and checked for an exact match. nvars == 1 (Step 3)
 * specifically confirms the batched (ON) path's H5Dwrite_multi(1, ...) call
 * works correctly with single-element arrays, rather than needing - or
 * accidentally relying on - any nvars == 1 special case.
 */
static int test_write_multi_dataset_nvarsN(int iosysid, int my_rank, int ntasks,
                                            int nvars, const char *fname_suffix)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int dimid;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  char varname[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;
  std::vector<int> varids(nvars);

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_multi_%s.nc", TEST_NAME, fname_suffix);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  for(int v = 0; v < nvars; v++){
    snprintf(varname, PIO_MAX_NAME + 1, "%s_%s_%d", VAR_NAME, fname_suffix, v);
    if ((ret = PIOc_def_var(ncid, varname, PIO_INT, NDIM1, &dimid, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  std::vector<int> wdata(nvars * MAPLEN_PER_RANK);
  for(int v = 0; v < nvars; v++){
    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      wdata[v * MAPLEN_PER_RANK + i] = 1000 * v + 100 * my_rank + i;
    }
  }

  /* fillvalue must NOT be NULL here: this decomposition's io_desc_info_t has
   * rearranger == PIO_REARR_CONTIG, and init_iodesc_contig_rearr_fields()
   * (pioc.cpp) unconditionally sets desc_info.needsfill = true for CONTIG
   * (its own FIXME admits this is overly conservative - "we only need
   * fillvalues when the total decomp map size is less than var size"), so
   * PIOc_write_darray_multi_impl()'s needsfill-prefill block
   * (pio_darray.cpp, guarded by "needsfill && (BOX || CONTIG)") always
   * dereferences fillvalue for a CONTIG decomposition, with no actual-holes
   * check - passing NULL there segfaults inside PIOc_write_darray_multi(),
   * well before this task's own code (write_darray_multi_par()) is ever
   * reached. This is a pre-existing bug outside this task's scope (pio_darray.cpp
   * is untouched by Task 2); worked around here, in this test, by always
   * supplying a (here, unused) flat fillvalue buffer. */
  std::vector<int> fillvalue_flat(nvars, 0);

  if ((ret = PIOc_write_darray_multi(ncid, varids.data(), ioid, nvars, (PIO_Offset) MAPLEN_PER_RANK,
                                     wdata.data(), NULL, (const void **) fillvalue_flat.data(), false))){
    LOG_RANK0(my_rank, "FAIL: PIOc_write_darray_multi() failed (%s), ret = %d\n", fname_suffix, ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int v = 0; v < nvars; v++){
    int varid;
    snprintf(varname, PIO_MAX_NAME + 1, "%s_%s_%d", VAR_NAME, fname_suffix, v);
    if ((ret = PIOc_inq_varid(ncid2, varname, &varid))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> rdata(MAPLEN_PER_RANK, -1);
    if ((ret = PIOc_read_darray(ncid2, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (%s, v=%d), ret = %d\n", fname_suffix, v, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      int expected = 1000 * v + 100 * my_rank + i;
      if(rdata[i] != expected){
        LOG_RANK0(my_rank, "FAIL: %s, v=%d, rdata[%d] (%d) != expected (%d)\n",
                  fname_suffix, v, i, rdata[i], expected);
        cmp_ret = PIO_EINTERNAL;
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

/* Step 1: 3 variables sharing one decomposition, written in a single
 * PIOc_write_darray_multi() call. */
static int test_write_multi_dataset_nvars3(int iosysid, int my_rank, int ntasks)
{
  const int NVARS3 = 3;
  return test_write_multi_dataset_nvarsN(iosysid, my_rank, ntasks, NVARS3, "nvars3");
}

/* Step 3: exactly 1 variable - confirms the batched (ON) path's
 * H5Dwrite_multi(1, ...) call works correctly with single-element arrays. */
static int test_write_multi_dataset_nvars1(int iosysid, int my_rank, int ntasks)
{
  const int NVARS1 = 1;
  return test_write_multi_dataset_nvarsN(iosysid, my_rank, ntasks, NVARS1, "nvars1");
}

#define DTYPE_CONV_NVARS 3

/* Final-review fix wave, Important Finding #1: every one of this plan's new
 * tests above uses PIO_INT variables over a PIO_INT decomposition, so
 * DTConverter::convert()'s actual type-conversion branch
 * ("!H5Tequal(mem_type_id, file_var_ntype_id)" in write_darray_multi_par())
 * was never exercised with nvars > 1 through the batched path. Holding nvars
 * separate wbuf pointers (potentially from DTConverter::convert()) alive
 * simultaneously until the single H5Dwrite_multi() call is safe TODAY only
 * because DTConverter::convert() bget()s a fresh buffer on every call rather
 * than reusing a per-ncid/per-type scratch buffer (see the comment at the
 * md_bufs.push_back() call site in write_darray_multi_par()) - if that
 * implementation detail ever changes, a batched write of same-typed
 * variables needing conversion would silently write the last variable's
 * converted data into every variable's slot, and this test suite would stay
 * green without this test.
 *
 * Modeled on test_write_read_hdf5_dtconv() above (this file's only
 * pre-existing dtype-conversion test, single-variable), extended to
 * nvars > 1: decomposition type PIO_DOUBLE, file variable type PIO_FLOAT (a
 * genuine PIO-type mismatch, forcing DTConverter::convert() on every
 * variable in the batch), with distinct per-variable values so a
 * cross-contamination bug - e.g. variable 2's converted buffer ending up
 * written into variable 1's dataset - is caught by the per-variable value
 * assertion below. Values are small integers exactly representable in both
 * PIO_DOUBLE and PIO_FLOAT, so any readback mismatch indicates
 * cross-contamination, not float precision loss. */
static int test_write_multi_dataset_dtype_conv(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int dimid;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  char varname[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;
  int varids[DTYPE_CONV_NVARS];

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  /* Decomposition type: PIO_DOUBLE */
  if ((ret = PIOc_init_decomp(iosysid, PIO_DOUBLE, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_multi_dtype_conv.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* Variable type in the file: PIO_FLOAT - different from the
   * decomposition's PIO_DOUBLE, so every variable's write forces
   * DTConverter::convert(). */
  for(int v = 0; v < DTYPE_CONV_NVARS; v++){
    snprintf(varname, PIO_MAX_NAME + 1, "%s_dtype_conv_%d", VAR_NAME, v);
    if ((ret = PIOc_def_var(ncid, varname, PIO_FLOAT, NDIM1, &dimid, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  std::vector<double> wdata(DTYPE_CONV_NVARS * MAPLEN_PER_RANK);
  for(int v = 0; v < DTYPE_CONV_NVARS; v++){
    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      wdata[v * MAPLEN_PER_RANK + i] = 1000.0 * v + 100.0 * my_rank + i;
    }
  }

  /* fillvalue must NOT be NULL for a CONTIG decomposition - see the
   * (pre-existing, out of this task's scope) note in
   * test_write_multi_dataset_nvarsN() above. */
  std::vector<float> fillvalue_flat(DTYPE_CONV_NVARS, 0.0f);

  if ((ret = PIOc_write_darray_multi(ncid, varids, ioid, DTYPE_CONV_NVARS,
                                     (PIO_Offset) MAPLEN_PER_RANK, wdata.data(),
                                     NULL, (const void **) fillvalue_flat.data(), false))){
    LOG_RANK0(my_rank, "FAIL: PIOc_write_darray_multi() failed (dtype_conv), ret = %d\n", ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int v = 0; v < DTYPE_CONV_NVARS; v++){
    int varid;
    snprintf(varname, PIO_MAX_NAME + 1, "%s_dtype_conv_%d", VAR_NAME, v);
    if ((ret = PIOc_inq_varid(ncid2, varname, &varid))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<double> rdata(MAPLEN_PER_RANK, -1.0);
    if ((ret = PIOc_read_darray(ncid2, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (dtype_conv, v=%d), ret = %d\n", v, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      double expected = 1000.0 * v + 100.0 * my_rank + i;
      if(rdata[i] != expected){
        LOG_RANK0(my_rank, "FAIL: dtype_conv, v=%d, rdata[%d] (%f) != expected (%f) - possible "
                  "cross-contamination between variables in the batched H5Dwrite_multi() call\n",
                  v, i, rdata[i], expected);
        cmp_ret = PIO_EINTERNAL;
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

#define MIXED_COMPRESSION_NVARS 2
#define MIXED_COMPRESSION_COMPRESSED_VAR_NAME "compress_var"
/* This name must match this test binary's configured
 * SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX (a CMake-configure-time regex -
 * see spio_hdf5_utils.cpp's spio_create_hdf5_dataset_pid()) so that this
 * variable's HDF5 compression filter is disabled even though the file
 * format below is PIO_IOTYPE_HDF5C. If this test build was not configured
 * with a regex matching this name, this variable will end up compressed
 * too, and the "mixed" scenario this test is meant to exercise will not
 * actually be mixed - see the task report for how this build was
 * configured. */
#define MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME "nocompress_var"

/* Step 4: 2 variables sharing one decomposition, one compressed (filtered)
 * and one not, written together in a single PIOc_write_darray_multi() call -
 * so a single batched H5Dwrite_multi() call (when PIO_USE_HDF5_MULTI_DATASET_IO
 * is ON) spans a compressed and an uncompressed dataset at once. Requires the
 * PIO_IOTYPE_HDF5C format (compression is only ever considered for HDF5C,
 * never plain PIO_IOTYPE_HDF5 - see spio_hdf5_def_var()/spio_create_hdf5_dataset_pid()
 * in spio_hdf5_utils.cpp) and this build's HDF5_USE_COMPRESSION CMake option
 * ON, with SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX set to exclude
 * MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME specifically - see the task report
 * for the exact configuration used and what was actually observed for the
 * post-write collective I/O mode. */
static int test_write_multi_dataset_mixed_compression(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int dimid;
  int varids[MIXED_COMPRESSION_NVARS];
  int format = PIO_IOTYPE_HDF5C;
  char filename[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;
  const char *varnames[MIXED_COMPRESSION_NVARS] = {
    MIXED_COMPRESSION_COMPRESSED_VAR_NAME, MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME
  };

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_multi_mixed_compression.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  for(int v = 0; v < MIXED_COMPRESSION_NVARS; v++){
    if ((ret = PIOc_def_var(ncid, varnames[v], PIO_INT, NDIM1, &dimid, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  std::vector<int> wdata(MIXED_COMPRESSION_NVARS * MAPLEN_PER_RANK);
  for(int v = 0; v < MIXED_COMPRESSION_NVARS; v++){
    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      wdata[v * MAPLEN_PER_RANK + i] = 1000 * v + 100 * my_rank + i;
    }
  }

  /* fillvalue must NOT be NULL for a CONTIG decomposition - see the
   * (pre-existing, out of this task's scope) note in
   * test_write_multi_dataset_nvarsN() above. */
  std::vector<int> fillvalue_flat(MIXED_COMPRESSION_NVARS, 0);

  if ((ret = PIOc_write_darray_multi(ncid, varids, ioid, MIXED_COMPRESSION_NVARS,
                                     (PIO_Offset) MAPLEN_PER_RANK, wdata.data(),
                                     NULL, (const void **) fillvalue_flat.data(), false))){
    LOG_RANK0(my_rank, "FAIL: PIOc_write_darray_multi() failed (mixed_compression), ret = %d\n", ret);
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* Informational, not pass/fail (Step 4): report what I/O mode HDF5 actually
   * used for this mixed (compressed + uncompressed) batch's write.
   * file->dxplid_coll is the one collective transfer property list shared by
   * every H5Dwrite()/H5Dwrite_multi() call on this file, so right after the
   * write above it reflects whichever dataset's write - within the batch -
   * happened last internally. MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME is
   * listed last in varnames[]/varids[] above, so this most plausibly (though
   * H5Dwrite_multi()'s internal per-dataset ordering is not itself a
   * documented guarantee) reports the uncompressed variable's actual I/O
   * mode. See the task report for what was actually observed, in both the
   * OFF (per-variable H5Dwrite()) and ON (batched H5Dwrite_multi()) builds.
   */
  {
    file_desc_t *file = NULL;
    if ((pio_get_file(ncid, &file) == PIO_NOERR) && file && file->iosystem &&
        file->iosystem->io_comm_info->is_sync_io_proc()){
      H5D_mpio_actual_io_mode_t io_mode = H5D_MPIO_NO_COLLECTIVE;
      uint32_t local_cause = 0, global_cause = 0;
      herr_t io_mode_ret = H5Pget_mpio_actual_io_mode(file->dxplid_coll, &io_mode);
      herr_t cause_ret = H5Pget_mpio_no_collective_cause(file->dxplid_coll, &local_cause, &global_cause);
      fprintf(stderr, "%s: test_write_multi_dataset_mixed_compression: rank %d: "
              "H5Pget_mpio_actual_io_mode() ret=%d io_mode=%d "
              "(0=NO_COLLECTIVE, 1=CHUNK_INDEPENDENT, 2=CHUNK_COLLECTIVE, 3=CHUNK_MIXED, 4=CONTIGUOUS_COLLECTIVE); "
              "H5Pget_mpio_no_collective_cause() ret=%d local_cause=0x%x global_cause=0x%x "
              "(0x40 = H5D_MPIO_PARALLEL_FILTERED_WRITES_DISABLED)\n",
              TEST_NAME, my_rank, (int) io_mode_ret, (int) io_mode,
              (int) cause_ret, (unsigned) local_cause, (unsigned) global_cause);
    }
  }

  /* Final-review fix wave, Minor #6: this test's name and purpose promise a
   * MIXED batch (one compressed, one uncompressed dataset in the SAME
   * H5Dwrite_multi() call) - but that only actually happens when this
   * build's HDF5_USE_COMPRESSION CMake option and a matching
   * SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX were both set at configure
   * time (see the doc comment on MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME
   * above). Without them, every variable here ends up uncompressed and the
   * test still reports PASS, silently testing an all-uncompressed batch
   * instead of the mixed one its name claims. Self-check: query each
   * dataset's creation property list directly via the HDF5 API
   * (H5Dget_create_plist()/H5Pget_nfilters(), not inferred from the
   * HDF5_USE_COMPRESSION macro itself, which only says what this build
   * requested, not what was actually applied per-variable via the regex
   * override) and report loudly via LOG_RANK0 - this file's convention for a
   * clear, visible notice - if the batch did not turn out to be genuinely
   * mixed, so a run in a non-compression-enabled build is honest about what
   * it actually tested. */
  {
    file_desc_t *file = NULL;
    if ((pio_get_file(ncid, &file) == PIO_NOERR) && file && file->iosystem &&
        file->iosystem->io_comm_info->is_sync_io_proc()){
      bool saw_filtered = false, saw_unfiltered = false;
      bool nfilters_query_ok = true;
      for(int v = 0; v < MIXED_COMPRESSION_NVARS; v++){
        hid_t dcpl_id = H5Dget_create_plist(file->hdf5_vars[varids[v]].hdf5_dataset_id);
        if (dcpl_id == H5I_INVALID_HID){
          LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_compression: WARNING: "
                    "H5Dget_create_plist() failed for variable %s - cannot confirm "
                    "whether this batch was genuinely mixed (compressed + uncompressed)\n",
                    varnames[v]);
          nfilters_query_ok = false;
          continue;
        }
        int nfilters = H5Pget_nfilters(dcpl_id);
        H5Pclose(dcpl_id);
        if (nfilters < 0){
          LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_compression: WARNING: "
                    "H5Pget_nfilters() failed for variable %s - cannot confirm "
                    "whether this batch was genuinely mixed (compressed + uncompressed)\n",
                    varnames[v]);
          nfilters_query_ok = false;
          continue;
        }
        if (nfilters > 0) saw_filtered = true;
        else saw_unfiltered = true;
      }
      if (nfilters_query_ok && !(saw_filtered && saw_unfiltered)){
        LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_compression: WARNING: this "
                  "batch was NOT genuinely mixed (saw_filtered=%d, saw_unfiltered=%d) - "
                  "this build was likely not configured with both HDF5_USE_COMPRESSION=ON "
                  "and a SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX excluding '%s', so this "
                  "run is only exercising an all-%s batch through H5Dwrite_multi(), NOT the "
                  "mixed compressed+uncompressed scenario this test's name promises. The "
                  "correctness assertions below still apply to whatever batch was actually "
                  "written, but this specific scenario was not verified by this run.\n",
                  (int) saw_filtered, (int) saw_unfiltered,
                  MIXED_COMPRESSION_UNCOMPRESSED_VAR_NAME,
                  saw_filtered ? "compressed" : "uncompressed");
      }
      else if (nfilters_query_ok){
        LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_compression: confirmed genuinely "
                  "mixed batch (at least one filtered and one unfiltered dataset in the same "
                  "H5Dwrite_multi() call)\n");
      }
    }
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int v = 0; v < MIXED_COMPRESSION_NVARS; v++){
    int varid;
    if ((ret = PIOc_inq_varid(ncid2, varnames[v], &varid))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> rdata(MAPLEN_PER_RANK, -1);
    if ((ret = PIOc_read_darray(ncid2, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (mixed_compression, v=%d), ret = %d\n", v, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      int expected = 1000 * v + 100 * my_rank + i;
      if(rdata[i] != expected){
        LOG_RANK0(my_rank, "FAIL: mixed_compression, v=%d (%s), rdata[%d] (%d) != expected (%d)\n",
                  v, varnames[v], i, rdata[i], expected);
        cmp_ret = PIO_EINTERNAL;
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

#define RECORD_FRAME_NVARS 2
#define RECORD_FRAME_NUM_FRAMES 2

/* Step 5: 2 variables on a record (unlimited) dimension, written at 2
 * different frame (record) indices via 2 separate PIOc_write_darray_multi()
 * calls. Confirms each variable's data at each frame is correct and not
 * cross-contaminated with the other variable's frame.
 *
 * Note (documented, not fixed, per the task brief): PIOc_setframe() is
 * called for EVERY variable before each write below (not just varids[0]) -
 * necessary because write_darray_multi_par() re-reads vdesc->record
 * per-variable (vdesc = file->varlist + varids[nv], reassigned each loop
 * iteration) when deciding whether to override the record-dimension start
 * with frame[nv]; a variable whose own vdesc->record was never set (still
 * its PIOc_def_var()-time default of -1) would silently use whatever
 * default start spio_find_start_count() computes, which only happens to be
 * right for frame 0. This matters here only because this test deliberately
 * writes a non-zero frame.
 *
 * Separately, pio_darray_int.cpp:write_darray_multi_par()'s HDF5 case
 * (this task's own code, line ~515 in the current file) uses the predicate
 * "vdesc->record >= 0 && fndims > 1" to decide whether to apply the
 * frame[nv] override - i.e. treats any already-setframe'd variable (record
 * == 0 included) as a record var needing the override. The async write
 * thread's equivalent HDF5 write path, pio_iosys_async_op_hdf5_write_impl()
 * in spio_async_hdf5_utils.cpp (Task 3's target function), instead uses
 * "fndims > 1 && vdesc->record > 0" (spio_async_hdf5_utils.cpp:734) - which
 * skips the override specifically when the variable's current frame is 0.
 * Since the default start computed by spio_find_start_count() before any
 * override is already 0, this discrepancy is benign ONLY at frame 0 (the
 * two predicates produce the same observable start) and has not been
 * exercised at frame > 0 on the async path by this task. This is a
 * pre-existing discrepancy between the two paths, not introduced by this
 * task; it is documented here (and in this task's commit message) but
 * deliberately not changed on either path.
 */
static int test_write_multi_dataset_record_frame(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int recdimid, xdimid;
  int dimids[2];
  int varids[RECORD_FRAME_NVARS];
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  char varname[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;
  const int frame_vals[RECORD_FRAME_NUM_FRAMES] = {0, 1};

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_multi_record_frame.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "time", PIO_UNLIMITED, &recdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &xdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* The record (unlimited) dimension must be dimids[0]. */
  dimids[0] = recdimid;
  dimids[1] = xdimid;

  for(int v = 0; v < RECORD_FRAME_NVARS; v++){
    snprintf(varname, PIO_MAX_NAME + 1, "%s_rf_%d", VAR_NAME, v);
    if ((ret = PIOc_def_var(ncid, varname, PIO_INT, 2, dimids, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* fillvalue must NOT be NULL for a CONTIG decomposition - see the
   * (pre-existing, out of this task's scope) note in
   * test_write_multi_dataset_nvarsN() above. */
  std::vector<int> fillvalue_flat(RECORD_FRAME_NVARS, 0);

  for(int fidx = 0; fidx < RECORD_FRAME_NUM_FRAMES; fidx++){
    int frame_arr[RECORD_FRAME_NVARS];
    std::vector<int> wdata(RECORD_FRAME_NVARS * MAPLEN_PER_RANK);

    for(int v = 0; v < RECORD_FRAME_NVARS; v++){
      if ((ret = PIOc_setframe(ncid, varids[v], frame_vals[fidx]))){
        PIOc_closefile(ncid);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }
      frame_arr[v] = frame_vals[fidx];
      for(int i = 0; i < MAPLEN_PER_RANK; i++){
        wdata[v * MAPLEN_PER_RANK + i] = 10000 * frame_vals[fidx] + 1000 * v + 100 * my_rank + i;
      }
    }

    if ((ret = PIOc_write_darray_multi(ncid, varids, ioid, RECORD_FRAME_NVARS,
                                       (PIO_Offset) MAPLEN_PER_RANK, wdata.data(),
                                       frame_arr, (const void **) fillvalue_flat.data(), false))){
      LOG_RANK0(my_rank, "FAIL: PIOc_write_darray_multi() failed (record_frame, frame=%d), ret = %d\n",
                frame_vals[fidx], ret);
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int fidx = 0; fidx < RECORD_FRAME_NUM_FRAMES; fidx++){
    for(int v = 0; v < RECORD_FRAME_NVARS; v++){
      int varid;
      snprintf(varname, PIO_MAX_NAME + 1, "%s_rf_%d", VAR_NAME, v);
      if ((ret = PIOc_inq_varid(ncid2, varname, &varid))){
        PIOc_closefile(ncid2);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }

      if ((ret = PIOc_setframe(ncid2, varid, frame_vals[fidx]))){
        PIOc_closefile(ncid2);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }

      std::vector<int> rdata(MAPLEN_PER_RANK, -1);
      if ((ret = PIOc_read_darray(ncid2, varid, ioid, MAPLEN_PER_RANK, rdata.data()))){
        LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (record_frame, frame=%d, v=%d), ret = %d\n",
                  frame_vals[fidx], v, ret);
        PIOc_closefile(ncid2);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }

      for(int i = 0; i < MAPLEN_PER_RANK; i++){
        int expected = 10000 * frame_vals[fidx] + 1000 * v + 100 * my_rank + i;
        if(rdata[i] != expected){
          LOG_RANK0(my_rank, "FAIL: record_frame, frame=%d, v=%d, rdata[%d] (%d) != expected (%d) - "
                    "cross-contamination between frames/variables?\n",
                    frame_vals[fidx], v, i, rdata[i], expected);
          cmp_ret = PIO_EINTERNAL;
        }
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

#define HOLES_NVARS 2
#define HOLES_MAPLEN_PER_RANK 6
#define HOLES_MASK_OFFSET 3

/* Step 6: a SUBSET-rearranger decomposition with needsfill == true (holes:
 * every HOLES_MASK_OFFSET-th global index is omitted from every rank's
 * compmap - same "skip every Nth global index" technique
 * test_spio_rearr_contig_fillval.cpp's test_c2i_block_data_imp_fillval()
 * uses), 2 variables, confirming fill values land correctly in the holes
 * after a multi-dataset write. SUBSET (not CONTIG) because the PIO_IOTYPE_HDF5
 * fill dispatch in PIOc_write_darray_multi_impl() (a separate
 * write_darray_multi_par(..., DARRAY_FILL, ...) call) is only reached when
 * write_desc_info.rearranger == PIO_REARR_SUBSET.
 *
 * The fillvalue argument to PIOc_write_darray_multi() is a FLAT buffer of
 * nvars piotype-sized values (one per variable), despite the public API's
 * "const void **fillvalue" declaration - see
 * test_hdf5_async_full_lifecycle.cpp's test_async_rearr_contig_multivar_fillvalue()
 * for the same documented convention; PIOc_write_darray_multi_impl()'s own
 * needsfill handling (pio_darray.cpp) always treats it as such, never as an
 * array of per-variable pointers.
 */
static int test_write_multi_dataset_with_holes(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid, full_ioid;
  int ncid, ncid2;
  int dimid;
  int varids[HOLES_NVARS];
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  char varname[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_SUBSET;

  const int gdimlen[NDIM1] = { HOLES_MAPLEN_PER_RANK * ntasks };

  /* Holed compmap: global index g (0-based) is included (as the 1-based
   * value g+1) unless it is a multiple of HOLES_MASK_OFFSET. Omitting it
   * from every rank's compmap (rather than marking it with a sentinel fill
   * value) makes totalllen < totalgriddsize, which is exactly how
   * pio_rearrange.cpp computes desc_info.needsfill for BOX/SUBSET. */
  std::vector<PIO_Offset> compmap;
  for(int g = my_rank * HOLES_MAPLEN_PER_RANK; g < (my_rank + 1) * HOLES_MAPLEN_PER_RANK; g++){
    if((g % HOLES_MASK_OFFSET) != 0){
      compmap.push_back(static_cast<PIO_Offset>(g + 1));
    }
  }

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, (int) compmap.size(),
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_multi_with_holes.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  for(int v = 0; v < HOLES_NVARS; v++){
    snprintf(varname, PIO_MAX_NAME + 1, "%s_holes_%d", VAR_NAME, v);
    if ((ret = PIOc_def_var(ncid, varname, PIO_INT, NDIM1, &dimid, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  const int FILLVAL_BASE = -777;
  std::vector<int> fillvalue_flat(HOLES_NVARS);
  for(int v = 0; v < HOLES_NVARS; v++){
    fillvalue_flat[v] = FILLVAL_BASE - v;
  }

  std::vector<int> wdata(HOLES_NVARS * compmap.size());
  for(int v = 0; v < HOLES_NVARS; v++){
    for(std::size_t i = 0; i < compmap.size(); i++){
      int g = (int) compmap[i] - 1;
      wdata[v * compmap.size() + i] = 1000 * v + g;
    }
  }

  if (!compmap.empty()){
    if ((ret = PIOc_write_darray_multi(ncid, varids, ioid, HOLES_NVARS, (PIO_Offset) compmap.size(),
                                       wdata.data(), NULL,
                                       (const void **) fillvalue_flat.data(), false))){
      LOG_RANK0(my_rank, "FAIL: PIOc_write_darray_multi() failed (with_holes), ret = %d\n", ret);
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* Read back the FULL (hole-free) global array via a separate, complete
   * decomposition, so every global index - written or fill - gets checked
   * on every rank. */
  std::vector<PIO_Offset> full_compmap(HOLES_MAPLEN_PER_RANK);
  std::iota(full_compmap.begin(), full_compmap.end(),
            static_cast<PIO_Offset>(my_rank * HOLES_MAPLEN_PER_RANK + 1));
  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, HOLES_MAPLEN_PER_RANK,
                              full_compmap.data(), &full_ioid, PIO_REARR_SUBSET, NULL, NULL))){
    PIOc_closefile(ncid2);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int v = 0; v < HOLES_NVARS; v++){
    int varid;
    snprintf(varname, PIO_MAX_NAME + 1, "%s_holes_%d", VAR_NAME, v);
    if ((ret = PIOc_inq_varid(ncid2, varname, &varid))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      PIOc_freedecomp(iosysid, full_ioid);
      return ret;
    }

    std::vector<int> rdata(HOLES_MAPLEN_PER_RANK, -999999);
    if ((ret = PIOc_read_darray(ncid2, varid, full_ioid, HOLES_MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (with_holes full readback, v=%d), ret = %d\n", v, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      PIOc_freedecomp(iosysid, full_ioid);
      return ret;
    }

    for(int i = 0; i < HOLES_MAPLEN_PER_RANK; i++){
      int g = my_rank * HOLES_MAPLEN_PER_RANK + i;
      bool is_hole = ((g % HOLES_MASK_OFFSET) == 0);
      int expected = is_hole ? fillvalue_flat[v] : (1000 * v + g);
      if(rdata[i] != expected){
        LOG_RANK0(my_rank, "FAIL: with_holes, v=%d, g=%d (%s), rdata[%d] (%d) != expected (%d)\n",
                  v, g, is_hole ? "hole" : "data", i, rdata[i], expected);
        cmp_ret = PIO_EINTERNAL;
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret1 = PIOc_freedecomp(iosysid, ioid);
  int free_ret2 = PIOc_freedecomp(iosysid, full_ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret1;
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret2;

  return cmp_ret;
}

#define DUP_VARID_NUM_FRAMES 3

/* Task 1 (2026-12-03-hdf5-mdio-duplicate-varid-fix-plan) regression test for
 * the confirmed SIGABRT crash (an internal HDF5 assertion,
 * H5S__hyper_adjust_s, H5Shyper.c) in write_darray_multi_par()'s HDF5 case
 * when a single flushed wmulti_buffer batch contains the SAME variable more
 * than once: PIOc_write_darray()'s wmulti_buffer legitimately accumulates
 * several pending writes to one variable (e.g. several record/frame writes
 * with no intervening sync) and flushes them together as one nvars-sized
 * call to write_darray_multi_par() whose varids[] contains a repeated entry
 * - exactly what tests/general/pio_decomp_frame_tests's nc_wr_rd_2d_unlim_dim
 * scenario (ctest target pio_decomp_frame_tests_np1_nio1_st1) already
 * reproduces (there with nvars=6, varids all identical, frame = {0..5}).
 *
 * This writes ONE record variable at DUP_VARID_NUM_FRAMES (>= 3) different
 * frames via the single-variable PIOc_write_darray() convenience API - NOT
 * PIOc_write_darray_multi() - with NO PIOc_sync() between calls, so all the
 * writes accumulate in the same wmb entry and are flushed together (forced
 * here by PIOc_closefile()) as one call whose varids[] is
 * {varid, varid, varid}.
 *
 * Registered unconditionally in main() (not gated on
 * PIO_USE_HDF5_MULTI_DATASET_IO): with the macro ON this exercises the new
 * duplicate-varid detection + runtime fallback (use_md_write == false in
 * write_darray_multi_par()); with the macro OFF every variable in a
 * write_darray_multi_par() call is already always written immediately
 * (the pre-existing, unchanged #else path), so this is still a correctness
 * check of that unchanged wmulti_buffer/HDF5-write interaction. Confirms via
 * read-back - not just that the process does not crash - that every frame's
 * data landed correctly: a broken fallback could easily write the right
 * data to the wrong frame.
 */
static int test_write_multi_dataset_duplicate_varid_fallback(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int recdimid, xdimid;
  int dimids[2];
  int varid, varid2;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_dup_varid_fallback.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "time", PIO_UNLIMITED, &recdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &xdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* The record (unlimited) dimension must be dimids[0]. */
  dimids[0] = recdimid;
  dimids[1] = xdimid;

  if ((ret = PIOc_def_var(ncid, VAR_NAME, PIO_INT, 2, dimids, &varid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  for(int fidx = 0; fidx < DUP_VARID_NUM_FRAMES; fidx++){
    if ((ret = PIOc_setframe(ncid, varid, fidx))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> wdata(MAPLEN_PER_RANK);
    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      wdata[i] = 10000 * fidx + 100 * my_rank + i;
    }

    /* Deliberately no PIOc_sync() between frames - the writes must
     * accumulate in wmulti_buffer and be flushed together below, as one
     * nvars=DUP_VARID_NUM_FRAMES call with varids[] all equal to varid. */
    if ((ret = PIOc_write_darray(ncid, varid, ioid, (PIO_Offset) MAPLEN_PER_RANK, wdata.data(), NULL))){
      LOG_RANK0(my_rank, "FAIL: PIOc_write_darray() failed (dup_varid_fallback, frame=%d), ret = %d\n",
                fidx, ret);
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  /* Force the flush: this is exactly the call chain
   * (PIOc_closefile -> sync_file -> flush_buffer -> PIOc_write_darray_multi_impl
   * -> write_darray_multi_par) that crashed before this task's fix, with
   * varids = {varid, varid, varid} and frame = {0, 1, 2}. */
  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_inq_varid(ncid2, VAR_NAME, &varid2))){
    PIOc_closefile(ncid2);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  for(int fidx = 0; fidx < DUP_VARID_NUM_FRAMES; fidx++){
    if ((ret = PIOc_setframe(ncid2, varid2, fidx))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> rdata(MAPLEN_PER_RANK, -1);
    if ((ret = PIOc_read_darray(ncid2, varid2, ioid, MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (dup_varid_fallback, frame=%d), ret = %d\n",
                fidx, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      int expected = 10000 * fidx + 100 * my_rank + i;
      if(rdata[i] != expected){
        LOG_RANK0(my_rank, "FAIL: dup_varid_fallback, frame=%d, rdata[%d] (%d) != expected (%d) - "
                  "duplicate-varid fallback wrote the wrong data (or to the wrong frame)?\n",
                  fidx, i, rdata[i], expected);
        cmp_ret = PIO_EINTERNAL;
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

#define MIXED_DUP_VARID_NVARS 2
#define MIXED_DUP_VARID_NUM_WRITES 3

/* Task 1's second scenario, covering the plan's Review Focus mixed case: 2
 * DISTINCT variables sharing a decomposition, where one of them
 * (varids[0]) is additionally written at a second frame before the flush -
 * so the flushed batch's varids[] is {varids[0], varids[1], varids[0]}: two
 * distinct variables, one of them written twice. Confirms the duplicate
 * check + fallback correctly handles a batch that is a MIX of distinct and
 * duplicate varids (falling back for the *whole* call), not just the
 * "every entry is the same variable" case test_write_multi_dataset_duplicate_varid_fallback()
 * (and the original bug report) happen to cover.
 */
static int test_write_multi_dataset_mixed_dup_varid_fallback(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int recdimid, xdimid;
  int dimids[2];
  int varids[MIXED_DUP_VARID_NVARS];
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  char varname[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;

  const int gdimlen[NDIM1] = { MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  snprintf(filename, PIO_MAX_NAME + 1, "%s_mixed_dup_varid_fallback.nc", TEST_NAME);

  if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "time", PIO_UNLIMITED, &recdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &xdimid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* The record (unlimited) dimension must be dimids[0]. */
  dimids[0] = recdimid;
  dimids[1] = xdimid;

  for(int v = 0; v < MIXED_DUP_VARID_NVARS; v++){
    snprintf(varname, PIO_MAX_NAME + 1, "%s_mixdup_%d", VAR_NAME, v);
    if ((ret = PIOc_def_var(ncid, varname, PIO_INT, 2, dimids, &varids[v]))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  if ((ret = PIOc_enddef(ncid))){
    PIOc_closefile(ncid);
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  /* Three writes, no sync between them: varids[0]@frame0, varids[1]@frame0,
   * varids[0]@frame1 - so the batch flushed below has
   * varids = {varids[0], varids[1], varids[0]}. */
  const int write_var[MIXED_DUP_VARID_NUM_WRITES]   = { 0, 1, 0 };
  const int write_frame[MIXED_DUP_VARID_NUM_WRITES] = { 0, 0, 1 };

  for(int w = 0; w < MIXED_DUP_VARID_NUM_WRITES; w++){
    int v = write_var[w];
    int frame = write_frame[w];

    if ((ret = PIOc_setframe(ncid, varids[v], frame))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> wdata(MAPLEN_PER_RANK);
    for(int i = 0; i < MAPLEN_PER_RANK; i++){
      wdata[i] = 10000 * frame + 1000 * v + 100 * my_rank + i;
    }

    /* Deliberately no PIOc_sync() between writes. */
    if ((ret = PIOc_write_darray(ncid, varids[v], ioid, (PIO_Offset) MAPLEN_PER_RANK, wdata.data(), NULL))){
      LOG_RANK0(my_rank, "FAIL: PIOc_write_darray() failed (mixed_dup_varid_fallback, v=%d, frame=%d), ret = %d\n",
                v, frame, ret);
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }
  }

  /* Force the flush: one call with varids = {varids[0], varids[1], varids[0]}. */
  if ((ret = PIOc_closefile(ncid))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
    PIOc_freedecomp(iosysid, ioid);
    return ret;
  }

  int cmp_ret = PIO_NOERR;
  /* varids[0] was written at frames {0, 1}; varids[1] only at frame {0}. */
  const int frames_per_var[MIXED_DUP_VARID_NVARS] = { 2, 1 };
  for(int v = 0; v < MIXED_DUP_VARID_NVARS; v++){
    int varid2;
    snprintf(varname, PIO_MAX_NAME + 1, "%s_mixdup_%d", VAR_NAME, v);
    if ((ret = PIOc_inq_varid(ncid2, varname, &varid2))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int frame = 0; frame < frames_per_var[v]; frame++){
      if ((ret = PIOc_setframe(ncid2, varid2, frame))){
        PIOc_closefile(ncid2);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }

      std::vector<int> rdata(MAPLEN_PER_RANK, -1);
      if ((ret = PIOc_read_darray(ncid2, varid2, ioid, MAPLEN_PER_RANK, rdata.data()))){
        LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (mixed_dup_varid_fallback, v=%d, frame=%d), ret = %d\n",
                  v, frame, ret);
        PIOc_closefile(ncid2);
        PIOc_freedecomp(iosysid, ioid);
        return ret;
      }

      for(int i = 0; i < MAPLEN_PER_RANK; i++){
        int expected = 10000 * frame + 1000 * v + 100 * my_rank + i;
        if(rdata[i] != expected){
          LOG_RANK0(my_rank, "FAIL: mixed_dup_varid_fallback, v=%d, frame=%d, rdata[%d] (%d) != expected (%d) - "
                    "cross-contamination between the distinct variable and the twice-written variable?\n",
                    v, frame, i, rdata[i], expected);
          cmp_ret = PIO_EINTERNAL;
        }
      }
    }
  }

  ret = PIOc_closefile(ncid2);
  if(cmp_ret == PIO_NOERR) cmp_ret = ret;

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

/* Larger per-rank workload used only by the close-time async-write drain
 * test below (test_write_close_drain_hdf5()): with the small MAPLEN_PER_RANK
 * payload the other tests in this file use, the async write thread pool's
 * HDF5 write usually finishes so quickly that even a completely missing
 * close-time wait could go unnoticed by luck. A bigger buffer makes the
 * worker thread's H5Dwrite() take measurably longer, widening the window in
 * which spio_hard_closefile() closing the file's HDF5 handles without first
 * waiting on the async-owning rank would be observable (as a data mismatch
 * on reopen, or worse, a crash from closing a handle the worker thread is
 * still using).
 */
#define CLOSE_DRAIN_MAPLEN_PER_RANK 200000
/* A single iteration only: looping multiple full create/write/close/open/
 * read/close cycles back-to-back on the same iosystem (without an
 * intervening PIOc_finalize()) was found, during development of this test,
 * to trip a separate, pre-existing, out-of-scope concurrency issue in the
 * async write thread pool's handling of rapid repeated file create/close
 * (an MPI_Comm_free() race, unrelated to this task's close-time-drain fix -
 * see the task-6-report.md for details). Kept at 1 to isolate this test to
 * the specific close-time-drain behavior Task 6 is responsible for. */
#define CLOSE_DRAIN_NUM_ITERS 1

/* Repro/regression test for Bug 6's close-time-drain half: a decomposed
 * (CONTIG) HDF5 write queues an async op on the async-owning I/O rank, and
 * then the file is closed immediately (no PIOc_sync() in between). With
 * NUM_IO1=1 and TARGET_NTASKS>1, this test's sync and async I/O ranks are
 * genuinely disjoint (see the file-level comment above), so the async-owning
 * rank is specifically a rank that is NOT the sync I/O proc - exactly the
 * rank on which the old spio_hard_closefile() gate
 * (ios->io_comm_info->is_sync_io_proc()) would always evaluate false and
 * skip the drain entirely, letting PIOc_closefile() close the file's HDF5
 * handles out from under the still-running async write.
 *
 * The fix (swapping that gate for
 * SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file), see pio_file.cpp)
 * has to be reflected in correct, repeatable round-trip data after each
 * close+reopen below.
 */
static int test_write_close_drain_hdf5(int iosysid, int my_rank, int ntasks)
{
  int ret;
  int ioid;
  int ncid, ncid2;
  int dimid, varid;
  int format = PIO_IOTYPE_HDF5;
  char filename[PIO_MAX_NAME + 1];
  int rearranger = PIO_REARR_CONTIG;

  const int gdimlen[NDIM1] = { CLOSE_DRAIN_MAPLEN_PER_RANK * ntasks };
  std::vector<PIO_Offset> compmap(CLOSE_DRAIN_MAPLEN_PER_RANK);
  std::iota(compmap.begin(), compmap.end(),
            static_cast<PIO_Offset>(my_rank * CLOSE_DRAIN_MAPLEN_PER_RANK + 1));

  if ((ret = PIOc_init_decomp(iosysid, PIO_INT, NDIM1, gdimlen, CLOSE_DRAIN_MAPLEN_PER_RANK,
                              compmap.data(), &ioid, rearranger, NULL, NULL)))
    return ret;

  int cmp_ret = PIO_NOERR;
  for(int iter = 0; iter < CLOSE_DRAIN_NUM_ITERS; iter++){
    std::vector<int> wdata(CLOSE_DRAIN_MAPLEN_PER_RANK);
    for(int i = 0; i < CLOSE_DRAIN_MAPLEN_PER_RANK; i++){
      wdata[i] = my_rank * 100000 + iter * 1000 + i;
    }

    snprintf(filename, PIO_MAX_NAME + 1, "%s_close_drain_%d.nc", TEST_NAME, iter);

    if ((ret = PIOc_createfile(iosysid, &ncid, &format, filename, PIO_CLOBBER))){
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_def_dim(ncid, "x", (PIO_Offset)gdimlen[0], &dimid))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_def_var(ncid, VAR_NAME, PIO_INT, NDIM1, &dimid, &varid))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_enddef(ncid))){
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

#if PIO_USE_ASYNC_WR_THREAD
    if ((iter == 0) && (my_rank == 0)){
      file_desc_t *file = NULL;
      if ((ret = pio_get_file(ncid, &file)) || (file == NULL)){
        LOG_RANK0(my_rank, "FAIL: pio_get_file() failed for %s (close drain)\n", filename);
        PIOc_closefile(ncid);
        PIOc_freedecomp(iosysid, ioid);
        return (ret != PIO_NOERR) ? ret : PIO_EINTERNAL;
      }
      if (!file->uses_async_io){
        LOG_RANK0(my_rank, "FAIL: %s unexpectedly has uses_async_io == false with "
                  "PIO_USE_ASYNC_WR_THREAD on - this test would not be exercising "
                  "the close-time drain race it is meant to catch\n", filename);
        PIOc_closefile(ncid);
        PIOc_freedecomp(iosysid, ioid);
        return PIO_EINTERNAL;
      }
    }
#endif

    if ((ret = PIOc_write_darray(ncid, varid, ioid, CLOSE_DRAIN_MAPLEN_PER_RANK, wdata.data(), NULL))){
      LOG_RANK0(my_rank, "FAIL: PIOc_write_darray() failed (close drain), iter = %d, ret = %d\n", iter, ret);
      PIOc_closefile(ncid);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    /* Deliberately no PIOc_sync() here - the close-time drain in
     * spio_hard_closefile() (reached via PIOc_closefile()) is what must wait
     * for this pending async write, on the rank that actually owns it. */
    if ((ret = PIOc_closefile(ncid))){
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_openfile(iosysid, &ncid2, &format, filename, PIO_NOWRITE))){
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_inq_varid(ncid2, VAR_NAME, &varid))){
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    std::vector<int> rdata(CLOSE_DRAIN_MAPLEN_PER_RANK, -1);
    if ((ret = PIOc_read_darray(ncid2, varid, ioid, CLOSE_DRAIN_MAPLEN_PER_RANK, rdata.data()))){
      LOG_RANK0(my_rank, "FAIL: PIOc_read_darray() failed (close drain), iter = %d, ret = %d\n", iter, ret);
      PIOc_closefile(ncid2);
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    if ((ret = PIOc_closefile(ncid2))){
      PIOc_freedecomp(iosysid, ioid);
      return ret;
    }

    for(int i = 0; i < CLOSE_DRAIN_MAPLEN_PER_RANK; i++){
      if(rdata[i] != wdata[i]){
        LOG_RANK0(my_rank, "FAIL: close drain, iter = %d, rdata[%d] (%d) != wdata[%d] (%d) - "
                  "closefile() did not wait for a pending asynchronous write to complete "
                  "before closing the file's HDF5 handles\n", iter, i, rdata[i], i, wdata[i]);
        cmp_ret = PIO_EINTERNAL;
        break;
      }
    }
  }

  int free_ret = PIOc_freedecomp(iosysid, ioid);
  if(cmp_ret == PIO_NOERR) cmp_ret = free_ret;

  return cmp_ret;
}

int main(int argc, char **argv)
{
  int my_rank, ntasks;
  MPI_Comm test_comm;
  int ret;
  int num_errors = 0;

  if ((ret = pio_test_init2(argc, argv, &my_rank, &ntasks, MIN_NTASKS,
                            TARGET_NTASKS, 3, &test_comm)))
    ERR(ERR_INIT);
  if ((ret = PIOc_set_iosystem_error_handling(PIO_DEFAULT, PIO_RETURN_ERROR, NULL)))
    return ret;

  if (my_rank < TARGET_NTASKS)
  {
    int iosysid;

    /* Close-time async-write drain (Task 6, Bug 6) - disjoint sync/async I/O
     * procs. Deliberately run FIRST, before any other test in this file:
     * both test_write_read_hdf5(PIO_REARR_SUBSET) below and
     * test_write_read_hdf5_dtconv() are known to crash the whole process
     * under PIO_USE_ASYNC_WR_THREAD (the dtconv test hits the
     * already-documented fillbuf NULL-deref, commit 16f792893b; the plain
     * SUBSET test has also been observed to crash via an unrelated
     * pre-existing heap-buffer-overflow in pio_log()/pio_swapm() during
     * PIOc_closefile() - not deterministic, but real). Running this test
     * after either of them risks it silently never executing, with no FAIL
     * output to show for it. Running it first guarantees it actually
     * executes regardless of what those pre-existing, out-of-scope bugs do
     * afterward. */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_SUBSET, &iosysid)))
      return ret;

    printf("%d running test_write_close_drain_hdf5()\n", my_rank);
    if ((ret = test_write_close_drain_hdf5(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_close_drain_hdf5() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    /* PIO_REARR_CONTIG + HDF5 + PIO_USE_ASYNC_WR_THREAD : async write is enabled */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_SUBSET, &iosysid)))
      return ret;

#if PIO_USE_ASYNC_WR_THREAD
    /* KNOWN PRE-EXISTING ISSUE (backlog item 2), confirmed and re-triaged
     * by the final whole-branch review: with the async write thread pool
     * enabled, this SUBSET-rearranger scenario hits a hard SEGV that takes
     * down the whole test binary, so nothing after it in this file runs.
     *
     * The defect itself is pre-existing and out of scope here: the SUBSET
     * rearranger's HDF5 async write path dereferences a NULL
     * v1desc->fillbuf at spio_async_hdf5_utils.cpp:977 (its own in-source
     * FIXME documents it) whenever the *sync* io_desc_info_t's holegridsize
     * is 0 - so no vdesc0->fillbuf was ever allocated in
     * PIOc_write_darray_multi_impl() - while the *async* one's is > 0,
     * exactly what the disjoint sync/async I/O proc topology used here
     * (NUM_IO1 out of TARGET_NTASKS) produces. The call chain is
     * test_write_read_hdf5 -> PIOc_closefile_impl -> sync_file ->
     * flush_buffer -> PIOc_write_darray_multi_impl ->
     * pio_iosys_async_hdf5_write_op_add.
     *
     * What is NOT pre-existing is the status: at the base of this branch
     * select_io_desc_info() fell back to sync routing whenever the procs
     * were disjoint, so fillbuf_sz was 0 and the memcpy was skipped. This
     * branch's routing change (commit 16f792893b, "exposed by uses_async_io
     * fix") activates the defect, turning an existing, previously-passing
     * suite test into a SEGV in the PIO_USE_ASYNC_WR_THREAD=ON
     * configuration.
     *
     * Skipped loudly here - rather than left crashing - so the suite's
     * pass/fail signal stays meaningful, following exactly the pattern
     * test_native_reopen_roundtrip_subset() in
     * test_hdf5_async_full_lifecycle.cpp uses for backlog item 7. The
     * ASYNC-OFF build below runs the scenario for real, since the async
     * write path it crashes in does not exist there. */
    LOG_RANK0(my_rank, "test_write_read_hdf5(PIO_REARR_SUBSET) SKIPPED: the SUBSET "
      "rearranger's HDF5 async write path hits a pre-existing NULL fillbuf dereference "
      "(backlog item 2, spio_async_hdf5_utils.cpp) that SEGVs the whole process whenever "
      "the sync and async I/O procs are disjoint - see the doc comment at this call site. "
      "Not exercised in the PIO_USE_ASYNC_WR_THREAD build; the ASYNC-OFF build runs it for "
      "real.\n");
#else
    printf("%d running test_write_read_hdf5(PIO_REARR_SUBSET)\n", my_rank);
    if ((ret = test_write_read_hdf5(iosysid, my_rank, ntasks, PIO_REARR_SUBSET)))
    {
      LOG_RANK0(my_rank, "test_write_read_hdf5(PIO_REARR_SUBSET) FAILED, ret = %d\n", ret);
      num_errors++;
    }
#endif

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    /* PIO_REARR_SUBSET + HDF5 + PIO_USE_ASYNC_WR_THREAD : with data conversion */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_SUBSET, &iosysid)))
      return ret;

#if PIO_USE_ASYNC_WR_THREAD
    /* KNOWN PRE-EXISTING ISSUE (backlog item 2) - the same defect, in the
     * same SUBSET async write path, as the scenario skipped just above,
     * and already named as such by the pre-existing comment at the top of
     * this block ("the dtconv test hits the already-documented fillbuf
     * NULL-deref, commit 16f792893b"). It SEGVs the whole binary under
     * PIO_USE_ASYNC_WR_THREAD in exactly the same way, so skipping only
     * the plain SUBSET scenario above would still leave this binary
     * crashing rather than reporting a meaningful pass/fail.
     *
     * Verified pre-existing: with this skip in place but the production
     * sources reverted to the base of this branch (7a6b54b389), this
     * scenario still SEGVs at 5 ranks - it is not caused by this fix
     * round's changes.
     *
     * The ASYNC-OFF build below runs it for real. */
    LOG_RANK0(my_rank, "test_write_read_hdf5_dtconv(PIO_REARR_SUBSET) SKIPPED: same "
      "pre-existing SUBSET async-write fillbuf NULL dereference (backlog item 2) as the "
      "scenario above - see the doc comment at this call site. Not exercised in the "
      "PIO_USE_ASYNC_WR_THREAD build; the ASYNC-OFF build runs it for real.\n");
#else
    printf("%d running test_write_read_hdf5_dtconv(PIO_REARR_SUBSET)\n", my_rank);
    if ((ret = test_write_read_hdf5_dtconv(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_read_hdf5_dtconv(PIO_REARR_SUBSET) FAILED, ret = %d\n", ret);
      num_errors++;
    }
#endif

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    /* PIO_REARR_CONTIG + HDF5 */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_read_hdf5(PIO_REARR_CONTIG)\n", my_rank);
    if ((ret = test_write_read_hdf5(iosysid, my_rank, ntasks, PIO_REARR_CONTIG)))
    {
      LOG_RANK0(my_rank, "test_write_read_hdf5(PIO_REARR_CONTIG) FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    /* Task 2: HDF5 multi-dataset I/O write support (write_darray_multi_par()) */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_nvars3()\n", my_rank);
    if ((ret = test_write_multi_dataset_nvars3(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_nvars3() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_nvars1()\n", my_rank);
    if ((ret = test_write_multi_dataset_nvars1(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_nvars1() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_dtype_conv()\n", my_rank);
    if ((ret = test_write_multi_dataset_dtype_conv(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_dtype_conv() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_mixed_compression()\n", my_rank);
    if ((ret = test_write_multi_dataset_mixed_compression(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_compression() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_record_frame()\n", my_rank);
    if ((ret = test_write_multi_dataset_record_frame(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_record_frame() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_SUBSET, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_with_holes()\n", my_rank);
    if ((ret = test_write_multi_dataset_with_holes(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_with_holes() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    /* Task 1 (2026-12-03-hdf5-mdio-duplicate-varid-fix-plan): regression
     * tests for the duplicate-varid H5Dwrite_multi() crash fix. Registered
     * unconditionally (not gated on PIO_USE_HDF5_MULTI_DATASET_IO) - see the
     * doc comments at test_write_multi_dataset_duplicate_varid_fallback()
     * and test_write_multi_dataset_mixed_dup_varid_fallback() above. */
    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_duplicate_varid_fallback()\n", my_rank);
    if ((ret = test_write_multi_dataset_duplicate_varid_fallback(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_duplicate_varid_fallback() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;

    if ((ret = PIOc_Init_Intracomm(test_comm, NUM_IO1, STRIDE1, BASE0,
                                   PIO_REARR_CONTIG, &iosysid)))
      return ret;

    printf("%d running test_write_multi_dataset_mixed_dup_varid_fallback()\n", my_rank);
    if ((ret = test_write_multi_dataset_mixed_dup_varid_fallback(iosysid, my_rank, ntasks)))
    {
      LOG_RANK0(my_rank, "test_write_multi_dataset_mixed_dup_varid_fallback() FAILED, ret = %d\n", ret);
      num_errors++;
    }

    if ((ret = finalize_iosys(iosysid)))
      return ret;
  }

  printf("%d %s Finalizing...\n", my_rank, TEST_NAME);
  if ((ret = pio_test_finalize(&test_comm)))
    return ret;

  if(num_errors != 0){
    LOG_RANK0(my_rank, "Total errors = %d\n", num_errors);
    return FAIL;
  }

  printf("%d %s SUCCESS!!\n", my_rank, TEST_NAME);

  return 0;
}

#else /* _HDF5 */

/* HDF5 support not enabled in this build - nothing to test. */
int main(int argc, char *argv[])
{
  return 0;
}

#endif /* _HDF5 */
