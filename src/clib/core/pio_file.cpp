/**
 * @file
 * PIO File Handling
 */
#include <pio_config.h>
#include <pio.h>
#include <pio_internal.h>
#include "spio_io_summary.h"
#include <sys/stat.h>
#include <unistd.h>
#include <fcntl.h>
#include <cerrno>
#include <sstream>
#include <iomanip>
#include <mutex>
#include <thread>
#include <chrono>
#include <string>
#include <algorithm>
#include <functional>
#include "spio_hdf5_utils.hpp"
#include "spio_async_tcomm.hpp"
#include "spio_dbg_utils.hpp"
#include "spio_iosys_utils.hpp"

#ifdef _ADIOS2
#include "../../tools/adios2pio-nm/adios2pio-nm-lib-c.h"
#endif

#include "spio_async_utils.hpp"

/**
 * Open an existing file using PIO library.
 *
 * If the open fails, try again as netCDF serial before giving
 * up. Input parameters are read on comp task 0 and ignored elsewhere.
 *
 * Note that the file is opened with default fill mode, NOFILL for
 * pnetcdf, and FILL for netCDF classic and netCDF-4 files.
 *
 * @param iosysid : A defined pio system descriptor (input)
 * @param ncidp : A pio file descriptor (output)
 * @param iotype : A pio output format (input)
 * @param filename : The filename to open
 * @param mode : The netcdf mode for the open operation
 * @return 0 for success, error code otherwise.
 * @ingroup PIO_openfile
 */
int PIOc_openfile_impl(int iosysid, int *ncidp, int *iotype, const char *filename,
                  int mode)
{
    return openfile_int(iosysid, ncidp, iotype, filename, mode, 1);
}

/**
 * Open an existing file using PIO library.
 *
 * This is like PIOc_openfile(), but if the open fails, this function
 * will not try to open again as netCDF serial before giving
 * up. Input parameters are read on comp task 0 and ignored elsewhere.
 *
 * Note that the file is opened with default fill mode, NOFILL for
 * pnetcdf, and FILL for netCDF classic and netCDF-4 files.
 *
 * @param iosysid : A defined pio system descriptor (input)
 * @param ncidp : A pio file descriptor (output)
 * @param iotype : A pio output format (input)
 * @param filename : The filename to open
 * @param mode : The netcdf mode for the open operation
 * @return 0 for success, error code otherwise.
 * @ingroup PIO_openfile
 */
int PIOc_openfile2_impl(int iosysid, int *ncidp, int *iotype, const char *filename,
                   int mode)
{
    return openfile_int(iosysid, ncidp, iotype, filename, mode, 0);
}

/**
 * Open an existing file using PIO library.
 *
 * Input parameters are read on comp task 0 and ignored elsewhere.
 *
 * @param iosysid A defined pio system descriptor
 * @param path The filename to open
 * @param mode The netcdf mode for the open operation
 * @param ncidp pointer to int where ncid will go
 * @return 0 for success, error code otherwise.
 * @ingroup PIO_openfile
 */
int PIOc_open_impl(int iosysid, const char *path, int mode, int *ncidp)
{
    int iotype;

    LOG((1, "PIOc_open iosysid = %d path = %s mode = %x", iosysid, path, mode));

    /* Set the default iotype. */
#ifdef _NETCDF
    iotype = PIO_IOTYPE_NETCDF;
#else /* Assume that _PNETCDF is defined. */
    iotype = PIO_IOTYPE_PNETCDF;
#endif

    /* Figure out the iotype. */
    if (mode & NC_NETCDF4)
    {
#ifdef _NETCDF4
        /* FIXME: Add logic to find NCZARR type */
        if (mode & NC_MPIIO || mode & NC_MPIPOSIX)
            iotype = PIO_IOTYPE_NETCDF4P;
        else
            iotype = PIO_IOTYPE_NETCDF4C;
#endif
    }
    else
    {
#ifdef _PNETCDF
        if (mode & NC_PNETCDF || mode & NC_MPIIO)
            iotype = PIO_IOTYPE_PNETCDF;
#endif
    }

    /* Open the file. If the open fails, do not retry as serial
     * netCDF. Just return the error code. */
    return PIOc_openfile_retry_impl(iosysid, ncidp, &iotype, path, mode, 0);
}

/**
 * Create a new file using pio. Input parameters are read on comp task
 * 0 and ignored elsewhere. NOFILL mode will be turned on in all
 * cases.
 *
 * @param iosysid A defined pio system ID, obtained from
 * PIOc_InitIntercomm() or PIOc_InitAsync().
 * @param ncidp A pointer that gets the ncid of the newly created
 * file.
 * @param iotype A pointer to a pio output format. Must be one of
 * PIO_IOTYPE_PNETCDF, PIO_IOTYPE_NETCDF, PIO_IOTYPE_NETCDF4C,
 * PIO_IOTYPE_NETCDF4P or PIO_IOTYPE_NETCDF4P_NCZARR.
 * @param filename The filename to create.
 * @param mode The netcdf mode for the create operation.
 * @returns 0 for success, error code otherwise.
 * @ingroup PIO_createfile
 */
int PIOc_createfile_impl(int iosysid, int *ncidp, const int *iotype, const char *filename,
                    int mode)
{
    iosystem_desc_t *ios;  /* Pointer to io system information. */
    int ret;               /* Return code from function calls. */

    GPTLstart("PIO:write_total");
    if ((*iotype == PIO_IOTYPE_ADIOS) || (*iotype == PIO_IOTYPE_ADIOSC))
    {
        GPTLstart("PIO:write_total_adios");
    }

    /* Get the IO system info from the id. */
    if (!(ios = pio_get_iosystem_from_id(iosysid)))
    {
        GPTLstop("PIO:write_total");
        if ((*iotype == PIO_IOTYPE_ADIOS) || (*iotype == PIO_IOTYPE_ADIOSC))
        {
            GPTLstop("PIO:write_total_adios");
        }
        return pio_err(NULL, NULL, PIO_EBADID, __FILE__, __LINE__,
                        "Unable to create file (%s, mode = %d, iotype=%s). Invalid arguments provided, invalid iosystem id (iosysid = %d)", (filename) ? filename : "NULL", mode, (!iotype) ? "UNKNOWN" : pio_iotype_to_string(*iotype), iosysid);
    }

    spio_ltimer_start(ios->io_fstats->wr_timer_name);
    spio_ltimer_start(ios->io_fstats->tot_timer_name);

    /* Create the file. */
    if ((ret = spio_createfile_int(iosysid, ncidp, iotype, filename, mode)))
    {
        GPTLstop("PIO:write_total");
        spio_ltimer_stop(ios->io_fstats->wr_timer_name);
        spio_ltimer_stop(ios->io_fstats->tot_timer_name);
        if ((*iotype == PIO_IOTYPE_ADIOS) || (*iotype == PIO_IOTYPE_ADIOSC))
        {
            GPTLstop("PIO:write_total_adios");
        }

        return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                        "Unable to create file (%s, mode = %d, iotype=%s) on iosystem (iosystem id = %d). Internal error creating the file", (filename) ? filename : "NULL", mode, (!iotype) ? "UNKNOWN" : pio_iotype_to_string(*iotype), iosysid);
    }

    /* Run this on all tasks if async is not in use, but only on
     * non-IO tasks if async is in use. (Because otherwise, in async
     * mode, set_fill would be called twice by each IO task, since
     * PIOc_createfile() will already be called on each IO task.) */
    if (!ios->async || !ios->io_comm_info->is_sync_io_proc())
    {
        /* Set the fill mode to NOFILL. */
        spio_ltimer_stop(ios->io_fstats->wr_timer_name);
        spio_ltimer_stop(ios->io_fstats->tot_timer_name);
        if ((ret = PIOc_set_fill_impl(*ncidp, NC_NOFILL, NULL)))
        {
            GPTLstop("PIO:write_total");
            if ((*iotype == PIO_IOTYPE_ADIOS) || (*iotype == PIO_IOTYPE_ADIOSC))
            {
                GPTLstop("PIO:write_total_adios");
            }
            return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                            "Unable to create file (%s, mode = %d, iotype=%s) on iosystem (iosystem id = %d). Setting fill mode to NOFILL failed.", (filename) ? filename : "NULL", mode, (!iotype) ? "UNKNOWN" : pio_iotype_to_string(*iotype), iosysid);
        }
        spio_ltimer_start(ios->io_fstats->wr_timer_name);
        spio_ltimer_start(ios->io_fstats->tot_timer_name);
    }

    GPTLstop("PIO:write_total");
    spio_ltimer_stop(ios->io_fstats->wr_timer_name);
    spio_ltimer_stop(ios->io_fstats->tot_timer_name);
    if ((*iotype == PIO_IOTYPE_ADIOS) || (*iotype == PIO_IOTYPE_ADIOSC))
    {
        GPTLstop("PIO:write_total_adios");
    }

    return ret;
}

/**
 * Open a new file using pio. The default fill mode will be used (FILL
 * for netCDF and netCDF-4 formats, NOFILL for pnetcdf.) Input
 * parameters are read on comp task 0 and ignored elsewhere.
 *
 * @param iosysid : A defined pio system descriptor (input)
 * @param cmode : The netcdf mode for the create operation.
 * @param filename : The filename to open
 * @param ncidp : A pio file descriptor (output)
 * @return 0 for success, error code otherwise.
 * @ingroup PIO_create
 */
int PIOc_create_impl(int iosysid, const char *filename, int cmode, int *ncidp)
{
    int iotype;            /* The PIO IO type. */

    /* Set the default iotype. */
#ifdef _NETCDF
    iotype = PIO_IOTYPE_NETCDF;
#else /* Assume that _PNETCDF is defined. */
    iotype = PIO_IOTYPE_PNETCDF;
#endif

    /* Figure out the iotype. */
    if (cmode & NC_NETCDF4)
    {
#ifdef _NETCDF4
        /* FIXME: Add logic to find NCZARR */
        if (cmode & NC_MPIIO || cmode & NC_MPIPOSIX)
            iotype = PIO_IOTYPE_NETCDF4P;
        else
            iotype = PIO_IOTYPE_NETCDF4C;
#endif
    }
    else
    {
#ifdef _PNETCDF
        if (cmode & NC_PNETCDF || cmode & NC_MPIIO)
            iotype = PIO_IOTYPE_PNETCDF;
#endif
    }

    return spio_createfile_int(iosysid, ncidp, &iotype, filename, cmode);
}

/* Internal helper function to perform sync operations
 * ncid : the ncid of the file to sync
 * Returns PIO_NOERR for success, error code otherwise
 */
static int sync_file(int ncid)
{
    iosystem_desc_t *ios;  /* Pointer to io system information. */
    file_desc_t *file = NULL;     /* Pointer to file information. */
    int ierr = PIO_NOERR;  /* Return code from function calls. */

    LOG((1, "sync_file ncid = %d", ncid));

    /* Get the file info from the ncid. */
    if ((ierr = pio_get_file(ncid, &file)))
    {
        return pio_err(NULL, NULL, ierr, __FILE__, __LINE__,
                        "Syncing file (ncid=%d) failed. Invalid file id. Unable to find internal structure associated with the file id", ncid);
    }

    assert(file);
    ios = file->iosystem;
    assert(ios);

    if(file->mode & PIO_WRITE)
    {
        spio_ltimer_start(ios->io_fstats->wr_timer_name);
        spio_ltimer_start(file->io_fstats->wr_timer_name);
    }
    spio_ltimer_start(ios->io_fstats->tot_timer_name);
    spio_ltimer_start(file->io_fstats->tot_timer_name);

#ifdef _ADIOS2
    if ((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC))
    {
        if (file->mode & PIO_WRITE)
        {
            spio_ltimer_stop(ios->io_fstats->wr_timer_name);
            spio_ltimer_stop(file->io_fstats->wr_timer_name);
        }
        spio_ltimer_stop(ios->io_fstats->tot_timer_name);
        spio_ltimer_stop(file->io_fstats->tot_timer_name);

        return ierr;
    }
#endif

    /* Flush data buffers on computational tasks. */
    if (!ios->async || !ios->io_comm_info->is_sync_io_proc())
    {
        if (file->mode & PIO_WRITE)
        {
            wmulti_buffer *wmb, *twmb;

            LOG((3, "sync_file checking buffers"));
            wmb = &file->buffer;
            while (wmb)
            {
                /* If there are any data arrays waiting in the
                 * multibuffer, flush it to IO tasks. */
                if (wmb->num_arrays > 0)
                {
                    spio_ltimer_stop(ios->io_fstats->wr_timer_name);
                    spio_ltimer_stop(ios->io_fstats->tot_timer_name);
                    spio_ltimer_stop(file->io_fstats->wr_timer_name);
                    spio_ltimer_stop(file->io_fstats->tot_timer_name);
                    flush_buffer(ncid, wmb, false);
                    spio_ltimer_start(ios->io_fstats->wr_timer_name);
                    spio_ltimer_start(ios->io_fstats->tot_timer_name);
                    spio_ltimer_start(file->io_fstats->wr_timer_name);
                    spio_ltimer_start(file->io_fstats->tot_timer_name);
                }
                twmb = wmb;
                wmb = wmb->next;
                if (twmb == &file->buffer)
                {
                    twmb->ioid = -1;
                    twmb->next = NULL;
                }
                else
                {
                    free(twmb);
                }
            }
        }
    }

    /* If async is in use, send message to IO master tasks. */
    if (ios->async)
    {
        int msg = PIO_MSG_SYNC;

        PIO_SEND_ASYNC_MSG(ios, msg, &ierr, ncid);
        if (ierr != PIO_NOERR)
        {
            if(file->mode & PIO_WRITE)
            {
                spio_ltimer_stop(ios->io_fstats->wr_timer_name);
                spio_ltimer_stop(file->io_fstats->wr_timer_name);
            }
            spio_ltimer_stop(ios->io_fstats->tot_timer_name);
            spio_ltimer_stop(file->io_fstats->tot_timer_name);
            return pio_err(ios, NULL, ierr, __FILE__, __LINE__,
                            "Syncing file %s (ncid=%d) failed. Unable to send asynchronous message, PIO_MSG_SYNC, on iosystem (iosysid=%d)", pio_get_fname_from_file(file), ncid, ios->iosysid);
        }
    }

    /* Call the sync function on IO tasks.

       We choose not to call ncmpi_sync() for PIO_IOTYPE_PNETCDF,
       as it has been confirmed to have a very high cost on some
       systems. ncmpi_sync() itself does nothing but simply calls
       MPI_File_sync(), which usually incurs a huge performance
       penalty by calling POSIX sync internally. It is designed
       to ensure the data is safely stored on the disk hardware,
       before the function returns. People use it for extremely
       cautious behavior only.
     */
    if (file->mode & PIO_WRITE)
    {
        if (ios->io_comm_info->is_sync_io_proc())
        {
            switch (file->iotype)
            {
#ifdef _NETCDF4
            case PIO_IOTYPE_NETCDF4P:
            case PIO_IOTYPE_NETCDF4P_NCZARR:
                ierr = nc_sync(file->fh);
                break;
            case PIO_IOTYPE_NETCDF4C:
#endif
#ifdef _NETCDF
            case PIO_IOTYPE_NETCDF:
                if (ios->io_comm_info->get_sync_io_comm_rank() == 0)
                    ierr = nc_sync(file->fh);
                break;
#endif
#ifdef _PNETCDF
            case PIO_IOTYPE_PNETCDF:
                ierr = flush_output_buffer(file, true, 0);
                break;
#endif
#ifdef _HDF5
            case PIO_IOTYPE_HDF5:
            case PIO_IOTYPE_HDF5C:
                ierr = PIO_NOERR;
                break;
#endif
            default:
                spio_ltimer_stop(ios->io_fstats->wr_timer_name);
                spio_ltimer_stop(ios->io_fstats->tot_timer_name);
                spio_ltimer_stop(file->io_fstats->wr_timer_name);
                spio_ltimer_stop(file->io_fstats->tot_timer_name);
                return pio_err(ios, file, PIO_EBADIOTYPE, __FILE__, __LINE__,
                                "Syncing file %s (ncid=%d) failed. Invalid/Unsupported iotype (%s:%d) provided", pio_get_fname_from_file(file), ncid, pio_iotype_to_string(file->iotype), file->iotype);
            }
        }
        LOG((2, "sync_file ierr = %d", ierr));
    }

    ierr = check_netcdf(ios, NULL, ierr, __FILE__, __LINE__);
    if (ierr != PIO_NOERR)
    {
        LOG((1, "nc*_sync failed, ierr = %d", ierr));
        if(file->mode & PIO_WRITE)
        {
            spio_ltimer_stop(ios->io_fstats->wr_timer_name);
            spio_ltimer_stop(file->io_fstats->wr_timer_name);
        }
        spio_ltimer_stop(ios->io_fstats->tot_timer_name);
        spio_ltimer_stop(file->io_fstats->tot_timer_name);
        return ierr;
    }

    if(file->mode & PIO_WRITE)
    {
        spio_ltimer_stop(ios->io_fstats->wr_timer_name);
        spio_ltimer_stop(file->io_fstats->wr_timer_name);
    }
    spio_ltimer_stop(ios->io_fstats->tot_timer_name);
    spio_ltimer_stop(file->io_fstats->tot_timer_name);
    return PIO_NOERR;
}

int spio_wait_on_hard_close(iosystem_desc_t *ios, file_desc_t *file)
{
  /* FIXME: Make the max time configurable */
  const int MAX_SLEEP_TIME_IN_MILLISECONDS = SPIO_ASYNC_OP_WAIT_TIMEOUT;
  const int SLEEP_TIME_IN_MILLISECONDS = 500;

  assert(ios && file);
  /* For read-only files, we don't have any async ops. This check is useful for
   * applications that do not close - due to a bug in the application - read-only
   * files
   */
  if(!(file->mode & PIO_WRITE)) { return PIO_NOERR; }

  /* For files that will never be closed, due to user error for ex, we cannot wait
   * indefenitely. On the other hand we do want to have enough time to finish async ops
   */
  const int max_tries = (MAX_SLEEP_TIME_IN_MILLISECONDS > SLEEP_TIME_IN_MILLISECONDS) ?
                        (MAX_SLEEP_TIME_IN_MILLISECONDS/SLEEP_TIME_IN_MILLISECONDS) : 1;
  int i = 0;
  while(!file->is_hard_closed && (i++ < max_tries)){
    std::this_thread::sleep_for(std::chrono::milliseconds(SLEEP_TIME_IN_MILLISECONDS));
  }

  bool timed_out = (!file->is_hard_closed && (i > max_tries));
  if(timed_out){
    std::string msg = std::string("Waiting on a close on file aborted due to exceeding max timelimit") +
                        std::string(" (") +
                        std::string("ncid = ") + std::to_string(file->pio_ncid) +
                        std::string(", file = ") + std::string(file->fname) +
                        std::string(", max timeout limit(milli secs) = ") + std::to_string(MAX_SLEEP_TIME_IN_MILLISECONDS) +
                        std::string(")");
    PIOc_warn(ios->iosysid, file->pio_ncid, __FILE__, __LINE__, msg.c_str());
  }

  /* Sync compute procs with I/O procs. Done unconditionally, even when this
   * rank timed out above, so that ranks that *did* see the close finish
   * don't hang here waiting forever for this one. */
  MPI_Barrier(ios->tcomm_info->get_union_comm());

  if(timed_out){
    /* The real (hard) close never ran: file's HDF5 handles are still open
     * and its data may never have been flushed to disk. Every caller of
     * this function (spio_close_soft_closed_file(), via pio_lists.cpp, and
     * spio_close_all_files_and_delete_from_list()) already checks this
     * return value and bails out *before* deleting the file from the open
     * file list and freeing its file_desc_t - previously, returning
     * PIO_NOERR here regardless let them proceed unconditionally, freeing
     * file_desc_t out from under a close op that could still be sitting in
     * the (possibly stalled, see PIO_async_tpool::dequeue_and_process())
     * async queue, and reporting the close as having succeeded even though
     * nothing was ever actually flushed/closed. */
    return pio_err(ios, file, PIO_EINTERNAL, __FILE__, __LINE__,
                    "Waiting for the asynchronous close of file (%s, ncid=%d) to complete timed out after %d milliseconds. The file's handles were not closed and its data may not have been flushed to disk",
                    file->fname, file->pio_ncid, MAX_SLEEP_TIME_IN_MILLISECONDS);
  }

  return PIO_NOERR;
}

void spio_add_iodesc_ref_to_file(file_desc_t *file, int varid, int ioid)
{
  assert(file && file->pmtx && file->io_desc_refs);
  assert((varid >= 0) && (ioid >= 0));

  /* Get the lock before proceeding */
  std::lock_guard<std::mutex> lg(*(file->pmtx));

  /* Don't add duplicates, just one ref per variable to iodesc used by file.
   * Note: A variable could however have multiple iodescs associated with it
   */
  std::shared_ptr<io_desc_t> iodesc = pio_get_iodesc_sptr_from_id(ioid);
  /* ioid should be validated before calling this function. e.g. PIOc_write_darray() */
  assert(iodesc);
  (*(file->io_desc_refs))[varid][ioid] = iodesc;
}

std::shared_ptr<io_desc_t> spio_get_iodesc_ref_from_file(file_desc_t *file, const std::vector<int> &varids, int ioid)
{
  assert(file && file->pmtx && file->io_desc_refs);
  assert((varids.size() > 0) && (ioid >= 0));

  /* Get the lock before proceeding */
  std::lock_guard<std::mutex> lg(*(file->pmtx));

  /* Search for the cached I/O descs for the variable. The variable can have multiple I/O descs cached */
  std::map<int, std::map<int, std::shared_ptr<io_desc_t> > >::iterator siter = file->io_desc_refs->find(varids[0]);

  /* No I/O descs cached for this variable */
  if(siter == file->io_desc_refs->end()) { return nullptr; }

  /* Within cached I/O descs for the variable check if we have this I/O desc cached */
  std::map<int, std::shared_ptr<io_desc_t> >::iterator iter = siter->second.find(ioid);

  if(iter != siter->second.end()){
    assert(iter->second->ioid == ioid);
    /* The caller now has ownership of this iodesc */
    std::shared_ptr<io_desc_t> sp = iter->second;
    siter->second.erase(iter);
    return sp;
  }

  /* When cached iodesc is used, for writing data, its used for all
   * variables at once. So remove references to the I/O desc for all
   * the remaining variables
   */
  for(std::vector<int>::const_iterator iter = varids.cbegin(); iter != varids.cend(); ++iter){
    std::map<int, std::map<int, std::shared_ptr<io_desc_t> > >::iterator siter = file->io_desc_refs->find(*iter);
    if(siter == file->io_desc_refs->end()) { continue; }
    siter->second.erase(ioid);
  }

  return nullptr;
}

/* Wait ("drain") for all asynchronous operations pending on a file to complete
 *
 * file->npend_ops is incremented when an asynchronous op (e.g. an HDF5 darray
 * write dispatched to the async write thread pool) is queued for this file and
 * decremented when that op completes. Anything that needs to observe the
 * effects of those ops - closing the file's low level (HDF5) handles, syncing
 * the file to disk, reading data back from the file - has to wait for the
 * count to reach zero first.
 *
 * Implementation note: this is deliberately a yielding, bounded poll rather
 * than a condition variable. npend_ops is a std::atomic<int> that the async
 * worker threads decrement without holding any lock, and the only lock
 * associated with a file (file->pmtx) is held by spio_hard_closefile() across
 * its whole body - signalling a condition variable under that lock from the
 * worker would risk deadlocking against the close path. It is also *not* a
 * pure busy spin (the original, disabled, `while(file->npend_ops){}`): a tight
 * spin can starve the async worker thread of CPU on an oversubscribed node.
 * See also the equivalent polling waits spio_wait_async_iodesc_ops()
 * (pio_lists.cpp) and spio_wait_all_hdf5_async_ops()
 * (spio_async_hdf5_utils.cpp).
 *
 * Note: Must only be called from a thread that is not itself an async thread
 * pool worker - a worker waiting here for an op that it is itself supposed to
 * run would deadlock. The bounded timeout below keeps that from hanging
 * forever if it ever happens.
 *
 * @param file: Pointer to the file_desc for the file
 * @returns PIO_NOERR once no async ops are pending, PIO_EINTERNAL if the wait
 * timed out (the caller is expected to warn and continue - aborting a close
 * or a sync is worse than proceeding)
 */
int spio_wait_file_async_pend_ops(file_desc_t *file)
{
  const int SLEEP_TIME_IN_MILLISECONDS = 1;
  const int WARN_TIME_IN_MILLISECONDS = 5000;
  /* Same (configurable) bound that spio_wait_on_hard_close() uses for waiting
   * on async ops, so a stuck/failed async op cannot hang the application */
  const int TIMEOUT_IN_MILLISECONDS = SPIO_ASYNC_OP_WAIT_TIMEOUT;

  assert(file);

  /* Fast path: nothing pending, no sleeping/yielding at all */
  if(file->npend_ops <= 0) { return PIO_NOERR; }

  int wait_time = 0;
  while(file->npend_ops > 0){
    /* Give the async worker thread(s) a chance to run before sleeping */
    std::this_thread::yield();
    std::this_thread::sleep_for(std::chrono::milliseconds(SLEEP_TIME_IN_MILLISECONDS));
    wait_time += SLEEP_TIME_IN_MILLISECONDS;

    if((file->npend_ops > 0) && (wait_time % WARN_TIME_IN_MILLISECONDS == 0)){
      std::string warn_msg = std::string("Continuing to wait for pending asynchronous operations (") +
        std::to_string(static_cast<int>(file->npend_ops)) + std::string(" ops pending) on file (") +
        std::string(pio_get_fname_from_file(file)) + std::string(", ncid=") +
        std::to_string(file->pio_ncid) + std::string(")... (Elapsed time = ") +
        std::to_string(wait_time) + std::string(" ms)");
      PIOc_warn((file->iosystem) ? file->iosystem->iosysid : PIO_DEFAULT, file->pio_ncid,
        __FILE__, __LINE__, warn_msg.c_str());
    }

    if(wait_time >= TIMEOUT_IN_MILLISECONDS){
      return PIO_EINTERNAL;
    }
  }

  return PIO_NOERR;
}

/* Wait ("drain") for all asynchronous operations pending on an I/O
 * decomposition (io_desc_t) to complete. This is the decomposition-scoped
 * counterpart to spio_wait_file_async_pend_ops() above - iodesc->nasync_pend_ops
 * is incremented/decremented by the same async ops that increment/decrement a
 * file's npend_ops (see pio_iosys_async_hdf5_write_op_add()), but is scoped to
 * the DECOMPOSITION rather than the file, because resources tied to a
 * decomposition (e.g. Contig_rearr's rearr_comm_) are shared across every file
 * and variable that uses it, not just one file. A file-scoped drain can read
 * zero pending ops for file B while an op belonging to file A, sharing the
 * same ioid, is still running.
 *
 * Implementation note: this is the same deliberately bounded, yielding poll as
 * spio_wait_file_async_pend_ops() - not a pure busy spin, not a condition
 * variable - for the identical reasons documented there.
 *
 * Standing invariants (mirrors spio_wait_file_async_pend_ops()'s, plus a
 * third specific to this function):
 *  - Must only be called from a thread that is not itself an async thread
 *    pool worker - a worker waiting here for an op it is itself supposed to
 *    run would deadlock. The bounded timeout below keeps that from hanging
 *    forever if it ever happens.
 *  - It is purely local and per-rank, and never collective: it says nothing
 *    about whether OTHER ranks also have nothing pending for this iodesc. A
 *    caller that needs every rank to agree on a single free-vs-defer (or
 *    similar) decision for a decomposition must arrange that agreement
 *    itself - this function only guarantees that, when it returns PIO_NOERR,
 *    the calling rank's own share of this decomposition's communicators
 *    (e.g. rearr_comm_) is not about to be touched by that rank's own
 *    worker thread.
 *
 * @param iodesc: Pointer to the I/O decomposition
 * @returns PIO_NOERR once no async ops are pending, PIO_EINTERNAL if the wait
 * timed out (the caller is expected to warn and continue)
 */
int spio_wait_iodesc_async_pend_ops(io_desc_t *iodesc)
{
  const int SLEEP_TIME_IN_MILLISECONDS = 1;
  const int WARN_TIME_IN_MILLISECONDS = 5000;
  const int TIMEOUT_IN_MILLISECONDS = SPIO_ASYNC_OP_WAIT_TIMEOUT;

  assert(iodesc);

  /* Fast path: nothing pending, no sleeping/yielding at all. This is what
   * makes this call free on every rank that never queues an async op for
   * this decomposition (e.g. a compute rank under PIO_USE_ASYNC_WR_REARR,
   * where only the agg-root I/O rank(s) ever increment nasync_pend_ops). */
  if(iodesc->nasync_pend_ops <= 0) { return PIO_NOERR; }

  int wait_time = 0;
  while(iodesc->nasync_pend_ops > 0){
    /* Give the async worker thread(s) a chance to run before sleeping */
    std::this_thread::yield();
    std::this_thread::sleep_for(std::chrono::milliseconds(SLEEP_TIME_IN_MILLISECONDS));
    wait_time += SLEEP_TIME_IN_MILLISECONDS;

    if((iodesc->nasync_pend_ops > 0) && (wait_time % WARN_TIME_IN_MILLISECONDS == 0)){
      std::string warn_msg = std::string("Continuing to wait for pending asynchronous operations (") +
        std::to_string(static_cast<int>(iodesc->nasync_pend_ops)) + std::string(" ops pending) on I/O decomposition (ioid=") +
        std::to_string(iodesc->ioid) + std::string(")... (Elapsed time = ") +
        std::to_string(wait_time) + std::string(" ms)");
      PIOc_warn(PIO_DEFAULT, PIO_DEFAULT, __FILE__, __LINE__, warn_msg.c_str());
    }

    if(wait_time >= TIMEOUT_IN_MILLISECONDS){
      return PIO_EINTERNAL;
    }
  }

  return PIO_NOERR;
}

/* Returns the path of the filesystem lock file used to protect a sync-comm
 * read-only reopen of filename from racing a disjoint async-comm pending
 * write/close on the same file (see spio_create_async_lock_file()/
 * spio_remove_async_lock_file() below). lock_id is
 * iosystem_desc_t::spio_lock_id - a value drawn once (from true entropy, via
 * generate_and_bcast_lock_id()) and broadcast to every rank at
 * intracomm-init time, so every rank that might create, wait on, or remove
 * this lock file independently computes the identical path.
 */
std::string spio_get_async_lock_filename(const char *filename, uint64_t lock_id)
{
  assert(filename);

  std::ostringstream oss;
  oss << filename << "_" << std::hex << std::setfill('0') << std::setw(16) << lock_id << ".spio_lock";

  return oss.str();
}

#ifdef _HDF5
/* Create the (empty) filesystem lock file that marks file as having a
 * pending/in-flight asynchronous write (see spio_get_async_lock_filename()
 * above). A no-op (returns PIO_NOERR without touching the filesystem) unless
 * file->uses_async_io is set. When it is set, only the async I/O root rank
 * (ios->io_comm_info->get_async_io_master() == MPI_ROOT) actually creates
 * the file - every other rank, sync or async, must not touch the
 * filesystem here, since every rank that might race this file independently
 * computes the same lock filename from ios->spio_lock_id and only needs one
 * copy of it to exist.
 *
 * Failing to create the lock file is logged (PIOc_warn) but is not treated
 * as a fatal error for the write that is otherwise proceeding normally - per
 * the spec's never-block-indefinitely philosophy, a missing lock file simply
 * means "no protection for this file" on a subsequent reopen, rather than
 * aborting the write.
 */
int spio_create_async_lock_file(const iosystem_desc_t *ios, const file_desc_t *file)
{
  assert(ios && ios->io_comm_info && file);

  if(!file->uses_async_io){
    return PIO_NOERR;
  }

  if(ios->io_comm_info->get_async_io_master() != MPI_ROOT){
    return PIO_NOERR;
  }

  std::string lock_filename = spio_get_async_lock_filename(
    pio_get_fname_from_file(const_cast<file_desc_t *>(file)), ios->spio_lock_id);

  int fd = open(lock_filename.c_str(), O_WRONLY | O_CREAT | O_TRUNC, 0644);
  if(fd < 0){
    std::string warn_msg = std::string("Creating the asynchronous write lock file (") +
      lock_filename + std::string(") for file (") +
      std::string(pio_get_fname_from_file(const_cast<file_desc_t *>(file))) +
      std::string(") failed");
    PIOc_warn(ios->iosysid, file->pio_ncid, __FILE__, __LINE__, warn_msg.c_str());
    return PIO_EIO;
  }

  close(fd);

  return PIO_NOERR;
}

/* Remove the filesystem lock file created by spio_create_async_lock_file()
 * above for file, once the asynchronous write it was protecting has
 * completed (hard close). Uses the same gating as
 * spio_create_async_lock_file() (file->uses_async_io and
 * async-I/O-root-rank-only). Removing a lock file that was never created, or
 * is already gone, is not an error (ENOENT is ignored).
 */
int spio_remove_async_lock_file(const iosystem_desc_t *ios, const file_desc_t *file)
{
  assert(ios && ios->io_comm_info && file);

  if(!file->uses_async_io){
    return PIO_NOERR;
  }

  if(ios->io_comm_info->get_async_io_master() != MPI_ROOT){
    return PIO_NOERR;
  }

  std::string lock_filename = spio_get_async_lock_filename(
    pio_get_fname_from_file(const_cast<file_desc_t *>(file)), ios->spio_lock_id);

  if((unlink(lock_filename.c_str()) != 0) && (errno != ENOENT)){
    std::string warn_msg = std::string("Removing the asynchronous write lock file (") +
      lock_filename + std::string(") for file (") +
      std::string(pio_get_fname_from_file(const_cast<file_desc_t *>(file))) +
      std::string(") failed");
    PIOc_warn(ios->iosysid, file->pio_ncid, __FILE__, __LINE__, warn_msg.c_str());
    return PIO_EIO;
  }

  return PIO_NOERR;
}
#endif /* _HDF5 */

/* Wait, on the sync I/O root only, for the asynchronous write lock file
 * created by spio_create_async_lock_file() for filename to be removed,
 * before a read-only reopen of filename proceeds (see
 * PIOc_openfile_retry_impl()). The lock file marks a pending/in-flight
 * asynchronous write, by some other (possibly disjoint) process group, that
 * a read-only reopen of the same file must not race - without this wait the
 * reopen could observe a partially-written file.
 *
 * A no-op (PIO_NOERR, no filesystem access or MPI communication at all)
 * when:
 *  - PIO_USE_ASYNC_WR_THREAD is disabled at compile time - no lock file
 *    mechanism exists in that build, or
 *  - iosys_uses_async_io_service(ios) - this iosystem is using the (older,
 *    MPI-intercomm-based) disjoint-procs async I/O service rather than the
 *    in-process async write thread pool, so file->uses_async_io - and thus
 *    the lock file - can never apply to this iosystem, or
 *  - this rank is not a sync I/O proc (!ios->io_comm_info->is_sync_io_proc())
 *    - it has no sync I/O comm to broadcast on and nothing to contribute to
 *    the filesystem poll below.
 *
 * Otherwise, only the sync I/O root rank
 * (ios->io_comm_info->get_sync_io_master() == MPI_ROOT) touches the
 * filesystem: if the lock file is not present it returns immediately; if it
 * is present it polls for its removal using the same bounded
 * SLEEP_TIME_IN_MILLISECONDS/TIMEOUT_IN_MILLISECONDS pattern as
 * spio_wait_on_hard_close() above and, on timeout, issues a PIOc_warn() and
 * proceeds anyway - per the spec, a stale lock degrades to a warning, never
 * a hard failure; this function never returns an error. The final outcome
 * (cleared vs. timed out) is then broadcast from the sync I/O root to the
 * rest of ios->io_comm_info->get_sync_io_comm(), so every sync I/O rank
 * logs/proceeds consistently even though only the root did the filesystem
 * polling.
 */
int spio_wait_on_async_lock_file(const iosystem_desc_t *ios, const char *filename)
{
  assert(ios && ios->io_comm_info && filename);

#if PIO_USE_ASYNC_WR_THREAD
  if(SPIO_Util::Iosys_Util::iosys_uses_async_io_service(const_cast<iosystem_desc_t *>(ios))){
    return PIO_NOERR;
  }

  if(!ios->io_comm_info->is_sync_io_proc()){
    return PIO_NOERR;
  }

  /* 1 = lock cleared (no lock file ever existed, or it was removed); 0 = the
   * wait below timed out and the lock file is (still) present. Only
   * meaningfully computed on the sync I/O root - every other sync I/O rank
   * just receives it via the MPI_Bcast() below. */
  int lock_cleared = 1;

  if(ios->io_comm_info->get_sync_io_master() == MPI_ROOT){
    std::string lock_filename = spio_get_async_lock_filename(filename, ios->spio_lock_id);

    struct stat st;
    if(stat(lock_filename.c_str(), &st) == 0){
      const int MAX_SLEEP_TIME_IN_MILLISECONDS = SPIO_ASYNC_OP_WAIT_TIMEOUT;
      /* Same poll interval as the sibling waiter spio_wait_file_async_pend_ops()
       * above. Both are bounded by the same (configurable)
       * SPIO_ASYNC_OP_WAIT_TIMEOUT, so this is purely a latency fix: at the
       * previous 500 ms, a reopen that could have proceeded as soon as the
       * lock cleared waited up to half a second for no reason. */
      const int SLEEP_TIME_IN_MILLISECONDS = 1;

      const int max_tries = (MAX_SLEEP_TIME_IN_MILLISECONDS > SLEEP_TIME_IN_MILLISECONDS) ?
                            (MAX_SLEEP_TIME_IN_MILLISECONDS/SLEEP_TIME_IN_MILLISECONDS) : 1;
      int i = 0;
      while((stat(lock_filename.c_str(), &st) == 0) && (i++ < max_tries)){
        std::this_thread::sleep_for(std::chrono::milliseconds(SLEEP_TIME_IN_MILLISECONDS));
      }

      if(stat(lock_filename.c_str(), &st) == 0){
        lock_cleared = 0;
        std::string msg = std::string("Waiting on the asynchronous write lock file (") +
                            lock_filename + std::string(") before a read-only reopen of file (") +
                            std::string(filename) +
                            std::string(") aborted due to exceeding max timelimit") +
                            std::string(" (max timeout limit(milli secs) = ") +
                            std::to_string(MAX_SLEEP_TIME_IN_MILLISECONDS) +
                            std::string("). Proceeding with the reopen anyway");
        PIOc_warn(ios->iosysid, -1, __FILE__, __LINE__, msg.c_str());
      }
    }
  }

  /* Broadcast the final outcome from the sync I/O root to the rest of the
   * sync I/O comm, so every sync I/O rank logs/proceeds consistently - only
   * the root above actually touched the filesystem. */
  int mpierr = MPI_Bcast(&lock_cleared, 1, MPI_INT, 0, ios->io_comm_info->get_sync_io_comm());
  assert(mpierr == MPI_SUCCESS);
#endif /* PIO_USE_ASYNC_WR_THREAD */

  return PIO_NOERR;
}

/* Close the file ("hard close")
 * @param ios: Pointer to the iosystem_desc
 * @param file: Pointer to the file_desc for the file
 * @returns PIO_NOERR for success, a pio error code otherwise
 */
int spio_hard_closefile(iosystem_desc_t *ios, file_desc_t *file,
      bool sync_with_ioprocs)
{
    int ierr = PIO_NOERR;
#ifdef _ADIOS2
    char outfilename[PIO_MAX_NAME + 1];
    size_t len = 0;
#endif

    assert(ios && file);
    //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + file->fname);

    /* Drain any async ops still pending on this file before its low level
     * (e.g. HDF5) handles are closed below. This has to happen before the
     * file->pmtx lock is taken: the lock is held for the rest of this
     * function, and holding it while waiting on another thread is an
     * unnecessary deadlock hazard.
     *
     * Only the proc that owns async write ops for this file (see
     * pio_iosys_async_hdf5_write_op_add()'s I/O proc gate - for HDF5/HDF5C
     * files in a disjoint sync/async-procs topology that is the async-owning
     * proc, i.e. is_file_owning_io_proc(), not necessarily the sync I/O proc;
     * for every other iotype it is still exactly the sync I/O proc) ever has
     * npend_ops > 0 for this file, so the wait is restricted to that proc -
     * on every other proc npend_ops is always 0 and this is a no-op anyway.
     *
     * For non-HDF5/HDF5C iotypes this function is always called directly/
     * synchronously from PIOc_closefile_impl() (there is no "soft close" path
     * for those iotypes), so the sync I/O proc can genuinely reach here with
     * npend_ops > 0 - the wait is a real, needed drain for that case.
     *
     * For HDF5/HDF5C files, by contrast, "usually" above is actually
     * "always": the owning rank (is_file_owning_io_proc() == true) NEVER
     * calls this function directly - PIOc_closefile_impl() routes it through
     * spio_soft_closefile() instead, which queues the close onto the async
     * write thread pool - so the only way wait_for_file_async_pend_ops
     * evaluates true for an HDF5/HDF5C file is this function being called
     * from pio_iosys_async_file_close_op_wait(), running on the thread pool's
     * own worker thread, which only calls this function once it has already
     * confirmed file->npend_ops == 0 (see that function - it requeues the
     * close op instead of calling here until npend_ops reaches 0). So for
     * HDF5/HDF5C the wait below is never actually "waiting" in the sense of
     * blocking on another rank or on future work: it is the thread pool's own
     * worker re-checking a condition it just confirmed about an op it is
     * itself responsible for completing - the exact pattern
     * spio_wait_file_async_pend_ops()'s own doc comment calls out as a
     * deadlock hazard in general, made safe here only by that pre-check
     * always being true by the time we get here. The assert just below pins
     * that invariant down explicitly instead of leaving it implicit. */
    /* PIO_USE_ASYNC_WR_REARR note: this gate (is_file_owning_io_proc()) is
     * NOT widened for the async CONTIG rearrange+write op added for that
     * option. Only agg-root ranks (Contig_rearr::is_agg_root()) ever queue
     * that op (see the assert in pio_iosys_async_hdf5_rearr_write_op_add()),
     * and for a CONTIG-rearranged HDF5/HDF5C file is_agg_root() on the
     * file's selected io_desc_info_t (iodesc->select_io_desc_info(), the
     * same selection is_file_owning_io_proc() is built from) is exactly
     * is_file_owning_io_proc(ios, file): both reduce to
     * targets_async_comm_ ? is_async_io_proc() : is_sync_io_proc(), with
     * targets_async_comm_ true for exactly the same async_io_desc_info
     * view file->uses_async_io selects (confirmed by inspection of
     * create_agg_comm()/role_is_io_proc(), pio_rearr_contig.cpp, and
     * select_io_desc_info(), pio_types.hpp). So the op's pending-op count
     * (file->npend_ops) is nonzero on precisely the rank set this gate
     * already admits - compute ranks hold no pending ops and no
     * file_desc_t reference from this op, and this gate needs no widening.
     * If the assert below ever fires for a CONTIG rearranger, that
     * invariant has broken and this gate (and PIOc_sync_impl()'s matching
     * one) need revisiting. */
#ifdef _HDF5
    bool wait_for_file_async_pend_ops = ((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C))
        ? SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)
        : (ios->io_comm_info && ios->io_comm_info->is_sync_io_proc());
    /* If this ever fires, some new HDF5/HDF5C caller reaches this function
     * directly (bypassing spio_soft_closefile()'s queued close) while the
     * owning rank still has pending async ops - at which point the call to
     * spio_wait_file_async_pend_ops() below stops being the guaranteed-
     * instant no-op described above and becomes a genuine (and, if that new
     * caller is itself a thread pool worker, deadlock-prone) wait. */
    /* Read-only HDF5/HDF5C files are always hard closed directly (see
     * PIOc_closefile_impl()) and CAN still have pending async ops here:
     * PIOc_setframe() queues a set-frame op regardless of the file's mode.
     * The wait below (on the application thread, so no deadlock risk)
     * drains those. The invariant only holds for files opened for writing. */
    assert(!wait_for_file_async_pend_ops ||
           ((file->iotype != PIO_IOTYPE_HDF5) && (file->iotype != PIO_IOTYPE_HDF5C)) ||
           !(file->mode & PIO_WRITE) ||
           (file->npend_ops == 0));
#else
    bool wait_for_file_async_pend_ops = (ios->io_comm_info && ios->io_comm_info->is_sync_io_proc());
#endif
    if(wait_for_file_async_pend_ops){
      if(spio_wait_file_async_pend_ops(file) != PIO_NOERR){
        PIOc_warn(ios->iosysid, file->pio_ncid, __FILE__, __LINE__,
          "Timed out waiting for pending asynchronous operations on this file to complete before closing it. "
          "Continuing with the close - data written by those operations may be lost or the close may fail");
      }
    }

    /* Get the lock before proceeding */
    std::lock_guard<std::mutex> lg(*(file->pmtx));

    int ncid = file->pio_ncid;

    if(sync_with_ioprocs){
      /* For I/O async threads the union comm is NULL comm */
      MPI_Comm sync_comm = ios->tcomm_info->get_union_comm();
      if(sync_comm != MPI_COMM_NULL){
        MPI_Barrier(sync_comm);
      }
    }

    if(file->is_hard_closed) { return PIO_NOERR; }

    /* ADIOS: assume all procs are also IO tasks */
#ifdef _ADIOS2
    if ((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC))
    {
        adios2_error adiosErr = adios2_error_none;

        if (file->mode & PIO_WRITE) /* ADIOS write mode */
        {
            if (file->adios_io_process == 1 && file->engineH != NULL)
            {
                LOG((2, "ADIOS close file %s", file->filename));

                ierr = begin_adios2_step(file, NULL);
                if (ierr != PIO_NOERR)
                {
                    return pio_err(NULL, file, ierr, __FILE__, __LINE__,
                                   "adios2_begin_step failed for file (%s)", pio_get_fname_from_file(file));
                }

                if (file->adios_rank == 0)
                {
                    adios2_attribute *attributeH = adios2_inquire_attribute(file->ioH, "/__pio__/fillmode");
                    if (attributeH == NULL)
                    {
                        attributeH = adios2_define_attribute(file->ioH, "/__pio__/fillmode", adios2_type_int32_t, &file->fillmode);
                        if (attributeH == NULL)
                        {
                            return pio_err(ios, file, PIO_EADIOS2ERR, __FILE__, __LINE__,
                                           "Defining (ADIOS) attribute (name=/__pio__/fillmode) failed for file (%s, ncid=%d)",
                                           pio_get_fname_from_file(file), file->pio_ncid);
                        }
                    }
                }

                /* This is needed to write out the attribute /__pio__/fillmode */
                {
                    adios2_variable *variableH = adios2_inquire_variable(file->ioH, "/__pio__/info/testing");
                    if (variableH == NULL)
                    {
                        variableH = spio_define_adios2_variable(ios, file, file->ioH,
                                                                "/__pio__/info/testing", adios2_type_int32_t,
                                                                0, NULL, NULL, NULL,
                                                                adios2_constant_dims_true);
                        if (variableH == NULL)
                        {
                            return pio_err(ios, NULL, PIO_EADIOS2ERR, __FILE__, __LINE__,
                                           "Defining (ADIOS) variable (name=/__pio__/info/testing) failed for file (%s)",
                                           pio_get_fname_from_file(file));
                        }
                    }

                    adiosErr = adios2_put(file->engineH, variableH, &ios->num_uniontasks, adios2_mode_sync);
                    if (adiosErr != adios2_error_none)
                    {
                        return pio_err(ios, NULL, PIO_EADIOS2ERR, __FILE__, __LINE__,
                                       "Putting (ADIOS) variable (name=/__pio__/info/testing) failed (adios2_error=%s) for file (%s)",
                                       convert_adios2_error_to_string(adiosErr), pio_get_fname_from_file(file));
                    }
                }

                GPTLstart("end_adios2_step_PIOc_closefile");
                ierr = end_adios2_step(file, ios);
                GPTLstop("end_adios2_step_PIOc_closefile");
                if (ierr != PIO_NOERR)
                {
                    return pio_err(NULL, file, ierr, __FILE__, __LINE__,
                                   "adios2_end_step failed for file (%s)", pio_get_fname_from_file(file));
                }

                adiosErr = adios2_close(file->engineH);
                if (adiosErr != adios2_error_none)
                {
                    return pio_err(ios, file, PIO_EADIOS2ERR, __FILE__, __LINE__, "Closing (ADIOS) file (%s, ncid=%d) failed (adios2_error=%s)",
                                   pio_get_fname_from_file(file), file->pio_ncid, convert_adios2_error_to_string(adiosErr));
                }

                file->engineH = NULL;
            } /* End if (file->adios_io_process == 1 && file->engineH != NULL) */
        } /* End if (file->mode & PIO_WRITE) */
        else /* ADIOS read mode */
        {
            adiosErr = adios2_close(file->engineH);
            if (adiosErr != adios2_error_none)
            {
                return pio_err(ios, file, PIO_EADIOS2ERR, __FILE__, __LINE__,
                               "Closing file (%s, ncid=%d) using ADIOS iotype failed. "
                               "The low level (ADIOS) I/O library call failed to close all transports in adios2_Engine (adios2_error=%s)",
                               pio_get_fname_from_file(file), ncid, convert_adios2_error_to_string(adiosErr));
            }

            file->begin_step_called = 0;
            file->engineH = NULL;

            /* Remove io object in ADIOS read mode */
            adios2_bool result = adios2_false;
            adiosErr = adios2_remove_io(&result, ios->adios_readerH, file->io_name_reader);
            if (adiosErr != adios2_error_none)
            {
                return pio_err(ios, file, PIO_EADIOS2ERR, __FILE__, __LINE__,
                               "Closing file (%s, ncid=%d) using ADIOS iotype failed. "
                               "The low level (ADIOS) I/O library call failed to remove an io created with adios2_declare_io (adios2_error=%s)",
                               pio_get_fname_from_file(file), ncid, convert_adios2_error_to_string(adiosErr));
            }

            if (result == adios2_false)
            {
                return pio_err(ios, file, PIO_EADIOS2ERR, __FILE__, __LINE__,
                               "Closing file (%s, ncid=%d) using ADIOS iotype failed. "
                               "adios2_remove_io: io not found and not removed",
                               pio_get_fname_from_file(file), ncid);
            }
        }

        for (int i = 0; i < file->num_dim_vars; i++)
        {
            if (file->dim_names[i] != NULL)
            {
                free(file->dim_names[i]);
                file->dim_names[i] = NULL;
            }
        }

        file->num_dim_vars = 0;

        for (int i = 0; i < file->num_vars; i++)
        {
            if (file->adios_vars[i].name != NULL)
            {
                free(file->adios_vars[i].name);
                file->adios_vars[i].name = NULL;
            }
            if (file->adios_vars[i].gdimids != NULL)
            {
                free(file->adios_vars[i].gdimids);
                file->adios_vars[i].gdimids = NULL;
            }
            file->adios_vars[i].adios_varid = NULL;
            file->adios_vars[i].decomp_varid = NULL;
            file->adios_vars[i].frame_varid = NULL;
            file->adios_vars[i].fillval_varid = NULL;

            if (file->adios_vars[i].fillval_buffer != NULL)
            {
                free(file->adios_vars[i].fillval_buffer);
                file->adios_vars[i].fillval_buffer = NULL;
                file->adios_vars[i].fillval_cnt = 0;
            }
            if (file->adios_vars[i].decomp_buffer != NULL)
            {
                free(file->adios_vars[i].decomp_buffer);
                file->adios_vars[i].decomp_buffer = NULL;
                file->adios_vars[i].decomp_cnt = 0;
            }
            if (file->adios_vars[i].frame_buffer != NULL)
            {
                free(file->adios_vars[i].frame_buffer);
                file->adios_vars[i].frame_buffer = NULL;
                file->adios_vars[i].frame_cnt = 0;
            }
            if (file->adios_vars[i].num_wb_buffer != NULL)
            {
                free(file->adios_vars[i].num_wb_buffer);
                file->adios_vars[i].num_wb_buffer = NULL;
                file->adios_vars[i].num_wb_cnt = 0;
            }
            if (file->adios_vars[i].interval_map != NULL)
            {
                for (int s = 0; s < file->adios_vars[i].interval_map->n_adios_steps; s++)
                    free(file->adios_vars[i].interval_map->map[s]);

                free(file->adios_vars[i].interval_map->map);
                free(file->adios_vars[i].interval_map);

                file->adios_vars[i].interval_map = NULL;
            }
        }

        file->num_vars = 0;

        /* Track attributes */
        for (int i = 0; i < file->num_attrs; i++)
        {
            if (file->adios_attrs[i].att_name != NULL)
            {
                free(file->adios_attrs[i].att_name);
                file->adios_attrs[i].att_name = NULL;
            }
        }

        file->num_attrs = 0;

        /* Block merging */
        if (file->block_myrank == 0)
        {
            if (file->block_array != NULL)
            {
                free(file->block_array);
                file->block_array = NULL;
                file->block_array_size = 0;
            }
            if (file->array_counts != NULL)
            {
                free(file->array_counts);
                file->array_counts = NULL;
                file->array_counts_size = 0;
            }
            if (file->array_disp != NULL)
            {
                free(file->array_disp);
                file->array_disp = NULL;
                file->array_disp_size = 0;
            }
            if (file->block_list != NULL)
            {
                free(file->block_list);
                file->block_list = NULL;
            }
        }

#ifdef _ADIOS_BP2NC_TEST /* Comment out for large scale run */
        if (file->mode & PIO_WRITE)
        {
#ifdef _PNETCDF
            char conv_iotype[] = "pnetcdf";
#else
            char conv_iotype[] = "netcdf";
#endif

            int rearr_type = PIO_REARR_SUBSET;

            /* Convert XXXX.nc.bp to XXXX.nc */
            len = strlen(file->filename);
            assert(len > 6 && len <= PIO_MAX_NAME);
            strncpy(outfilename, file->filename, len - 3);
            outfilename[len - 3] = '\0';
            LOG((1, "CONVERTING: %s", file->filename));
            MPI_Barrier(ios->union_comm);
            ierr = C_API_ConvertBPToNC(file->filename, outfilename, conv_iotype, rearr_type, ios->union_comm);
            MPI_Barrier(ios->union_comm);
            LOG((1, "DONE CONVERTING: %s", file->filename));
            if (ierr != PIO_NOERR)
            {
                return pio_err(ios, file, ierr, __FILE__, __LINE__,
                                "C_API_ConvertBPToNC(infile = %s, outfile = %s, piotype = %s) failed", file->filename, outfilename, conv_iotype);
            }
        }
#endif
        if (file->filename != NULL)
        {
            free(file->filename);
            file->filename = NULL;
        }

        return PIO_NOERR;
    }
#endif

    assert((file->iotype != PIO_IOTYPE_ADIOS) && (file->iotype != PIO_IOTYPE_ADIOSC));

    /* If this is an IO task, then call the netCDF function.
     * For HDF5/HDF5C files, the task that owns the actual I/O work may be an
     * async-write-thread-pool-owning rank rather than a sync I/O rank (see
     * file->uses_async_io); for every other iotype, behavior is unchanged
     * (sync I/O rank only). */
#ifdef _HDF5
    bool enter_io_proc_block = ((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C))
        ? SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)
        : ios->io_comm_info->is_sync_io_proc();
#else
    bool enter_io_proc_block = ios->io_comm_info->is_sync_io_proc();
#endif
    if (enter_io_proc_block)
    {
        switch (file->iotype)
        {
#ifdef _NETCDF4
        case PIO_IOTYPE_NETCDF4P:
        case PIO_IOTYPE_NETCDF4P_NCZARR:
            ierr = nc_close(file->fh);
            break;
        case PIO_IOTYPE_NETCDF4C:
#endif
#ifdef _NETCDF
        case PIO_IOTYPE_NETCDF:
            if (ios->io_comm_info->get_sync_io_comm_rank() == 0)
                ierr = nc_close(file->fh);
            break;
#endif
#ifdef _PNETCDF
        case PIO_IOTYPE_PNETCDF:
            if ((file->mode & PIO_WRITE)){
                ierr = ncmpi_buffer_detach(file->fh);
            }
            ierr = ncmpi_close(file->fh);
            break;
#endif
#ifdef _HDF5
        case PIO_IOTYPE_HDF5:
        case PIO_IOTYPE_HDF5C:
            ierr = spio_hdf5_close(ios, file);
            break;
#endif
        default:
            return pio_err(ios, file, PIO_EBADIOTYPE, __FILE__, __LINE__,
                            "Closing file (%s, ncid=%d) failed. Unsupported iotype (%d) specified", pio_get_fname_from_file(file), file->pio_ncid, file->iotype);
        }
    }

#if PIO_USE_ASYNC_WR_THREAD
    /* FIXME: Use the iosystem/file error handlers once error handlers are multi-threaded */
    ierr = spio_handle_err(NULL, file, PIO_RETURN_ERROR, ierr, __FILE__, __LINE__);
#else
    ierr = check_netcdf(NULL, file, ierr, __FILE__, __LINE__);
#endif

#ifdef _HDF5
    if (((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C)) &&
        !enter_io_proc_block)
    {
        /* spio_hdf5_close() (which releases these on the ranks that own
         * this file's I/O) never ran on this rank, but spio_hdf5_reopen()
         * runs on every rank unconditionally (see its call site in
         * pioc_support.cpp) and leaves each of these set - release them
         * here instead, mirroring spio_hdf5_close()'s own cleanup.
         * Without this, every non-owning rank leaked an HDF5 file id plus
         * one dataset id per dimension and per variable for every
         * reopened file, growing without bound across a run.
         *
         * Placement, deliberately, is BOTH before the
         * !PIO_USE_ASYNC_WR_THREAD quiescence barrier just below AND before
         * the "if(ierr != PIO_NOERR) return" after it:
         *
         *  - Before the barrier: on a non-owning rank the handle released
         *    here is the read-only probe H5Fopen() spio_hdf5_reopen() left
         *    behind, which holds a shared flock under HDF5 1.12. The
         *    barrier's whole purpose is to guarantee the file is fully
         *    quiescent before any rank proceeds to a subsequent reopen, so
         *    that handle must be gone before the barrier, not after it.
         *  - Before the ierr return: on this rank (!enter_io_proc_block)
         *    ierr is never assigned anything other than PIO_NOERR - it is
         *    only ever set inside the ADIOS block or the
         *    if(enter_io_proc_block) switch above, neither of which this
         *    rank executes - so the old placement was never actually
         *    ierr-gated in practice; this move does not fix a latent
         *    leak-on-error-path. It is still the right placement: nothing
         *    here is collective or depends on ierr - it only releases this
         *    rank's own HDF5 handles - so running it unconditionally ahead
         *    of the return is simply the natural position, independent of
         *    whatever ierr happens to hold.
         *
         * H5Iis_valid() rather than a comparison against H5I_INVALID_HID:
         * on a rank that never ran spio_hdf5_create()/spio_hdf5_reopen() at
         * all these fields are still the calloc'd 0, which is not
         * H5I_INVALID_HID (-1) but which H5Iis_valid() does correctly report
         * as invalid.
         *
         * The dims-array skip for a has_coord_var dim is load-bearing, not
         * an optimization: that entry aliases the coordinate variable's
         * vars-array entry (the same hid_t - see spio_hdf5_utils.cpp:891 and
         * spio_hdf5_reopen()), so closing both would be a double close.
         * Mirrors spio_hdf5_close()'s own loops. */
        for (int i = 0; i < file->hdf5_num_dims; i++)
        {
            if (!file->hdf5_dims[i].has_coord_var && H5Iis_valid(file->hdf5_dims[i].hdf5_dataset_id) > 0)
            {
                H5Dclose(file->hdf5_dims[i].hdf5_dataset_id);
            }
            file->hdf5_dims[i].hdf5_dataset_id = H5I_INVALID_HID;
        }

        for (int i = 0; i < file->hdf5_num_vars; i++)
        {
            if (H5Iis_valid(file->hdf5_vars[i].hdf5_dataset_id) > 0)
            {
                H5Dclose(file->hdf5_vars[i].hdf5_dataset_id);
            }
            file->hdf5_vars[i].hdf5_dataset_id = H5I_INVALID_HID;

            if ((file->hdf5_vars[i].nc_type == NC_CHAR) && H5Iis_valid(file->hdf5_vars[i].hdf5_type) > 0)
            {
                H5Tclose(file->hdf5_vars[i].hdf5_type);
                file->hdf5_vars[i].hdf5_type = H5I_INVALID_HID;
            }
        }

        if (H5Iis_valid(file->dxplid_coll) > 0) { H5Pclose(file->dxplid_coll); }
        file->dxplid_coll = H5I_INVALID_HID;

        if (H5Iis_valid(file->dxplid_indep) > 0) { H5Pclose(file->dxplid_indep); }
        file->dxplid_indep = H5I_INVALID_HID;

        if (H5Iis_valid(file->hdf5_file_id) > 0) { H5Fclose(file->hdf5_file_id); }
        file->hdf5_file_id = H5I_INVALID_HID;
    }
#endif

#if !PIO_USE_ASYNC_WR_THREAD
#ifdef _HDF5
    if ((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C))
    {
        /* A later native HDF5 reopen (spio_hdf5_reopen(), see
         * PIOc_openfile_retry_impl()) has every rank independently H5Fopen()
         * and H5Literate2() the file, relying on the file being quiescent
         * (fully closed and flushed) by the time that happens. When the
         * async write thread pool is enabled, spio_wait_on_async_lock_file()
         * gives a reopening rank that cross-process happens-before guarantee
         * by polling for this file's lock file to be removed. When it is
         * disabled (this build), file->uses_async_io is always false, so
         * spio_create_async_lock_file()/spio_remove_async_lock_file() are
         * unconditional no-ops and no such lock file ever exists - nothing
         * otherwise stops another rank's reopen from racing ahead of this
         * rank's close.
         *
         * In this (non-async-write-thread) build every rank reaches this
         * exact point synchronously and unconditionally - spio_hard_closefile()
         * is always called directly (never deferred to a background thread,
         * since the soft-close path above is only ever taken when
         * PIO_USE_ASYNC_WR_THREAD is enabled) - so a plain barrier here is
         * both safe (no rank skips or defers past this call) and sufficient:
         * it establishes the same happens-before relationship between this
         * (possibly file-owning) rank's completed close and every rank's
         * next open/reopen of the same file that the lock-file wait provides
         * in the async-write-thread build.
         *
         * Deliberately placed BEFORE the "if(ierr != PIO_NOERR) return" just
         * below, and run regardless of ierr. check_netcdf() above is called
         * with a NULL ios and does not broadcast, so on an I/O-proc-side
         * close failure only the I/O procs have a non-PIO_NOERR ierr: if the
         * barrier sat after that early return, those ranks would return
         * while every other rank blocked here forever. Every rank now
         * reaches the barrier exactly once whether the close succeeded or
         * failed, and the per-rank error return still happens afterwards.
         *
         * UNVERIFIED for the async-I/O-service / intercomm iosystem models,
         * where ios->my_comm is union_comm (shared by compute and I/O procs
         * with different roles) rather than comp_comm: this fix round only
         * confirms the barrier's correctness for the intracomm path the
         * comment above justifies. Redesigning it for the other models is
         * out of scope here.
         *
         * MPI_Barrier on MPI_COMM_NULL is undefined behavior, not a no-op,
         * and ios->my_comm is MPI_COMM_NULL on non-participating ranks in
         * some init paths (see pioc.cpp) - hence the guard. */
        if (ios->my_comm != MPI_COMM_NULL)
        {
            MPI_Barrier(ios->my_comm);
        }
    }
#endif
#endif

    if(ierr != PIO_NOERR){
        LOG((1, "nc*_close failed, ierr = %d", ierr));
        return pio_err(NULL, file, ierr, __FILE__, __LINE__,
                        "Closing file (%s, ncid=%d) failed. Underlying I/O library (iotype=%s) call failed", pio_get_fname_from_file(file), file->pio_ncid, pio_iotype_to_string(file->iotype));
    }

#ifdef _HDF5
    if ((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C))
    {
        /* Note: the non-owning-rank HDF5 handle release that used to sit
         * here now runs earlier in this function - before both the
         * quiescence barrier and the close-error return - see the long
         * comment there for why. */
        for (int i = 0; i < file->hdf5_num_dims; i++)
        {
            free(file->hdf5_dims[i].name);
            file->hdf5_dims[i].name = NULL;
        }

        file->hdf5_num_dims = 0;

        for (int i = 0; i < file->hdf5_num_vars; i++)
        {
            free(file->hdf5_vars[i].name);
            file->hdf5_vars[i].name = NULL;

            free(file->hdf5_vars[i].alt_name);
            file->hdf5_vars[i].alt_name = NULL;

            free(file->hdf5_vars[i].hdf5_dimids);
            file->hdf5_vars[i].hdf5_dimids = NULL;
        }

        file->hdf5_num_vars = 0;

        for (int i = 0; i < file->hdf5_num_attrs; i++)
        {
            if (file->hdf5_attrs[i].att_name != NULL)
            {
                free(file->hdf5_attrs[i].att_name);
                file->hdf5_attrs[i].att_name = NULL;
            }
        }

        file->hdf5_num_attrs = 0;
        file->hdf5_num_gattrs = 0;

        /* Remove the cross-comm async-write lock file (if any) for this file,
         * now that its HDF5 close (spio_hdf5_close() above) has completed and
         * returned success - see spio_remove_async_lock_file()'s own gating
         * (file->uses_async_io, async I/O root rank only) just above in this
         * file. */
        spio_remove_async_lock_file(ios, file);

        /* Note: the PIO_USE_ASYNC_WR_THREAD=OFF quiescence barrier that used
         * to sit here now runs earlier in this function, before the
         * close-error return - see the long comment there for why. In this
         * build spio_remove_async_lock_file() above is an unconditional
         * no-op, so moving the barrier ahead of it changes no ordering that
         * anything observes. */
    }
#endif

    file->is_hard_closed = true;

    return PIO_NOERR;
}

/* "Soft close" the file
 * The function assumes that only writes are pending on this file
 * @param ios: Pointer to the iosystem_desc
 * @param file: Pointer to the file_desc for the file
 * @returns PIO_NOERR for success, a pio error code otherwise
 */
int spio_soft_closefile(iosystem_desc_t *ios, file_desc_t *file)
{
  /* Only ever called (from PIOc_closefile_impl()) for HDF5/HDF5C files, by
   * whichever proc owns this file's I/O (the async-owning proc in a disjoint
   * sync/async-procs topology, the sync I/O proc otherwise) - see
   * is_file_owning_io_proc(). */
#ifdef _HDF5
  assert(ios && file && SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));
#else
  assert(ios && file && ios->io_comm_info->is_sync_io_proc());
#endif
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + file->fname);

#if PIO_USE_ASYNC_WR_THREAD
  return pio_iosys_async_file_close_op_add(file);
#else
  assert(0);
#endif
}

/**
 * Close a file previously opened with PIO.
 *
 * @param ncid: the file pointer
 * @returns PIO_NOERR for success, error code otherwise.
 */
int PIOc_closefile_impl(int ncid)
{
    iosystem_desc_t *ios;  /* Pointer to io system information. */
    file_desc_t *file = NULL;     /* Pointer to file information. */
    int ierr = PIO_NOERR;  /* Return code from function calls. */

    LOG((1, "PIOc_closefile ncid = %d", ncid));

    /* Find the info about this file. */
    if((ierr = pio_get_file(ncid, &file))){
      return pio_err(NULL, NULL, ierr, __FILE__, __LINE__,
                      "Closing file failed. Invalid file id (ncid=%d) provided", ncid);
    }
    assert(file);
    ios = file->iosystem;
    assert(ios);

    if((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC)){
      if(file->mode & PIO_WRITE){
        GPTLstart("PIO:write_total_adios");
#ifndef _ADIOS_BP2NC_TEST
        GPTLstart("PIO:write_total");
#endif
      }
    }
    else{
      if(file->mode & PIO_WRITE){
        GPTLstart("PIO:PIOc_closefile_write_mode");
        GPTLstart("PIO:write_total");
      }
    }

    /* Sync changes before closing on all tasks if async is not in
     * use, but only on non-IO tasks if async is in use. */
    if(!ios->async || !ios->io_comm_info->is_sync_io_proc()){
      if(file->mode & PIO_WRITE){
        sync_file(ncid);
      }
    }

    if((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC)){
#ifndef _ADIOS_BP2NC_TEST
      if(file->mode & PIO_WRITE){
        spio_ltimer_start(ios->io_fstats->wr_timer_name);
        spio_ltimer_start(file->io_fstats->wr_timer_name);
      }
      spio_ltimer_start(ios->io_fstats->tot_timer_name);
      spio_ltimer_start(file->io_fstats->tot_timer_name);
#endif
    }
    else{
      if(file->mode & PIO_WRITE){
        spio_ltimer_start(ios->io_fstats->wr_timer_name);
        spio_ltimer_start(file->io_fstats->wr_timer_name);
      }
      spio_ltimer_start(ios->io_fstats->tot_timer_name);
      spio_ltimer_start(file->io_fstats->tot_timer_name);
    }

    /* If async is in use and this is a comp tasks, then the compmaster
     * sends a msg to the pio_msg_handler running on the IO master and
     * waiting for a message. Then broadcast the ncid over the intercomm
     * to the IO tasks. */
    if(ios->async){
      int msg = PIO_MSG_CLOSE_FILE;

      PIO_SEND_ASYNC_MSG(ios, msg, &ierr, ncid);
      if(ierr != PIO_NOERR){
        if((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC)){
          if(file->mode & PIO_WRITE){ GPTLstop("PIO:write_total_adios"); }

#ifndef _ADIOS_BP2NC_TEST
          if(file->mode & PIO_WRITE){
            GPTLstop("PIO:write_total");
            spio_ltimer_stop(ios->io_fstats->wr_timer_name);
            spio_ltimer_stop(file->io_fstats->wr_timer_name);
          }
          spio_ltimer_stop(ios->io_fstats->tot_timer_name);
          spio_ltimer_stop(file->io_fstats->tot_timer_name);
#endif
        }
        else{
          if(file->mode & PIO_WRITE){
            GPTLstop("PIO:PIOc_closefile_write_mode");
            GPTLstop("PIO:write_total");
            spio_ltimer_stop(ios->io_fstats->wr_timer_name);
            spio_ltimer_stop(file->io_fstats->wr_timer_name);
          }
          spio_ltimer_stop(ios->io_fstats->tot_timer_name);
          spio_ltimer_stop(file->io_fstats->tot_timer_name);
        }
        return pio_err(ios, file, ierr, __FILE__, __LINE__,
                        "Closing file (%s, ncid=%d) failed. Error sending async msg PIO_MSG_CLOSE_FILE", pio_get_fname_from_file(file), ncid);
      }
    }

    bool soft_close = false;
#if PIO_USE_ASYNC_WR_THREAD
    /* A read-only file never has pending async ops to drain (only writes are
     * ever queued to the thread pool), so it must take the synchronous hard
     * close below regardless of iotype - see spio_wait_on_hard_close(), which
     * skips waiting entirely for !(file->mode & PIO_WRITE) files and would
     * otherwise race pio_free_file() against this file's soft-close op still
     * running on the thread pool. */
    if(((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C)) &&
       (file->mode & PIO_WRITE)){
      /* Soft-close (defer the close via the async write thread pool until
       * this file's pending async ops drain) must be decided by whichever
       * proc actually owns/queues this file's async ops - the async-owning
       * proc in a disjoint sync/async-procs topology, the sync I/O proc
       * otherwise - not unconditionally the sync I/O proc. See
       * is_file_owning_io_proc(). */
#ifdef _HDF5
      if(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
        soft_close = true;
      }
#else
      if(ios->io_comm_info->is_sync_io_proc()){
        soft_close = true;
      }
#endif
      /* To wait on all hdf5 async ops before a "hard close" (for debugging)
        ierr = spio_wait_all_hdf5_async_ops(ios->iosysid);
      */
    }
#endif

    if(soft_close){
      ierr = spio_soft_closefile(ios, file);
    }
    else{
      ierr = spio_hard_closefile(ios, file, false);
    }

    if((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC)){
      if (file->mode & PIO_WRITE) { GPTLstop("PIO:write_total_adios"); }

    #ifndef _ADIOS_BP2NC_TEST
      if(file->mode & PIO_WRITE){
        GPTLstop("PIO:write_total");
        spio_ltimer_stop(ios->io_fstats->wr_timer_name);
        spio_ltimer_stop(file->io_fstats->wr_timer_name);
      }
      spio_ltimer_stop(ios->io_fstats->tot_timer_name);
      spio_ltimer_stop(file->io_fstats->tot_timer_name);
    #endif
    }
    else{
      if(file->mode & PIO_WRITE) {
        GPTLstop("PIO:PIOc_closefile_write_mode");
        GPTLstop("PIO:write_total");
        spio_ltimer_stop(ios->io_fstats->wr_timer_name);
        spio_ltimer_stop(file->io_fstats->wr_timer_name);
      }
      spio_ltimer_stop(ios->io_fstats->tot_timer_name);
      spio_ltimer_stop(file->io_fstats->tot_timer_name);
    }

    /* FIXME: How to account for async case ? */
    spio_write_file_io_summary(file);

#if PIO_USE_ASYNC_WR_THREAD
    if((file->iotype != PIO_IOTYPE_HDF5) && (file->iotype != PIO_IOTYPE_HDF5C)){
      pio_delete_file_from_list(ncid);
    }
#else
    pio_delete_file_from_list(ncid);
#endif

    return ierr;
}

/**
 * Delete a file.
 *
 * @param iosysid a pio system handle.
 * @param filename a filename.
 * @returns PIO_NOERR for success, error code otherwise.
 */
int PIOc_deletefile_impl(int iosysid, const char *filename)
{
    iosystem_desc_t *ios;  /* Pointer to io system information. */
    int ierr = PIO_NOERR;  /* Return code from function calls. */
    int mpierr = MPI_SUCCESS;  /* Return code from MPI function codes. */
     int msg = PIO_MSG_DELETE_FILE;
    size_t len;

    LOG((1, "PIOc_deletefile iosysid = %d filename = %s", iosysid, filename));

    /* Get the IO system info from the id. */
    if (!(ios = pio_get_iosystem_from_id(iosysid)))
    {
        return pio_err(NULL, NULL, PIO_EBADID, __FILE__, __LINE__,
                        "Deleting file (%s) failed. Invalid I/O system id (iosysid=%d) specified.", (filename) ? filename : "NULL", iosysid);
    }

    assert(ios);
    spio_ltimer_start(ios->io_fstats->tot_timer_name);

    /* If async is in use, send message to IO master task. */
    if (ios->async)
    {
        len = strlen(filename) + 1;

        PIO_SEND_ASYNC_MSG(ios, msg, &ierr, len, filename);
        if(ierr != PIO_NOERR)
        {
            spio_ltimer_stop(ios->io_fstats->tot_timer_name);
            return pio_err(ios, NULL, ierr, __FILE__, __LINE__,
                        "Deleting file (%s) failed. Sending async message, PIO_MSG_DELETE_FILE, failed", (filename) ? filename : "NULL");
        }
    }

#if PIO_USE_ASYNC_WR_THREAD
    ierr = spio_close_soft_closed_file(filename);
    if(ierr != PIO_NOERR){
      return pio_err(ios, NULL, PIO_ENOMEM, __FILE__, __LINE__,
                      "Deleting file (%s) failed. Error closing previous soft closed file", filename);
    }
#endif

    /* If this is an IO task, then call the netCDF function. The
     * barriers are needed to assure that no task is trying to operate
     * on the file while it is being deleted. IOTYPE is not known, but
     * nc_delete() will delete any type of file. */
    mpierr = MPI_Barrier(ios->union_comm);
    if (ios->io_comm_info->is_sync_io_proc())
    {
        if (!mpierr && ios->io_comm_info->get_sync_io_comm_rank() == 0)
        {
            struct stat sd;
#ifdef _ADIOS2
            /* Append ".bp" to filename for the corresponding ADIOS BP filename */
            static const char adios_bp_filename_extn[] = ".bp";
            size_t adios_bp_filename_len = strlen(filename) + sizeof(adios_bp_filename_extn) + 1;
            char *adios_bp_filename = (char *) calloc(adios_bp_filename_len, sizeof(char));
            if (adios_bp_filename == NULL)
            {
                spio_ltimer_stop(ios->io_fstats->tot_timer_name);
                return pio_err(ios, NULL, PIO_ENOMEM, __FILE__, __LINE__,
                            "Deleting file (%s) failed. Allocating memory for adios filename failed", (filename) ? filename : "NULL");
            }
            snprintf(adios_bp_filename, adios_bp_filename_len, "%s%s", filename, adios_bp_filename_extn);

            if (0 == stat(adios_bp_filename, &sd))
            {
                spio_remove_directory(adios_bp_filename);
            }

            free(adios_bp_filename);
#endif

            int ret = stat(filename, &sd);
            if ((ret == 0) && S_ISDIR(sd.st_mode))
            {
                /* Delete the directory pointed to by filename (e.g. NCZarr files) */
                spio_remove_directory(filename);
            }
            else
            {
                /* Delete the file (for ADIOS BP files, delete the symlink file).
                    Ignore stat errors (dangling symlinks etc) and force unlink
                */
                ierr = unlink(filename);
            }
        }

    }
    mpierr = MPI_Barrier(ios->union_comm);
    LOG((2, "PIOc_deletefile ierr = %d", ierr));

    ierr = check_netcdf(ios, NULL, ierr, __FILE__, __LINE__);
    if(ierr != PIO_NOERR){
        spio_ltimer_stop(ios->io_fstats->tot_timer_name);
        return pio_err(ios, NULL, ierr, __FILE__, __LINE__,
                    "Deleting file (%s) failed. Internal I/O library call failed.", (filename) ? filename : "NULL");
    }

    spio_ltimer_stop(ios->io_fstats->tot_timer_name);
    return ierr;
}

/**
 * PIO interface to nc_sync This routine is called collectively by all
 * tasks in the communicator ios.union_comm.
 *
 * Refer to the <A
 * HREF="http://www.unidata.ucar.edu/software/netcdf/docs/modules.html"
 * target="_blank"> netcdf </A> documentation.
 *
 * @param ncid the ncid of the file to sync.
 * @returns PIO_NOERR for success, error code otherwise.
 */
int PIOc_sync_impl(int ncid)
{
    file_desc_t *file = NULL;     /* Pointer to file information. */
    int ierr = PIO_NOERR;  /* Return code from function calls. */

    LOG((1, "PIOc_sync ncid = %d", ncid));

    /* Get the file info from the ncid. */
    if ((ierr = pio_get_file(ncid, &file)))
    {
        return pio_err(NULL, NULL, ierr, __FILE__, __LINE__,
                        "Syncing file (ncid=%d) failed. Invalid file id. Unable to find internal structure associated with the file id", ncid);
    }
    assert(file);

    /* Drain any async write ops still pending on this file before syncing it
     * to disk. Without this a PIOc_write_darray() dispatched to the async
     * write thread pool can still be in flight here, so a subsequent
     * PIOc_read_darray() (or any other reader) on the same file could observe
     * stale/not-yet-written data. Only the proc that owns async write ops for
     * this file (the async-owning proc for HDF5/HDF5C files in a disjoint
     * sync/async-procs topology, the sync I/O proc otherwise - see
     * is_file_owning_io_proc()) ever has pending async ops on it, so this is
     * a no-op everywhere else.
     *
     * PIO_USE_ASYNC_WR_REARR note: this gate is not widened for the async
     * CONTIG rearrange+write op - see the matching note above
     * spio_hard_closefile()'s identical gate (pio_file.cpp) for why
     * is_file_owning_io_proc() already coincides exactly with the set of
     * ranks (Contig_rearr::is_agg_root()) that can ever queue that op. */
#ifdef _HDF5
    bool sync_wait_for_pend_ops = file->iosystem && file->iosystem->io_comm_info &&
        (((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C))
             ? SPIO_Util::Iosys_Util::is_file_owning_io_proc(file->iosystem, file)
             : file->iosystem->io_comm_info->is_sync_io_proc());
#else
    bool sync_wait_for_pend_ops = file->iosystem && file->iosystem->io_comm_info &&
        file->iosystem->io_comm_info->is_sync_io_proc();
#endif
    if (sync_wait_for_pend_ops)
    {
        if (spio_wait_file_async_pend_ops(file) != PIO_NOERR)
        {
            PIOc_warn(file->iosystem->iosysid, ncid, __FILE__, __LINE__,
              "Timed out waiting for pending asynchronous operations on this file to complete before syncing it. "
              "Continuing with the sync - data written by those operations may not be included");
        }
    }

    if (file->mode & PIO_WRITE)
    {
        GPTLstart("PIO:write_total");
        if ((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC))
            GPTLstart("PIO:write_total_adios");
    }

    ierr = sync_file(ncid);

    if (file->mode & PIO_WRITE)
    {
        GPTLstop("PIO:write_total");
        if ((file->iotype == PIO_IOTYPE_ADIOS) || (file->iotype == PIO_IOTYPE_ADIOSC))
            GPTLstop("PIO:write_total_adios");
    }

    /* Drain again, after sync_file(). sync_file() calls flush_buffer(),
     * which calls PIOc_write_darray_multi() for any buffered darrays -
     * under PIO_USE_ASYNC_WR_REARR + PIO_USE_ASYNC_WR_THREAD this QUEUES
     * NEW async rearrange+write (or plain write) ops, which the drain
     * above - taken before sync_file() ran - cannot have waited for. A
     * PIOc_sync() call is required (by this library's own documented
     * contract - see AGENTS.md/SCORPIO docs: applications must call
     * PIOc_sync() before reading data written by a prior write call) to
     * force all of a file's writes to be on disk when it returns, so this
     * second drain is load-bearing, not optional: without it, data
     * buffered by sync_file()'s own flush could still be queued when
     * PIOc_sync() returns. Same gate as above - see the note above it for
     * why it is already the exact right rank set and needs no widening. */
    if (sync_wait_for_pend_ops)
    {
        if (spio_wait_file_async_pend_ops(file) != PIO_NOERR)
        {
            PIOc_warn(file->iosystem->iosysid, ncid, __FILE__, __LINE__,
              "Timed out waiting for pending asynchronous operations (queued by this sync's own "
              "buffer flush) on this file to complete before returning from the sync. "
              "Continuing - data written by those operations may not be included");
        }
    }

    return ierr;
}
