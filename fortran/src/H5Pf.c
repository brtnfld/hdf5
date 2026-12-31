/****h* H5Pf/H5Pf
 * PURPOSE
 *  This file contains C stubs for H5P Fortran APIs
 *
 * COPYRIGHT
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 * Copyright by The HDF Group.                                               *
 * All rights reserved.                                                      *
 *                                                                           *
 * This file is part of HDF5.  The full HDF5 copyright notice, including     *
 * terms governing use, modification, and redistribution, is contained in    *
 * the LICENSE file, which can be found at the root of the source code       *
 * distribution tree, or in https://www.hdfgroup.org/licenses.               *
 * If you do not have access to either file, you may request a copy from     *
 * help@hdfgroup.org.                                                        *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 *
 ******
 */

#include "H5f90.h"
#include "H5Eprivate.h"
#include "H5public.h"

#ifdef H5_HAVE_PARALLEL

#include <mpi.h>
/* Support for C to Fortran translation in MPI */
#ifndef H5_HAVE_MPI_MULTI_LANG_Comm
#define MPI_Comm_c2f(comm) (int_f)(comm)
#define MPI_Comm_f2c(comm) (MPI_Comm)(comm)
#endif /*MPI Comm*/

#ifndef H5_HAVE_MPI_MULTI_LANG_Info
#define MPI_Info_c2f(info) (int_f)(info)
#define MPI_Info_f2c(info) (MPI_Info)(info)
#endif /*MPI Info*/

#endif /*H5_HAVE_PARALLEL*/

/****if* H5Pf/h5pset_external_c
 * NAME
 *  h5pset_external_c
 * PURPOSE
 *  Call H5Pset_external to add an external file to the
 *  list of external files.
 * INPUTS
 *  prp_id  - property list identifier
 *  name    - Name of an external file
 *  namelen - length of name
 *  offset  - Offset, in bytes, from the beginning of the file
 *  to the location in the file where the data starts.
 *  bytes   - Number of bytes reserved in the file for the data.
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */
int_f
h5pset_external_c(hid_t_f *prp_id, _fcd name, int_f *namelen, off_t_f *offset, hsize_t_f *bytes)
/******/
{
    int     ret_value = -1;
    hid_t   c_prp_id;
    herr_t  ret;
    hsize_t c_bytes;
    char   *c_name;
    size_t  c_namelen = (size_t)*namelen;
    off_t   c_offset;
    c_bytes  = (hsize_t)*bytes;
    c_offset = (off_t)*offset;

    c_name = (char *)HD5f2cstring(name, c_namelen);
    if (c_name == NULL)
        return ret_value;

    /*
     * Call H5Pset_external function.
     */
    c_prp_id = (hid_t)*prp_id;
    ret      = H5Pset_external(c_prp_id, c_name, c_offset, c_bytes);

    if (ret < 0)
        goto DONE;
    ret_value = 0;

DONE:
    free(c_name);
    return ret_value;
}

/****if* H5Pf/h5pget_external_c
 * NAME
 *  h5pget_external_c
 * PURPOSE
 *  Call H5Pget_external to get nformation about an external file.
 * INPUTS
 *  prp_id - property list identifier
 *  name_size - length of name
 *  idx - External file index.
 * OUTPUT
 *  name - Name of an external file
 *  offset - Offset, in bytes, from the beginning of the file
 *  to the location in the file where the data starts.
 *  bytes - Number of bytes reserved in the file for the data.
 * RETURNS
 *  on success, -1 on failure
 * SOURCE
 */
int_f
h5pget_external_c(hid_t_f *prp_id, int_f *idx, size_t_f *name_size, _fcd name, off_t_f *offset,
                  hsize_t_f *bytes)
/******/
{
    int      ret_value = -1;
    hid_t    c_prp_id;
    unsigned c_idx;
    herr_t   status;
    size_t   c_namelen;
    char    *c_name = NULL;
    HDoff_t  c_offset;
    hsize_t  size;

    c_namelen = (size_t)*name_size;
    /*
     * Allocate memory to store the name of the external file.
     */
    if (c_namelen)
        c_name = (char *)malloc(c_namelen + 1);
    if (c_name == NULL)
        return ret_value;

    /*
     * Call H5Pget_external function.
     */
    c_prp_id = (hid_t)*prp_id;
    c_idx    = (unsigned)*idx;
    status   = H5Pget_external(c_prp_id, c_idx, c_namelen + 1, c_name, &c_offset, &size);

    if (status < 0)
        goto DONE;

    *offset = (off_t_f)c_offset;
    *bytes  = (hsize_t_f)size;
    /* Note: if the size of the fortran buffer is larger then the returned string
     *       from the function then we need to give HD5packFstring the fortran buffer size so
     *       that it fills the remaining unused characters with blanks. MSB
     */
    HD5packFstring(c_name, _fcdtocp(name), c_namelen);
    ret_value = 0;

DONE:
    free(c_name);
    return ret_value;
}

/****if* H5Pf/h5pset_fapl_multi_c
 * NAME
 *  h5pset_fapl_multi_c
 * PURPOSE
 *  Call H5Pset_fapl_multi to set multi file driver
 * INPUTS
 *  prp_id - file_creation property list identifier
 *  mem_map - memory mapping array
 *  memb_fapl - property list for each memory usage type
 *  memb_name - array with members names
 *  len - array with the length of each name
 *  lenmax - length of the name a sdeclared in Fortran
 *  flag - flag allowing partila access when one of the files is missing
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */

int_f
/*
 * h5pset_fapl_multi_c(hid_t_f *prp_id , int_f *memb_map, hid_t_f *memb_fapl, _fcd memb_name,
 * int_f *len, int_f *lenmax, haddr_t_f *memb_addr, int_f *flag)
 */
h5pset_fapl_multi_c(hid_t_f *prp_id, int_f *memb_map, hid_t_f *memb_fapl, _fcd memb_name, int_f *len,
                    int_f *lenmax, real_f *memb_addr, int_f *flag)
/******/
{
    int_f       ret_value = -1;
    hid_t       c_prp_id;
    H5FD_mem_t  c_memb_map[H5FD_MEM_NTYPES];
    hid_t       c_memb_fapl[H5FD_MEM_NTYPES];
    char       *c_memb_name[H5FD_MEM_NTYPES];
    haddr_t     c_memb_addr[H5FD_MEM_NTYPES];
    bool        relax;
    herr_t      status;
    char       *tmp, *tmp_p, *tmp_pp;
    int         i;
    int         c_lenmax;
    long double tmp_max_addr;
    c_lenmax = (int)*lenmax;
    relax    = (bool)*flag;
    /*
     *  Check that we got correct values from Fortran for memb_addr array
     */
    for (i = 0; i < H5FD_MEM_NTYPES; i++) {
        if (memb_addr[i] >= (real_f)1.0)
            return ret_value;
    }
    /*
     *  Take care of names array
     */

    tmp = (char *)HD5f2cstring(memb_name, (size_t)c_lenmax * (H5FD_MEM_NTYPES));
    if (tmp == NULL)
        return ret_value;
    tmp_p = tmp;
    for (i = 0; i < H5FD_MEM_NTYPES; i++) {
        c_memb_name[i] = (char *)malloc((size_t)len[i] + 1);
        memcpy(c_memb_name[i], tmp_p, (size_t)len[i]);
        tmp_pp         = c_memb_name[i];
        tmp_pp[len[i]] = '\0';
        tmp_p          = tmp_p + c_lenmax;
    }
    /*
     *  Take care of other arguments
     */
    tmp_max_addr = (long double)(HADDR_MAX);
    c_prp_id     = (hid_t)*prp_id;
    for (i = 0; i < H5FD_MEM_NTYPES; i++) {
        c_memb_map[i]  = (H5FD_mem_t)memb_map[i];
        c_memb_fapl[i] = (hid_t)memb_fapl[i];
        if (memb_addr[i] < 0)
            c_memb_addr[i] = HADDR_UNDEF;
        else
            c_memb_addr[i] = (haddr_t)(((float)memb_addr[i]) * (tmp_max_addr));
    }
    /*
     *  Call  H5Pset_fapl_multi function
     */

    status = H5Pset_fapl_multi(c_prp_id, c_memb_map, c_memb_fapl, (const char *const *)c_memb_name,
                               c_memb_addr, relax);
    if (status < 0)
        goto DONE;
    ret_value = 0;

DONE:
    free(tmp);
    for (i = 0; i < H5FD_MEM_NTYPES; i++)
        free(c_memb_name[i]);
    return ret_value;
}

/****if* H5Pf/h5pget_fapl_multi_c
 * NAME
 *  h5pget_fapl_multi_c
 * PURPOSE
 *  Call H5Pget_fapl_multi to set multi file driver
 * INPUTS
 *  prp_id - file_creation property list identifier
 *  lenmax - length of the name a sdeclared in Fortran
 * OUTPUTS
 *  memb_map - memory mapping array
 *  memb_fapl - property list for each memory usage type
 *  memb_name - array with members names
 *  len - array with the length of each name
 *  flag - flag allowing partila access when one of the files is missing
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */

int_f
h5pget_fapl_multi_c(hid_t_f *prp_id, int_f *memb_map, hid_t_f *memb_fapl, _fcd memb_name, int_f *len,
                    int_f *lenmax, real_f *memb_addr, int_f *flag, int_f *maxlen_out)
/******/
{
    int_f      ret_value = -1;
    hid_t      c_prp_id;
    H5FD_mem_t c_memb_map[H5FD_MEM_NTYPES];
    hid_t      c_memb_fapl[H5FD_MEM_NTYPES];
    char      *c_memb_name[H5FD_MEM_NTYPES];
    haddr_t    c_memb_addr[H5FD_MEM_NTYPES];
    bool       relax;
    herr_t     status;
    char      *tmp, *tmp_p;
    int        i;
    size_t     c_lenmax;
    size_t     length = 0;
    c_lenmax          = (size_t)*lenmax;

    c_prp_id = (hid_t)*prp_id;
    /*
     *  Call  H5Pget_fapl_multi function
     */

    status = H5Pget_fapl_multi(c_prp_id, c_memb_map, c_memb_fapl, c_memb_name, c_memb_addr, &relax);
    if (status < 0)
        return ret_value;

    /*
     *  Take care of names array
     */
    tmp   = (char *)malloc(c_lenmax * H5FD_MEM_NTYPES + 1);
    tmp_p = tmp;
    memset(tmp, ' ', c_lenmax * H5FD_MEM_NTYPES);
    tmp[c_lenmax * H5FD_MEM_NTYPES] = '\0';
    for (i = 0; i < H5FD_MEM_NTYPES; i++) {
        /* Members that are not in use have no name */
        size_t name_len = c_memb_name[i] ? strlen(c_memb_name[i]) : 0;

        if (name_len > 0)
            memcpy(tmp_p, c_memb_name[i], name_len < c_lenmax ? name_len : c_lenmax);
        len[i] = (int_f)name_len;
        length = H5_MAX(length, name_len);
        tmp_p  = tmp_p + c_lenmax;
    }
    HD5packFstring(tmp, _fcdtocp(memb_name), (size_t)(c_lenmax * H5FD_MEM_NTYPES));

    /*
     *  Take care of other arguments
     */

    for (i = 0; i < H5FD_MEM_NTYPES; i++) {
        memb_map[i]  = (int_f)c_memb_map[i];
        memb_fapl[i] = (hid_t_f)c_memb_fapl[i];
        if (c_memb_addr[i] == HADDR_UNDEF)
            memb_addr[i] = -1;
        else
            memb_addr[i] = (real_f)((long double)c_memb_addr[i] / (long double)HADDR_MAX);
    }
    *flag       = (int_f)relax;
    *maxlen_out = (int_f)length;
    ret_value   = 0;
    free(tmp);
    for (i = 0; i < H5FD_MEM_NTYPES; i++)
        free(c_memb_name[i]);
    return ret_value;
}

#ifdef H5_HAVE_PARALLEL
/****if* H5Pf/h5pset_fapl_mpio_c
 * NAME
 *  h5pset_fapl_mpio_c
 * PURPOSE
 *  Call H5Pset_fapl_mpio to set mode for parallel I/O and the user
 *  supplied communicator and info object
 * INPUTS
 *  prp_id - property list identifier
 *  comm   - MPI communicator
 *  info   - MPI info object
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */
int_f
h5pset_fapl_mpio_c(hid_t_f *prp_id, void *comm, void *info)
/******/
{
    int      ret_value = -1;
    hid_t    c_prp_id;
    herr_t   ret;
    MPI_Comm c_comm;
    MPI_Info c_info;
    c_comm = MPI_Comm_f2c(*((MPI_Fint *)comm));
    c_info = MPI_Info_f2c(*((MPI_Fint *)info));

    /*
     * Call H5Pset_mpi function.
     */
    c_prp_id = *prp_id;
    ret      = H5Pset_fapl_mpio(c_prp_id, c_comm, c_info);
    if (ret < 0)
        return ret_value;
    ret_value = 0;
    return ret_value;
}
/****if* H5Pf/h5pget_fapl_mpio_c
 * NAME
 *  h5pget_fapl_mpio_c
 * PURPOSE
 *  Call H5Pget_fapl_mpio to retrieve communicator and info object
 * INPUTS
 *  prp_id - property list identifier
 *  comm   - buffer to return MPI communicator
 *  info   - buffer to return MPI info object
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */
int_f
h5pget_fapl_mpio_c(hid_t_f *prp_id, int *comm, int *info)
/******/
{
    int      ret_value = -1;
    hid_t    c_prp_id;
    herr_t   ret;
    MPI_Comm c_comm;
    MPI_Info c_info;

    /*
     * Call H5Pget_mpi function.
     */
    c_prp_id = *prp_id;
    ret      = H5Pget_fapl_mpio(c_prp_id, &c_comm, &c_info);
    if (ret < 0)
        return ret_value;
    *comm     = (int)MPI_Comm_c2f(c_comm);
    *info     = (int)MPI_Info_c2f(c_info);
    ret_value = 0;
    return ret_value;
}

/****if* H5Pf/h5pset_mpi_params_c
 * NAME
 *  h5pset_mpi_params_c
 * PURPOSE
 *  Set the MPI communicator and info.
 * INPUTS
 *  prp_id - property list identifier
 *  comm   - MPI communicator
 *  info   - MPI info object
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */
int_f
h5pset_mpi_params_c(hid_t_f *prp_id, void *comm, void *info)
/******/
{
    int      ret_value = -1;
    hid_t    c_prp_id;
    herr_t   ret;
    MPI_Comm c_comm;
    MPI_Info c_info;
    c_comm = MPI_Comm_f2c(*((MPI_Fint *)comm));
    c_info = MPI_Info_f2c(*((MPI_Fint *)info));

    /*
     * Call H5Pset_mpi_params.
     */
    c_prp_id = *prp_id;
    ret      = H5Pset_mpi_params(c_prp_id, c_comm, c_info);
    if (ret < 0)
        return ret_value;
    ret_value = 0;
    return ret_value;
}

/****if* H5Pf/h5pget_mpi_params_c
 * NAME
 *  h5pget_mpi_params_c
 * PURPOSE
 *  Get the MPI communicator and info.
 * INPUTS
 *  prp_id - property list identifier
 *  comm   - MPI communicator
 *  info   - MPI info object
 * RETURNS
 *  0 on success, -1 on failure
 * SOURCE
 */
int_f
h5pget_mpi_params_c(hid_t_f *prp_id, int *comm, int *info)
/******/
{
    int      ret_value = -1;
    hid_t    c_prp_id;
    herr_t   ret;
    MPI_Comm c_comm;
    MPI_Info c_info;

    /*
     * Call H5Pget_mpi_params function.
     */
    c_prp_id = *prp_id;
    ret      = H5Pget_mpi_params(c_prp_id, &c_comm, &c_info);
    if (ret < 0)
        return ret_value;
    *comm     = (int)MPI_Comm_c2f(c_comm);
    *info     = (int)MPI_Info_c2f(c_info);
    ret_value = 0;
    return ret_value;
}
#endif /*H5_HAVE_PARALLEL*/
