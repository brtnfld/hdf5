/* * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * *
 * Copyright by The HDF Group.                                               *
 * All rights reserved.                                                      *
 *                                                                           *
 * This file is part of HDF5.  The full HDF5 copyright notice, including     *
 * terms governing use, modification, and redistribution, is contained in    *
 * the LICENSE file, which can be found at the root of the source code       *
 * distribution tree, or in https://www.hdfgroup.org/licenses.               *
 * If you do not have access to either file, you may request a copy from     *
 * help@hdfgroup.org.                                                        *
 * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * * */

#ifndef H5f90proto_H
#define H5f90proto_H

#include "H5public.h"
#include "H5f90.h"

H5FC_DLL char *HD5f2cstring(_fcd fdesc, size_t len);
H5FC_DLL void  HD5packFstring(char *src, char *dest, size_t len);

/*
 * Functions from H5Pf.c
 */
#ifdef NO_SUCH_F90_FUNCTION
#endif
#ifdef NO_SUCH_F90_FUNCTION
#endif
#ifdef NO_SUCH_F90_FUNCTION
#endif
H5FC_DLL int_f h5pset_external_c(hid_t_f *prp_id, _fcd name, int_f *namelen, off_t_f *offset,
                                 hsize_t_f *bytes);
H5FC_DLL int_f h5pget_external_c(hid_t_f *prp_id, int_f *idx, size_t_f *name_size, _fcd name, off_t_f *offset,
                                 hsize_t_f *bytes);
H5FC_DLL int_f h5pget_fapl_multi_c(hid_t_f *prp_id, int_f *mem_map, hid_t_f *memb_fapl, _fcd memb_name,
                                   int_f *len, int_f *lenmax, real_f *memb_addr, int_f *flag,
                                   int_f *maxlen_out);
H5FC_DLL int_f h5pset_fapl_multi_c(hid_t_f *prp_id, int_f *mem_map, hid_t_f *memb_fapl, _fcd memb_name,
                                   int_f *len, int_f *lenmax, real_f *memb_addr, int_f *flag);
#ifdef H5_HAVE_PARALLEL
H5FC_DLL int_f h5pget_fapl_mpio_c(hid_t_f *prp_id, int *comm, int *info);
H5FC_DLL int_f h5pset_fapl_mpio_c(hid_t_f *prp_id, void *comm, void *info);
H5FC_DLL int_f h5pget_mpi_params_c(hid_t_f *prp_id, int *comm, int *info);
H5FC_DLL int_f h5pset_mpi_params_c(hid_t_f *prp_id, void *comm, void *info);
#endif
/*
 * Functions from H5Ef.c
 */

H5FC_DLL int_f h5eprint_c(hid_t_f *err_stack, _fcd name, size_t_f *namelen);
H5FC_DLL int_f h5eset_auto2_c(int_f *printflag, hid_t_f *estack_id, H5E_auto2_t func, void *client_data);
H5FC_DLL int_f h5epush_c(hid_t_f *err_stack, _fcd file, int_f *file_len, _fcd func, int_f *func_len, int line,
                         hid_t_f *cls_id, hid_t_f *maj_id, hid_t_f *min_id, _fcd msg, int_f *msg_len,
                         const char *arg1, const char *arg2, const char *arg3, const char *arg4,
                         const char *arg5, const char *arg6, const char *arg7, const char *arg8,
                         const char *arg9, const char *arg10, const char *arg11, const char *arg12,
                         const char *arg13, const char *arg14, const char *arg15, const char *arg16,
                         const char *arg17, const char *arg18, const char *arg19, const char *arg20);

/*
 * Functions from H5f.c
 */
H5FC_DLL int_f h5init_types_c(hid_t_f *types, hid_t_f *floatingtypes, hid_t_f *integertypes);
H5FC_DLL int_f h5init_flags_c(int_f *h5d_flags, size_t_f *h5d_size_flags, int_f *h5e_flags,
                              hid_t_f *h5e_hid_flags, H5ES_status_t *h5es_flags, hid_t_f *h5es_hid_flags,
                              int_f *h5f_flags, int_f *h5fd_flags, hid_t_f *h5fd_hid_flags, int_f *h5g_flags,
                              int_f *h5i_flags, int_f *h5l_flags, int_f *h5o_flags, hid_t_f *h5p_flags,
                              int_f *h5p_flags_int, int_f *h5r_flags, int_f *h5s_flags,
                              hid_t_f *h5s_hid_flags, hsize_t_f *h5s_hsize_flags, int_f *h5t_flags,
                              int_f *h5vl_flags, uint64_t *h5vl_int64_flags, int_f *h5z_flags,
                              int_f *h5_generic_flags, haddr_t_f *h5_haddr_generic_flags);
H5FC_DLL int_f h5init1_flags_c(int_f *h5lib_flags);

/* Subfiling VFD support functions */

#endif /* H5f90proto_H */
