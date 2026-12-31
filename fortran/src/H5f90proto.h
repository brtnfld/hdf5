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
H5FC_DLL int_f h5pcreate_c(hid_t_f *cls, hid_t_f *prp_id);
H5FC_DLL int_f h5pcopy_c(hid_t_f *prp_id, hid_t_f *new_prp_id);
H5FC_DLL int_f h5pequal_c(hid_t_f *plist1_id, hid_t_f *plist2_id, int_f *c_flag);
H5FC_DLL int_f h5pget_class_c(hid_t_f *prp_id, hid_t_f *classtype);
H5FC_DLL int_f h5pset_deflate_c(hid_t_f *prp_id, int_f *level);
H5FC_DLL int_f h5pset_chunk_c(hid_t_f *prp_id, int_f *rank, hsize_t_f *dims);
H5FC_DLL int_f h5pget_chunk_c(hid_t_f *prp_id, int_f *max_rank, hsize_t_f *dims);
H5FC_DLL int_f h5pset_file_image_c(hid_t_f *fapl_id, void *buf_ptr, size_t_f *buf_len);
H5FC_DLL int_f h5pget_file_image_c(hid_t_f *fapl_id, void **buf_ptr, size_t_f *buf_len);
H5FC_DLL int_f h5pset_preserve_c(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pget_preserve_c(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pget_version_c(hid_t_f *prp_id, int_f *boot, int_f *freelist, int_f *stab, int_f *shhdr);
H5FC_DLL int_f h5pset_userblock_c(hid_t_f *prp_id, hsize_t_f *size);
H5FC_DLL int_f h5pget_userblock_c(hid_t_f *prp_id, hsize_t_f *size);
H5FC_DLL int_f h5pget_sizes_c(hid_t_f *prp_id, size_t_f *sizeof_addr, size_t_f *sizeof_size);
H5FC_DLL int_f h5pset_sizes_c(hid_t_f *prp_id, size_t_f *sizeof_addr, size_t_f *sizeof_size);
H5FC_DLL int_f h5pset_sym_k_c(hid_t_f *prp_id, int_f *ik, int_f *lk);
H5FC_DLL int_f h5pget_sym_k_c(hid_t_f *prp_id, int_f *ik, int_f *lk);
H5FC_DLL int_f h5pset_istore_k_c(hid_t_f *prp_id, int_f *ik);
H5FC_DLL int_f h5pget_istore_k_c(hid_t_f *prp_id, int_f *ik);
H5FC_DLL int_f h5pget_driver_c(hid_t_f *prp_id, hid_t_f *driver);
H5FC_DLL int_f h5pset_fapl_stdio_c(hid_t_f *prp_id);
#ifdef NO_SUCH_F90_FUNCTION
H5FC_DLL int_f h5pget_fapl_stdio_c(hid_t_f *prp_id, int_f *io);
#endif
H5FC_DLL int_f h5pset_fapl_sec2_c(hid_t_f *prp_id);
#ifdef NO_SUCH_F90_FUNCTION
H5FC_DLL int_f h5pget_fapl_sec2_c(hid_t_f *prp_id, int_f *sec2);
#endif
H5FC_DLL int_f h5pset_alignment_c(hid_t_f *prp_id, hsize_t_f *threshold, hsize_t_f *alignment);
H5FC_DLL int_f h5pget_alignment_c(hid_t_f *prp_id, hsize_t_f *threshold, hsize_t_f *alignment);
H5FC_DLL int_f h5pget_fapl_core_c(hid_t_f *prp_id, size_t_f *increment, int_f *flag);
H5FC_DLL int_f h5pset_fapl_core_c(hid_t_f *prp_id, size_t_f *increment, int_f *flag);
H5FC_DLL int_f h5pset_fapl_family_c(hid_t_f *prp_id, hsize_t_f *memb_size, hid_t_f *memb_plist);
H5FC_DLL int_f h5pget_fapl_family_c(hid_t_f *prp_id, hsize_t_f *memb_size, hid_t_f *memb_plist);
H5FC_DLL int_f h5pset_cache_c(hid_t_f *prp_id, int_f *mdc_nelmts, size_t_f *rdcc_nelmts,
                              size_t_f *rdcc_nbytes, real_f *rdcc_w0);
H5FC_DLL int_f h5pget_cache_c(hid_t_f *prp_id, int_f *mdc_nelmts, size_t_f *rdcc_nelmts,
                              size_t_f *rdcc_nbytes, real_f *rdcc_w0);
#ifdef NO_SUCH_F90_FUNCTION
H5FC_DLL int_f h5pget_fapl_split_c(hid_t_f *prp_id, size_t_f *meta_ext_size, _fcd meta_ext,
                                   hid_t_f *meta_plist, size_t_f *raw_ext_size, _fcd raw_ext,
                                   hid_t_f *raw_plist);
#endif
H5FC_DLL int_f h5pset_fapl_split_c(hid_t_f *prp_id, int_f *meta_len, _fcd meta_ext, hid_t_f *meta_plist,
                                   int_f *raw_len, _fcd raw_ext, hid_t_f *raw_plist);
H5FC_DLL int_f h5pset_gc_references_c(hid_t_f *prp_id, int_f *gc_references);
H5FC_DLL int_f h5pget_gc_references_c(hid_t_f *prp_id, int_f *gc_references);
H5FC_DLL int_f h5pset_layout_c(hid_t_f *prp_id, int_f *layout);
H5FC_DLL int_f h5pget_layout_c(hid_t_f *prp_id, int_f *layout);
H5FC_DLL int_f h5pset_filter_c(hid_t_f *prp_id, int_f *filter, int_f *flags, size_t_f *cd_nelmts,
                               int_f *cd_values);
H5FC_DLL int_f h5premove_filter_c(hid_t_f *prp_id, int_f *filter);
H5FC_DLL int_f h5pmodify_filter_c(hid_t_f *prp_id, int_f *filter, int_f *flags, size_t_f *cd_nelmts,
                                  int_f *cd_values);
H5FC_DLL int_f h5pget_nfilters_c(hid_t_f *prp_id, int_f *nfilters);
H5FC_DLL int_f h5pget_filter_c(hid_t_f *prp_id, int_f *filter_number, int_f *flags, size_t_f *cd_nelmts,
                               int_f *cd_values, size_t_f *namelen, _fcd name, int_f *filter_id);
H5FC_DLL int_f h5pget_filter_by_id_c(hid_t_f *prp_id, int_f *filter_id, int_f *flags, size_t_f *cd_nelmts,
                                     int_f *cd_values, size_t_f *namelen, _fcd name);
H5FC_DLL int_f h5pset_external_c(hid_t_f *prp_id, _fcd name, int_f *namelen, off_t_f *offset,
                                 hsize_t_f *bytes);
H5FC_DLL int_f h5pget_external_count_c(hid_t_f *prp_id, int_f *count);
H5FC_DLL int_f h5pget_external_c(hid_t_f *prp_id, int_f *idx, size_t_f *name_size, _fcd name, off_t_f *offset,
                                 hsize_t_f *bytes);
H5FC_DLL int_f h5pget_btree_ratios_c(hid_t_f *prp_id, real_f *left, real_f *middle, real_f *right);
H5FC_DLL int_f h5pset_btree_ratios_c(hid_t_f *prp_id, real_f *left, real_f *middle, real_f *right);
H5FC_DLL int_f h5pset_fclose_degree_c(hid_t_f *fapl, int_f *degree);
H5FC_DLL int_f h5pget_fclose_degree_c(hid_t_f *fapl, int_f *degree);
H5FC_DLL int_f h5pget_buffer_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pset_buffer_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pset_alloc_time_c(hid_t_f *plist, int_f *flag);
H5FC_DLL int_f h5pget_alloc_time_c(hid_t_f *plist, int_f *flag);
H5FC_DLL int_f h5pset_fill_time_c(hid_t_f *plist, int_f *flag);
H5FC_DLL int_f h5pget_fill_time_c(hid_t_f *plist, int_f *flag);
H5FC_DLL int_f h5pset_meta_block_size_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pget_meta_block_size_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pset_sieve_buf_size_c(hid_t_f *plist, size_t_f *size);
H5FC_DLL int_f h5pget_sieve_buf_size_c(hid_t_f *plist, size_t_f *size);
H5FC_DLL int_f h5pset_small_data_block_size_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pget_small_data_block_size_c(hid_t_f *plist, hsize_t_f *size);
H5FC_DLL int_f h5pset_hyper_vector_size_c(hid_t_f *plist, size_t_f *size);
H5FC_DLL int_f h5pget_hyper_vector_size_c(hid_t_f *plist, size_t_f *size);
H5FC_DLL int_f h5pregister_c(hid_t_f *cls, _fcd name, int_f *name_len, size_t_f *size, void *value);
H5FC_DLL int_f h5pinsert_c(hid_t_f *plist, _fcd name, int_f *name_len, size_t_f *size, void *value);
H5FC_DLL int_f h5pset_c(hid_t_f *prp_id, _fcd name, int_f *name_len, void *value);
H5FC_DLL int_f h5pget_c(hid_t_f *prp_id, _fcd name, int_f *name_len, void *value);
H5FC_DLL int_f h5pexist_c(hid_t_f *prp_id, _fcd name, int_f *name_len);
H5FC_DLL int_f h5pget_size_c(hid_t_f *prp_id, _fcd name, int_f *name_len, size_t_f *size);
H5FC_DLL int_f h5pget_nprops_c(hid_t_f *prp_id, size_t_f *nprops);
H5FC_DLL int_f h5pget_class_parent_c(hid_t_f *prp_id, hid_t_f *parent_id);
H5FC_DLL int_f h5pisa_class_c(hid_t_f *plist, hid_t_f *pclass);
H5FC_DLL int_f h5pcopy_prop_c(hid_t_f *dst_id, hid_t_f *src_id, _fcd name, int_f *name_len);
H5FC_DLL int_f h5premove_c(hid_t_f *plid, _fcd name, int_f *name_len);
H5FC_DLL int_f h5punregister_c(hid_t_f *cls, _fcd name, int_f *name_len);
H5FC_DLL int_f h5pclose_class_c(hid_t_f *cls);
H5FC_DLL int_f h5pget_class_name_c(hid_t_f *prp_id, _fcd name, int_f *name_len);
H5FC_DLL int_f h5pset_shuffle_c(hid_t_f *prp_id);
H5FC_DLL int_f h5pset_fletcher32_c(hid_t_f *prp_id);
H5FC_DLL int_f h5pset_edc_check_c(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pget_edc_check_c(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pset_family_offset_c(hid_t_f *prp_id, hsize_t_f *offset);
H5FC_DLL int_f h5pget_fapl_multi_c(hid_t_f *prp_id, int_f *mem_map, hid_t_f *memb_fapl, _fcd memb_name,
                                   int_f *len, int_f *lenmax, real_f *memb_addr, int_f *flag,
                                   int_f *maxlen_out);
H5FC_DLL int_f h5pset_fapl_multi_c(hid_t_f *prp_id, int_f *mem_map, hid_t_f *memb_fapl, _fcd memb_name,
                                   int_f *len, int_f *lenmax, real_f *memb_addr, int_f *flag);
H5FC_DLL int_f h5pset_fapl_multi_sc(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pset_szip_c(hid_t_f *prp_id, int_f *options_mask, int_f *pixels_per_block);
H5FC_DLL int_f h5pall_filters_avail_c(hid_t_f *prp_id, int_f *status);
H5FC_DLL int_f h5pfill_value_defined_c(hid_t_f *prp_id, int_f *flag);
H5FC_DLL int_f h5pget_attr_phase_change_c(hid_t_f *ocpl_id, int_f *max_compact, int_f *min_dense);
H5FC_DLL int_f h5pset_attr_creation_order_c(hid_t_f *ocpl_id, int_f *crt_order_flags);
H5FC_DLL int_f h5pset_shared_mesg_nindexes_c(hid_t_f *plist_id, int_f *nindexes);
H5FC_DLL int_f h5pset_shared_mesg_index_c(hid_t_f *fcpl_id, int_f *index_num, int_f *mesg_type_flags,
                                          int_f *min_mesg_size);
H5FC_DLL int_f h5pget_attr_creation_order_c(hid_t_f *ocpl_id, int_f *crt_order_flags);
H5FC_DLL int_f h5pset_link_creation_order_c(hid_t_f *gcpl_id, int_f *crt_order_flags);
H5FC_DLL int_f h5pget_link_phase_change_c(hid_t_f *gcpl_id, int_f *max_compact, int_f *min_dense);
H5FC_DLL int_f h5pget_obj_track_times_c(hid_t_f *plist_id, int_f *flag);
H5FC_DLL int_f h5pset_obj_track_times_c(hid_t_f *plist_id, int_f *flag);
H5FC_DLL int_f h5pset_create_inter_group_c(hid_t_f *lcpl_id, int_f *crt_intermed_group);
H5FC_DLL int_f h5pget_create_inter_group_c(hid_t_f *lcpl_id, int_f *crt_intermed_group);
H5FC_DLL int_f h5pget_link_creation_order_c(hid_t_f *gcpl_id, int_f *crt_order_flags);
H5FC_DLL int_f h5pset_char_encoding_c(hid_t_f *plist_id, int_f *encoding);
H5FC_DLL int_f h5pget_char_encoding_c(hid_t_f *plist_id, int_f *encoding);
H5FC_DLL int_f h5pset_copy_object_c(hid_t_f *ocp_plist_id, int_f *copy_options);
H5FC_DLL int_f h5pget_copy_object_c(hid_t_f *ocp_plist_id, int_f *copy_options);
H5FC_DLL int_f h5pget_data_transform_c(hid_t_f *plist_id, _fcd expression, int_f *expression_len,
                                       size_t_f *size);
H5FC_DLL int_f h5pset_data_transform_c(hid_t_f *plist_id, _fcd expression, int_f *expression_len);
H5FC_DLL int_f h5pget_local_heap_size_hint_c(hid_t_f *gcpl_id, size_t_f *size_hint);
H5FC_DLL int_f h5pget_est_link_info_c(hid_t_f *gcpl_id, int_f *est_num_entries, int_f *est_name_len);
H5FC_DLL int_f h5pset_local_heap_size_hint_c(hid_t_f *gcpl_id, size_t_f *size_hint);
H5FC_DLL int_f h5pset_est_link_info_c(hid_t_f *gcpl_id, int_f *est_num_entries, int_f *est_name_len);
H5FC_DLL int_f h5pset_link_phase_change_c(hid_t_f *gcpl_id, int_f *max_compact, int_f *min_dense);
H5FC_DLL int_f h5pset_fapl_direct_c(hid_t_f *fapl_id, size_t_f *alignment, size_t_f *block_size,
                                    size_t_f *cbuf_size);
H5FC_DLL int_f h5pget_fapl_direct_c(hid_t_f *fapl_id, size_t_f *alignment, size_t_f *block_size,
                                    size_t_f *cbuf_size);
H5FC_DLL int_f h5pset_attr_phase_change_c(hid_t_f *ocpl_id, int_f *max_compact, int_f *min_dense);
H5FC_DLL int_f h5pset_nbit_c(hid_t_f *plist_id);
H5FC_DLL int_f h5pset_scaleoffset_c(hid_t_f *plist_id, int_f *scale_type, int_f *scale_factor);
H5FC_DLL int_f h5pset_nlinks_c(hid_t_f *lapl_id, size_t_f *nlinks);
H5FC_DLL int_f h5pget_nlinks_c(hid_t_f *lapl_id, size_t_f *nlinks);
H5FC_DLL int_f h5pset_chunk_cache_c(hid_t_f *dapl_id, size_t_f *rdcc_nslots, size_t_f *rdcc_nbytes,
                                    real_f *rdcc_w0);
H5FC_DLL int_f h5pget_chunk_cache_c(hid_t_f *dapl_id, size_t_f *rdcc_nslots, size_t_f *rdcc_nbytes,
                                    real_f *rdcc_w0);
#ifdef H5_HAVE_PARALLEL
H5FC_DLL int_f h5pget_mpio_actual_io_mode_c(hid_t_f *dxpl_id, int_f *actual_io_mode);
H5FC_DLL int_f h5pget_fapl_mpio_c(hid_t_f *prp_id, int *comm, int *info);
H5FC_DLL int_f h5pset_fapl_mpio_c(hid_t_f *prp_id, void *comm, void *info);
H5FC_DLL int_f h5pget_mpi_params_c(hid_t_f *prp_id, int *comm, int *info);
H5FC_DLL int_f h5pset_mpi_params_c(hid_t_f *prp_id, void *comm, void *info);
H5FC_DLL int_f h5pget_dxpl_mpio_c(hid_t_f *prp_id, int_f *data_xfer_mode);
H5FC_DLL int_f h5pset_dxpl_mpio_c(hid_t_f *prp_id, int_f *data_xfer_mode);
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
H5FC_DLL int_f h5open_c(void);
H5FC_DLL int_f h5close_c(void);
H5FC_DLL int_f h5init_types_c(hid_t_f *types, hid_t_f *floatingtypes, hid_t_f *integertypes);
H5FC_DLL int_f h5close_types_c(hid_t_f *types, int_f *lentypes, hid_t_f *floatingtypes, int_f *floatinglen,
                               hid_t_f *integertypes, int_f *integerlen);
H5FC_DLL int_f h5init_flags_c(int_f *h5d_flags, size_t_f *h5d_size_flags, int_f *h5e_flags,
                              hid_t_f *h5e_hid_flags, H5ES_status_t *h5es_flags, hid_t_f *h5es_hid_flags,
                              int_f *h5f_flags, int_f *h5fd_flags, hid_t_f *h5fd_hid_flags, int_f *h5g_flags,
                              int_f *h5i_flags, int_f *h5l_flags, int_f *h5o_flags, hid_t_f *h5p_flags,
                              int_f *h5p_flags_int, int_f *h5r_flags, int_f *h5s_flags,
                              hid_t_f *h5s_hid_flags, hsize_t_f *h5s_hsize_flags, int_f *h5t_flags,
                              int_f *h5vl_flags, uint64_t *h5vl_int64_flags, int_f *h5z_flags,
                              int_f *h5_generic_flags, haddr_t_f *h5_haddr_generic_flags);
H5FC_DLL int_f h5init1_flags_c(int_f *h5lib_flags);
H5FC_DLL int_f h5get_libversion_c(int_f *majnum, int_f *minnum, int_f *relnum);
H5FC_DLL int_f h5check_version_c(int_f *majnum, int_f *minnum, int_f *relnum);
H5FC_DLL int_f h5garbage_collect_c(void);
H5FC_DLL int_f h5dont_atexit_c(void);

/* Subfiling VFD support functions */
H5FC_DLL int_f h5free_string_array_memory_c(void **array_ptr, size_t_f *num_files);

#endif /* H5f90proto_H */
