/*
 * Copyright (c) 2026, Douglas Gilbert
 * All rights reserved.
 *
 * SPDX-License-Identifier: BSD-2-Clause
 *
 */

#ifndef DDPT_CXX_COM_H
#define DDPT_CXX_COM_H

/* This is a C++ header file for the ddpt_sgl and ddpt_sparse utilities.
 * See ddpt_sgl.cpp and ddpt_spare.cpp for more information.
 */

#ifndef _XOPEN_SOURCE
#define _XOPEN_SOURCE 600
#endif

#ifndef _GNU_SOURCE
#define _GNU_SOURCE 1
#endif

/* Note that C++ headers (e.g.  '#include <vector>') placed towards the end
 * of this file */
#include <unistd.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <stdbool.h>
#include <signal.h>
#include <sys/time.h>

#ifdef HAVE_CONFIG_H
#include "config.h"
#endif

#include "ddpt.h"

typedef std::vector<struct scat_gath_elem> sgl_vect;


/* An LBA extent is a contiguous number of logical blocks starting at a given
 * LBA. struct lba_extent_w_typ holds an LBA extent in 16 bytes where the LBA
 * is held in 8 bytes, the number of blocks is held in 7 bytes and the LBA
 * Extent type is held in 1 byte. It is designed to interwork with struct
 * scat_gath_elem which is C structure with the same data layout. The LBA
 * Extent Type field is called lbae_typ and its primary use is to indicate
 * the extents provisioning status. All blocks in the extent are assumed to
 * have the same provisioning status. Provisioning states such as
 * unknown/mapped/unmapped/de-allocated/anchored can be supported.
 */
struct lba_extent_w_typ : public /* struct */ scat_gath_elem {
public:
    explicit lba_extent_w_typ() noexcept
        : scat_gath_elem{0, {0}} { }
    lba_extent_w_typ(const lba_extent_w_typ & lbae) noexcept
        : scat_gath_elem{lbae.lba, {lbae.com_num_typ}} { }
    lba_extent_w_typ(const lba_extent_w_typ && lbae) noexcept
        : scat_gath_elem{lbae.lba, {lbae.com_num_typ}} { }
    ~lba_extent_w_typ() noexcept { }

    lba_extent_w_typ(uint64_t a_lba, uint64_t a_num,
                     uint8_t a_lbae_typ = EXTENT_TYPE_UNKN) noexcept
        : scat_gath_elem{a_lba, {a_num}} { lbae_typ = a_lbae_typ; }
    lba_extent_w_typ(const scat_gath_elem & rhs_sgle) noexcept
        : scat_gath_elem{rhs_sgle.lba, {rhs_sgle.com_num_typ}} { }

    lba_extent_w_typ & operator= (const lba_extent_w_typ & rhs) noexcept
        { lba = rhs.lba; com_num_typ = rhs.com_num_typ; return *this; }
    lba_extent_w_typ & operator= (const scat_gath_elem & rhs) noexcept
        { lba = rhs.lba; com_num_typ = rhs.num; return *this; }

    uint64_t get_lba() const noexcept { return lba; }
    uint64_t get_num() const noexcept { return (uint64_t)num; }
    uint8_t get_typ() const noexcept { return lbae_typ; }

    void set_typ(uint8_t a_lbae_typ) noexcept { lbae_typ = a_lbae_typ; }
    void set_lba(uint64_t a_lba) noexcept { lba = a_lba; }
    void set_num(uint64_t a_num) noexcept { num = a_num; }

    // If LBA(this) == LBA(a_lbae) then return true if
    // num(this) < num(a_lbae)
    bool operator< (const lba_extent_w_typ & a_lbae) const noexcept;
    bool operator< (const scat_gath_elem & a_sge) const noexcept;
    bool lesser_lba_than(const lba_extent_w_typ & a_lbae) const noexcept;

    uint64_t last_lba() const noexcept;
    bool degenerate() const noexcept;
    bool overlap(const lba_extent_w_typ & a_lbae) const noexcept;
    bool includes(const lba_extent_w_typ & a_lbae) const noexcept;

private:
    /*
     * inherit from struct scat_gath_elem (in ddpt.h) rather than use
     * composition (or duplication) here.
     */
};

// sgl_desc objects hold a scatter gather list (as a std::vector ) and
// associated data. All scatter gather list elements are assumed to have
// the same logical block size.
struct sgl_desc {
public:
    explicit sgl_desc() noexcept { }

    explicit sgl_desc(const sgl_vect & svec, uint32_t bs = 512) noexcept
                   : v_(svec), bs_(bs) { }

    sgl_desc(const sgl_desc & oth) noexcept
             : v_(oth.v_), index_arr_(oth.index_arr_) { }

    sgl_desc & operator= (const sgl_desc & rhs) noexcept
             { v_ = rhs.v_; index_arr_ = rhs.index_arr_; return *this; }

    sgl_vect & get_sgl() { return v_; }
    const sgl_vect & get_sgl() const { return v_; }
    struct scat_gath_elem operator[](int ind) noexcept { return v_[ind]; }

    uint32_t bs() const { return bs_; }
    void set_bs(uint32_t bs) { bs_ = bs; }

    size_t size() const { return v_.size(); }
    size_t size_ia() const { return index_arr_.size(); }

    void clear() { v_.clear(); index_arr_.clear(); }

    void append(const lba_extent_w_typ & sge) { v_.push_back(sge); }

    void sort2index_arr(int sort_cmp_val, int vb = 0);

private:
    sgl_vect v_;

    std::vector<int> index_arr_;

    uint32_t bs_ {512};
};


void pr_sgl(const struct scat_gath_elem * first_elemp, int num_elems,
            bool in_hex, FILE * fp);

typedef bool (*cmp_f_t)(const sgl_vect & sgl, int lhs, int rhs);

// Compare sgl_vect[lhs] with sgl_vect[rhs] so a sort will have LBAs in
// ascending order
bool cmp_asc_lba(const sgl_vect & sgl, int lhs, int rhs);

// Compare sgl_vect[lhs] with sgl_vect[rhs] so a sort will have LBAs in
// descending order
bool cmp_des_lba(const sgl_vect & sgl, int lhs, int rhs);

bool cmp_asc_num(const sgl_vect & sgl, int lhs, int rhs);

bool cmp_des_num(const sgl_vect & sgl, int lhs, int rhs);

/* definition for function object to do indirect comparson via index_arr */
struct indir_comp_t {

    indir_comp_t(const sgl_vect & a_sgl, int typ) : sgl(a_sgl)
        {
            switch (typ) {
            case 1: cmp_f = cmp_des_lba; break;
            case 2: cmp_f = cmp_asc_num; break;
            case 3: cmp_f = cmp_des_num; break;
            case 0: default: cmp_f = cmp_asc_lba; break;
            }
        }

    bool operator()(int lhs, int rhs) const
        { return cmp_f(sgl, lhs, rhs); }
private:
    const sgl_vect & sgl;

    cmp_f_t cmp_f;
};

bool non_overlap_check(const sgl_vect & sgl, const char * id_str, bool quiet);

// Do any sgl elements have a num > DDPT_LBAE_NUM_MAX [2^56 - 3].
// Returns false if sgl empty.
bool any_large_sgl_elems(const sgl_vect & sgl);

#define SGL_U32_TRIM 15

// Each scat_gath_elem element in i_sgl is appended to o_sgl. If an element
// has a num > (UINT32_MAX - SGL_U32_TRIM) then that element is split into
// two or more contiguous elements such with the 'num' of each element being
// <= (UINT32_MAX - SGL_U32_TRIM) . Usually o_sgl should start empty.
void sgl_expand2smooth(const sgl_vect & i_sgl, sgl_vect o_sgl);

int do_write2o_sgl(const char * bname, const char * extra, bool use_elem_opt,
                   sgl_vect & o_sgl, struct sgl_opts_t * op);

void sort2o_sgl(const sgl_vect & sort_sgl, const sgl_vect & twin_sgl,
                sgl_vect & out_sgl, sgl_vect & out_t_sgl,
                struct sgl_opts_t * op);

void sort_based_on(const sgl_vect & sort_sgl, std::vector<int> & index_arr,
                   int sort_cmp_val, int vb);

void rearrange_sgl(const sgl_vect & in_sgl,
                   const std::vector<int> & index_arr, sgl_vect & out_sgl,
                   bool b_vb);

void rearrange_twin_sgl(const sgl_vect & twin_sgl, const sgl_vect & ref_sgl,
                        const std::vector<int> & ref_index_arr,
                        sgl_vect & out_t_sgl, int do_hex, int vb);


#endif  /* DDPT_CXX_COM_H guard against multiple includes */
