// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#ifndef RISCV_IL_V_BASE_H
#define RISCV_IL_V_BASE_H

#include "../riscv_il.h"

/* The register profile fixes VLEN at 512. Eight physical registers form the
 * largest architectural register group. */
#define RVV_VLEN 512

typedef struct {
	bool valid;
	st8 value;
} RvvLmulExponent;

typedef enum {
	RVV_OPERAND_NONE,
	RVV_OPERAND_DST,
	RVV_OPERAND_SRC1,
	RVV_OPERAND_SRC2,
} RvvOperandRole;

typedef struct {
	ut32 xlen;
	int destination_base;
	int destination_eew_shift;
	int source1_base;
	int source1_eew_shift;
	int source2_base;
	int source2_eew_shift;
	bool masked;
	bool mask_result;
} RvvOperandLayout;

int rvv_vreg_index(uint32_t reg);
bool rvv_has_mask_operand(const cs_riscv *ri, unsigned operand_count);
RzILOpBool *rvv_or(RzILOpBool *a, RzILOpBool *b);
RzILOpBitVector *rvv_vsew(ut32 xlen);
RvvLmulExponent rvv_lmul_exp(unsigned enc);
bool is_valid_base_for_group(int base, int exp);
RzILOpBool *rvv_layout_legal(const RvvOperandLayout *layout);
RzILOpBitVector *rvv_sew_xlen(ut32 xlen);
RzILOpBitVector *rvv_eew_for_shift(ut32 xlen, int eew_shift);
const char *rvv_vreg_name(unsigned reg);
RzILOpBitVector *rvv_select_physical_register(int base, unsigned chunk_count,
	const char *chunk_local, ut32 xlen);
RzILOpEffect *rvv_commit_physical_register(int base, unsigned chunk_count,
	const char *chunk_local, const char *value_local, ut32 xlen);

/* Scalar and immediate element operands, truncated to the named width. */
RzILOpBitVector *rvv_x_element_operand(RzAnalysis *analysis, cs_insn *insn,
	unsigned operand_index, const char *width_varname);
RzILOpBitVector *rvv_simm5_element_operand(cs_insn *insn,
	unsigned operand_index, const char *width_varname);
RzILOpBitVector *rvv_uimm5_element_operand(cs_insn *insn,
	unsigned operand_index, const char *width_varname);

/* Fixed-point CSR state, shared by the equal- and mixed-width lifters. */
typedef struct {
	RzILOpBitVector *value;
	RzILOpEffect *set_vxsat;
} RvvSaturatingResult;

RzILOpBitVector *rvv_vxrm(RzAnalysis *analysis);
RzILOpEffect *rvv_set_vxsat_if(RzAnalysis *analysis, RzILOpBool *saturated);

#endif // RISCV_IL_V_BASE_H
