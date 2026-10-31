// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#ifndef RISCV_IL_V_ELEMENT_PROCESSOR_H
#define RISCV_IL_V_ELEMENT_PROCESSOR_H

#include <rz_il/rz_il_opcodes.h>

RzILOpBitVector *rz_riscv_rvv_element_const(ut64 value);
RzILOpBitVector *rz_riscv_rvv_element_mask_to_width(RzILOpBitVector *value, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_element_sign_extend(RzILOpBitVector *value, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_element_extend(RzILOpBitVector *value, const char *width_varname, bool sign);
RzILOpBitVector *rz_riscv_rvv_extract_element(const char *source, RzILOpBitVector *offset,
	const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_deposit_element(const char *destination, RzILOpBitVector *value,
	RzILOpBitVector *offset, const char *width_varname);

RzILOpBitVector *rz_riscv_rvv_binary_add(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_sub(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_and(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_or(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_xor(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_sll(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_srl(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_sra(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_minu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_min(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_maxu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_max(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_mul(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_mulh(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_mulhu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_mulhsu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_divu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_div(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_remu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_binary_rem(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname);

RzILOpBitVector *rz_riscv_rvv_mac_vmacc(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination);
RzILOpBitVector *rz_riscv_rvv_mac_vnmsac(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination);
RzILOpBitVector *rz_riscv_rvv_mac_vmadd(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination);
RzILOpBitVector *rz_riscv_rvv_mac_vnmsub(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination);

RzILOpBitVector *rz_riscv_rvv_round_shift(RzILOpBitVector *value, RzILOpBitVector *distance,
	bool sign, ut32 bit_size, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_average(RzILOpBitVector *source1, RzILOpBitVector *source2,
	const char *width_varname, bool subtract, bool sign, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_scaling_shift(RzILOpBitVector *value, RzILOpBitVector *shift,
	const char *width_varname, bool arithmetic, ut32 xlen);
RzILOpBool *rz_riscv_rvv_saturation_condition_addu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
RzILOpBool *rz_riscv_rvv_saturation_condition_add(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
RzILOpBool *rz_riscv_rvv_saturation_condition_subu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
RzILOpBool *rz_riscv_rvv_saturation_condition_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
RzILOpBool *rz_riscv_rvv_saturation_condition_mul(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
RzILOpBitVector *rz_riscv_rvv_saturating_value_addu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_saturating_value_add(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_saturating_value_subu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_saturating_value_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);
RzILOpBitVector *rz_riscv_rvv_saturating_value_mul(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);

RzILOpBitVector *rz_riscv_rvv_widening_add_sub(RzILOpBitVector *source1, const char *source1_width_varname,
	RzILOpBitVector *source2, const char *source2_width_varname, bool subtract, bool sign_extend);
RzILOpBitVector *rz_riscv_rvv_widening_multiply(RzILOpBitVector *source1, const char *source1_width_varname,
	bool source1_signed, RzILOpBitVector *source2, const char *source2_width_varname, bool source2_signed);

#endif // RISCV_IL_V_ELEMENT_PROCESSOR_H
