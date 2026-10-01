// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#ifndef RISCV_IL_V_ELEM_OPS_H
#define RISCV_IL_V_ELEM_OPS_H

#include <rz_il/rz_il_opcodes.h>

RzILOpBitVector *rz_riscv_rvv_element_const(ut64 value);
RzILOpBitVector *rz_riscv_rvv_element_sign_extend(RzILOpBitVector *value, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_extract_element(const char *source, RzILOpBitVector *offset,
	RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_deposit_element(const char *destination, RzILOpBitVector *value,
	RzILOpBitVector *offset, RzILOpBitVector *width);

RzILOpBitVector *rz_riscv_rvv_binary_add(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_sub(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_and(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_or(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_xor(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_sll(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_srl(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_sra(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_minu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_min(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_maxu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_max(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_mul(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_mulh(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_mulhu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_mulhsu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_divu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_div(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_remu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);
RzILOpBitVector *rz_riscv_rvv_binary_rem(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width);

#endif // RISCV_IL_V_ELEM_OPS_H
