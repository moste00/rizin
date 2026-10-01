// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v_elem_ops.h"

#include <rz_il/rz_il_opbuilder_begin.h>

#define RVV_ELEMENT_BITS 512

RzILOpBitVector *rz_riscv_rvv_element_const(ut64 value) {
	return UN(RVV_ELEMENT_BITS, value);
}
//SHIFTR0(DUP(all_ones), SUB(UN(RVV_VLEN, RVV_VLEN), VARL(RVV_EFFECT_END_BIT))),
static RzILOpBitVector *rvv_element_mask(RzILOpBitVector *width) {
	return SHIFTR0(LOGNOT(rz_riscv_rvv_element_const(0)), SUB(rz_riscv_rvv_element_const(RVV_ELEMENT_BITS), width));
}

RzILOpBitVector *rz_riscv_rvv_element_sign_extend(RzILOpBitVector *value, RzILOpBitVector *width) {
	RzILOpBitVector *mask = rvv_element_mask(DUP(width));
	RzILOpBitVector *sign = SHIFTL0(rz_riscv_rvv_element_const(1), SUB(width, rz_riscv_rvv_element_const(1)));
	return ITE(NON_ZERO(LOGAND(DUP(value), sign)), LOGOR(DUP(value), LOGNOT(DUP(mask))), LOGAND(value, mask));
}

RzILOpBitVector *rz_riscv_rvv_extract_element(const char *source, RzILOpBitVector *offset, RzILOpBitVector *width) {
	return LOGAND(SHIFTR0(VARL(source), offset), rvv_element_mask(width));
}

RzILOpBitVector *rz_riscv_rvv_deposit_element(const char *destination, RzILOpBitVector *value,
	RzILOpBitVector *offset, RzILOpBitVector *width) {
	RzILOpBitVector *mask = SHIFTL0(rvv_element_mask(DUP(width)), DUP(offset));
	return LOGOR(LOGAND(VARL(destination), LOGNOT(DUP(mask))),
		LOGAND(SHIFTL0(LOGAND(value, rvv_element_mask(width)), offset), mask));
}

RzILOpBitVector *rz_riscv_rvv_binary_add(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return ADD(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_sub(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return SUB(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_and(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return LOGAND(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_or(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return LOGOR(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_xor(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return LOGXOR(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_sll(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTL0(a, LOGAND(b, SUB(width, rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_srl(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTR0(a, LOGAND(b, SUB(width, rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_sra(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTRA(rz_riscv_rvv_element_sign_extend(a, DUP(width)), LOGAND(b, SUB(width, rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_minu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return ITE(ULT(DUP(a), DUP(b)), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_min(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), DUP(width));
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(DUP(b), width);
	return ITE(SLT(sa, sb), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_maxu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return ITE(UGT(DUP(a), DUP(b)), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_max(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), DUP(width));
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(DUP(b), width);
	return ITE(SGT(sa, sb), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_mul(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return MUL(rz_riscv_rvv_element_sign_extend(a, DUP(width)), rz_riscv_rvv_element_sign_extend(b, width));
}

RzILOpBitVector *rz_riscv_rvv_binary_mulh(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTRA(MUL(rz_riscv_rvv_element_sign_extend(a, DUP(width)), rz_riscv_rvv_element_sign_extend(b, DUP(width))), width);
}

RzILOpBitVector *rz_riscv_rvv_binary_mulhu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTR0(MUL(a, b), width);
}

RzILOpBitVector *rz_riscv_rvv_binary_mulhsu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	return SHIFTRA(MUL(rz_riscv_rvv_element_sign_extend(a, DUP(width)), b), width);
}

RzILOpBitVector *rz_riscv_rvv_binary_divu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	RzILOpBitVector *mask = rvv_element_mask(DUP(width));
	rz_il_op_pure_free(width);
	return ITE(IS_ZERO(DUP(b)), mask, DIV(a, b));
}

RzILOpBitVector *rz_riscv_rvv_binary_div(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	RzILOpBitVector *mask = rvv_element_mask(DUP(width));
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(a, DUP(width));
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(b, width);
	return ITE(IS_ZERO(DUP(sb)), mask, SDIV(sa, sb));
}

RzILOpBitVector *rz_riscv_rvv_binary_remu(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	rz_il_op_pure_free(width);
	return ITE(IS_ZERO(DUP(b)), a, MOD(DUP(a), b));
}

RzILOpBitVector *rz_riscv_rvv_binary_rem(RzILOpBitVector *a, RzILOpBitVector *b, RzILOpBitVector *width) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), DUP(width));
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(b, width);
	return ITE(IS_ZERO(DUP(sb)), a, SMOD(sa, sb));
}


