// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v_element_processor.h"

#include <rz_il/rz_il_opbuilder_begin.h>

#define RVV_ELEMENT_BITS 512

RzILOpBitVector *rz_riscv_rvv_element_const(ut64 value) {
	return UN(RVV_ELEMENT_BITS, value);
}

static RzILOpBitVector *rvv_width(const char *width_varname) {
	return CAST(RVV_ELEMENT_BITS, IL_FALSE, VARL(width_varname));
}
//SHIFTR0(DUP(all_ones), SUB(UN(RVV_VLEN, RVV_VLEN), VARL(RVV_EFFECT_END_BIT))),
static RzILOpBitVector *rvv_element_mask(const char *width_varname) {
	return SHIFTR0(LOGNOT(rz_riscv_rvv_element_const(0)), SUB(rz_riscv_rvv_element_const(RVV_ELEMENT_BITS), rvv_width(width_varname)));
}

RzILOpBitVector *rz_riscv_rvv_element_mask_to_width(RzILOpBitVector *value, const char *width_varname) {
	return LOGAND(value, rvv_element_mask(width_varname));
}

RzILOpBitVector *rz_riscv_rvv_element_sign_extend(RzILOpBitVector *value, const char *width_varname) {
	RzILOpBitVector *mask = rvv_element_mask(width_varname);
	RzILOpBitVector *sign = SHIFTL0(rz_riscv_rvv_element_const(1), SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1)));
	return ITE(NON_ZERO(LOGAND(DUP(value), sign)), LOGOR(DUP(value), LOGNOT(DUP(mask))), LOGAND(value, mask));
}

RzILOpBitVector *rz_riscv_rvv_element_extend(RzILOpBitVector *value, const char *width_varname, bool sign) {
	if (!sign) {
		return value;
	}
	return rz_riscv_rvv_element_sign_extend(value, width_varname);
}

RzILOpBitVector *rz_riscv_rvv_extract_element(const char *source, RzILOpBitVector *offset, const char *width_varname) {
	return LOGAND(SHIFTR0(VARL(source), offset), rvv_element_mask(width_varname));
}

RzILOpBitVector *rz_riscv_rvv_deposit_element(const char *destination, RzILOpBitVector *value,
	RzILOpBitVector *offset, const char *width_varname) {
	RzILOpBitVector *mask = SHIFTL0(rvv_element_mask(width_varname), DUP(offset));
	return LOGOR(LOGAND(VARL(destination), LOGNOT(DUP(mask))),
		LOGAND(SHIFTL0(LOGAND(value, rvv_element_mask(width_varname)), offset), mask));
}

RzILOpBitVector *rz_riscv_rvv_binary_add(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return ADD(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_sub(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SUB(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_and(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return LOGAND(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_or(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return LOGOR(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_xor(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return LOGXOR(a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_sll(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTL0(a, LOGAND(b, SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_srl(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTR0(a, LOGAND(b, SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_sra(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTRA(rz_riscv_rvv_element_sign_extend(a, width_varname), LOGAND(b, SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1))));
}

RzILOpBitVector *rz_riscv_rvv_binary_minu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return ITE(ULT(DUP(a), DUP(b)), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_min(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), width_varname);
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(DUP(b), width_varname);
	return ITE(SLT(sa, sb), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_maxu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return ITE(UGT(DUP(a), DUP(b)), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_max(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), width_varname);
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(DUP(b), width_varname);
	return ITE(SGT(sa, sb), a, b);
}

RzILOpBitVector *rz_riscv_rvv_binary_mul(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return MUL(rz_riscv_rvv_element_sign_extend(a, width_varname), rz_riscv_rvv_element_sign_extend(b, width_varname));
}

RzILOpBitVector *rz_riscv_rvv_binary_mulh(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTRA(MUL(rz_riscv_rvv_element_sign_extend(a, width_varname), rz_riscv_rvv_element_sign_extend(b, width_varname)), rvv_width(width_varname));
}

RzILOpBitVector *rz_riscv_rvv_binary_mulhu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTR0(MUL(a, b), rvv_width(width_varname));
}

RzILOpBitVector *rz_riscv_rvv_binary_mulhsu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return SHIFTRA(MUL(rz_riscv_rvv_element_sign_extend(a, width_varname), b), rvv_width(width_varname));
}

RzILOpBitVector *rz_riscv_rvv_binary_divu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	RzILOpBitVector *mask = rvv_element_mask(width_varname);
	return ITE(IS_ZERO(DUP(b)), mask, DIV(a, b));
}

RzILOpBitVector *rz_riscv_rvv_binary_div(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	RzILOpBitVector *mask = rvv_element_mask(width_varname);
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(a, width_varname);
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(b, width_varname);
	return ITE(IS_ZERO(DUP(sb)), mask, SDIV(sa, sb));
}

RzILOpBitVector *rz_riscv_rvv_binary_remu(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	return ITE(IS_ZERO(DUP(b)), a, MOD(DUP(a), b));
}

RzILOpBitVector *rz_riscv_rvv_binary_rem(RzILOpBitVector *a, RzILOpBitVector *b, const char *width_varname) {
	RzILOpBitVector *sa = rz_riscv_rvv_element_sign_extend(DUP(a), width_varname);
	RzILOpBitVector *sb = rz_riscv_rvv_element_sign_extend(b, width_varname);
	return ITE(IS_ZERO(DUP(sb)), a, SMOD(sa, sb));
}

RzILOpBitVector *rz_riscv_rvv_mac_vmacc(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination) {
	return ADD(old_destination, MUL(source1, source2));
}

RzILOpBitVector *rz_riscv_rvv_mac_vnmsac(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination) {
	return SUB(old_destination, MUL(source1, source2));
}

RzILOpBitVector *rz_riscv_rvv_mac_vmadd(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination) {
	return ADD(MUL(source1, old_destination), source2);
}

RzILOpBitVector *rz_riscv_rvv_mac_vnmsub(RzILOpBitVector *source1, RzILOpBitVector *source2,
	RzILOpBitVector *old_destination) {
	return SUB(source2, MUL(source1, old_destination));
}

static RzILOpBitVector *rvv_round_increment(RzILOpBitVector *value,
	RzILOpBitVector *distance, ut32 bit_size, ut32 xlen) {
	RzILOpBitVector *one = UN(bit_size, 1);
	RzILOpBitVector *discard_mask = SUB(SHIFTL0(DUP(one), DUP(distance)), DUP(one));
	RzILOpBitVector *discarded = LOGAND(DUP(value), discard_mask);
	RzILOpBitVector *half = SHIFTL0(DUP(one), SUB(DUP(distance), DUP(one)));
	RzILOpBool *half_bit = NON_ZERO(LOGAND(DUP(value), DUP(half)));
	RzILOpBool *lower = NON_ZERO(LOGAND(DUP(value), SUB(half, one)));
	RzILOpBool *kept_lsb = NON_ZERO(LOGAND(SHIFTR0(value, DUP(distance)), UN(bit_size, 1)));
	RzILOpBool *any = NON_ZERO(discarded);
	/* vxrm occupies vcsr[2:1]: RNU, RNE, RDN, and ROD respectively. */
	RzILOpBitVector *mode = CAST(2, IL_FALSE, SHIFTR0(VARG("vcsr"), UN(xlen, 1)));
	RzILOpBitVector *increment = ITE(EQ(DUP(mode), UN(2, 0)),
		ITE(DUP(half_bit), UN(bit_size, 1), UN(bit_size, 0)),
		ITE(EQ(DUP(mode), UN(2, 1)),
			ITE(AND(half_bit, OR(lower, DUP(kept_lsb))), UN(bit_size, 1), UN(bit_size, 0)),
			ITE(EQ(mode, UN(2, 3)),
				ITE(AND(INV(kept_lsb), any), UN(bit_size, 1), UN(bit_size, 0)),
				UN(bit_size, 0))));
	return ITE(IS_ZERO(distance), UN(bit_size, 0), increment);
}

RzILOpBitVector *rz_riscv_rvv_round_shift(RzILOpBitVector *value,
	RzILOpBitVector *distance, bool sign, ut32 bit_size, ut32 xlen) {
	RzILOpBitVector *increment = rvv_round_increment(DUP(value), DUP(distance), bit_size, xlen);
	RzILOpBitVector *shifted = sign ? SHIFTRA(value, distance) : SHIFTR0(value, distance);
	return ADD(shifted, increment);
}

RzILOpBitVector *rz_riscv_rvv_average(RzILOpBitVector *source1, RzILOpBitVector *source2,
	const char *width_varname, bool subtract, bool sign, ut32 xlen) {
	/* Preserve the carry, borrow, or sign bit of the unrounded SEW+1 result. */
	const ut32 intermediate_size = RVV_ELEMENT_BITS + 1;
	source1 = rz_riscv_rvv_element_extend(source1, width_varname, sign);
	source2 = rz_riscv_rvv_element_extend(source2, width_varname, sign);
	source1 = CAST(intermediate_size, sign ? IL_TRUE : IL_FALSE, source1);
	source2 = CAST(intermediate_size, sign ? IL_TRUE : IL_FALSE, source2);
	RzILOpBitVector *value = subtract ? SUB(source1, source2) : ADD(source1, source2);
	RzILOpBitVector *rounded = rz_riscv_rvv_round_shift(value, UN(intermediate_size, 1), sign, intermediate_size, xlen);
	return CAST(RVV_ELEMENT_BITS, IL_FALSE, rounded);
}

RzILOpBitVector *rz_riscv_rvv_scaling_shift(RzILOpBitVector *value, RzILOpBitVector *shift,
	const char *width_varname, bool arithmetic, ut32 xlen) {
	if (arithmetic) {
		value = rz_riscv_rvv_element_sign_extend(value, width_varname);
	}
	RzILOpBitVector *distance = LOGAND(shift, SUB(rvv_width(width_varname), UN(RVV_ELEMENT_BITS, 1)));
	return rz_riscv_rvv_round_shift(value, distance, arithmetic, RVV_ELEMENT_BITS, xlen);
}

RzILOpBool *rz_riscv_rvv_saturation_condition_addu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname) {
	RzILOpBitVector *maximum = rz_riscv_rvv_element_mask_to_width(
		LOGNOT(rz_riscv_rvv_element_const(0)), width_varname);
	return UGT(ADD(source1, source2), maximum);
}

RzILOpBool *rz_riscv_rvv_saturation_condition_subu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname) {
	return ULT(source1, source2);
}

RzILOpBool *rz_riscv_rvv_saturation_condition_mul(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname) {
	RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
		SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1)));
	return AND(EQ(source1, DUP(minimum)), EQ(source2, minimum));
}

static RzILOpBool *rvv_saturation_condition_signed_add_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, bool subtract) {
	RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(source1, width_varname);
	RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(source2, width_varname);
	RzILOpBitVector *raw = subtract
		? SUB(signed_source1, signed_source2)
		: ADD(signed_source1, signed_source2);
	RzILOpBitVector *truncated = rz_riscv_rvv_element_mask_to_width(DUP(raw), width_varname);
	return NE(raw, rz_riscv_rvv_element_sign_extend(truncated, width_varname));
}

RzILOpBool *rz_riscv_rvv_saturation_condition_add(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname) {
	return rvv_saturation_condition_signed_add_sub(source1, source2, width_varname, false);
}

RzILOpBool *rz_riscv_rvv_saturation_condition_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname) {
	return rvv_saturation_condition_signed_add_sub(source1, source2, width_varname, true);
}

RzILOpBitVector *rz_riscv_rvv_saturating_value_addu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen) {
	RzILOpBitVector *maximum = rz_riscv_rvv_element_mask_to_width(
		LOGNOT(rz_riscv_rvv_element_const(0)), width_varname);
	RzILOpBitVector *sum = ADD(source1, source2);
	return ITE(UGT(DUP(sum), DUP(maximum)), maximum, sum);
}

RzILOpBitVector *rz_riscv_rvv_saturating_value_subu(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen) {
	return ITE(ULT(DUP(source1), DUP(source2)),
		rz_riscv_rvv_element_const(0), SUB(source1, source2));
}

RzILOpBitVector *rz_riscv_rvv_saturating_value_mul(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen) {
	RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
		SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1)));
	RzILOpBitVector *maximum = SUB(DUP(minimum), rz_riscv_rvv_element_const(1));
	RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(DUP(source1), width_varname);
	RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(DUP(source2), width_varname);
	RzILOpBitVector *rounded = rz_riscv_rvv_round_shift(MUL(signed_source1, signed_source2),
		SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1)), true, RVV_ELEMENT_BITS, xlen);
	return ITE(AND(EQ(source1, DUP(minimum)), EQ(source2, minimum)), maximum, rounded);
}

static RzILOpBitVector *rvv_saturating_value_signed_add_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, bool subtract) {
	RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(source1, width_varname);
	RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(source2, width_varname);
	RzILOpBitVector *raw = subtract
		? SUB(DUP(signed_source1), signed_source2)
		: ADD(DUP(signed_source1), signed_source2);
	RzILOpBitVector *truncated = rz_riscv_rvv_element_mask_to_width(DUP(raw), width_varname);
	RzILOpBool *representable = EQ(raw,
		rz_riscv_rvv_element_sign_extend(DUP(truncated), width_varname));
	RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
		SUB(rvv_width(width_varname), rz_riscv_rvv_element_const(1)));
	RzILOpBitVector *maximum = SUB(DUP(minimum), rz_riscv_rvv_element_const(1));
	return ITE(representable, truncated,
		ITE(SLT(signed_source1, rz_riscv_rvv_element_const(0)), minimum, maximum));
}

RzILOpBitVector *rz_riscv_rvv_saturating_value_add(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen) {
	return rvv_saturating_value_signed_add_sub(source1, source2, width_varname, false);
}

RzILOpBitVector *rz_riscv_rvv_saturating_value_sub(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen) {
	return rvv_saturating_value_signed_add_sub(source1, source2, width_varname, true);
}

RzILOpBitVector *rz_riscv_rvv_widening_add_sub(RzILOpBitVector *source1, const char *source1_width_varname,
	RzILOpBitVector *source2, const char *source2_width_varname, bool subtract, bool sign_extend) {
	source1 = rz_riscv_rvv_element_extend(source1, source1_width_varname, sign_extend);
	source2 = rz_riscv_rvv_element_extend(source2, source2_width_varname, sign_extend);
	return subtract ? SUB(source1, source2) : ADD(source1, source2);
}

RzILOpBitVector *rz_riscv_rvv_widening_multiply(RzILOpBitVector *source1, const char *source1_width_varname,
	bool source1_signed, RzILOpBitVector *source2, const char *source2_width_varname, bool source2_signed) {
	source1 = rz_riscv_rvv_element_extend(source1, source1_width_varname, source1_signed);
	source2 = rz_riscv_rvv_element_extend(source2, source2_width_varname, source2_signed);
	return MUL(source1, source2);
}
