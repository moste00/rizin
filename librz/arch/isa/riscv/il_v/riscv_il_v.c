// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v.h"
#include "riscv_il_v_base.h"
#include "riscv_il_v_elem_ops.h"
#include "riscv_il_lanewise.h"

#include "analysis_private.h"
#include "capstone.h"
#include "../riscv_il_base.h"

#include <rz_il/rz_il_opbuilder_begin.h>

static const char *const RVV_EFFECT_END_BIT = "_rvv_effect_end_bit";
static const char *const RVV_RANGE_MASK = "_rvv_range_mask";

static RzILOpBitVector *rvv_binary_width(void) {
	return CAST(RVV_VLEN, IL_FALSE, VARL(RVV_EEW));
}

static RzILOpBitVector *rvv_binary_operand(const char *source) {
	return rz_riscv_rvv_extract_element(source, VARL(RVV_EEW_BIT_OFFSET), rvv_binary_width());
}

static RzILOpBitVector *rvv_mask_to_width(RzILOpBitVector *value, RzILOpBitVector *width) {
	RzILOpBitVector *mask = SHIFTR0(LOGNOT(rz_riscv_rvv_element_const(0)),
		SUB(rz_riscv_rvv_element_const(RVV_VLEN), width));
	return LOGAND(value, mask);
}

/* RVV scalar integer operands are sign-extended from XLEN and then truncated
 * to the operand EEW.  Keeping the upper container bits clear is important:
 * the fixed RVV_VLEN-bit value is a storage convention, not a widened value. */
static RzILOpBitVector *rvv_x_element_operand(RzAnalysis *analysis, cs_insn *insn,
	unsigned operand_index, RzILOpBitVector *width) {
	RzILOpBitVector *value = riscv_il_get_reg(analysis->bits,
		insn->detail->riscv.operands[operand_index].reg);
	value = CAST(RVV_VLEN, MSB(DUP(value)), value);
	return rvv_mask_to_width(value, width);
}

static RzILOpBitVector *rvv_simm5_element_operand(cs_insn *insn,
	unsigned operand_index, RzILOpBitVector *width) {
	ut64 immediate = (ut64)insn->detail->riscv.operands[operand_index].imm & 0x1f;
	RzILOpBitVector *value = UN(5, immediate);
	value = CAST(RVV_VLEN, MSB(DUP(value)), value);
	return rvv_mask_to_width(value, width);
}

static RzILOpBitVector *rvv_uimm5_element_operand(cs_insn *insn,
	unsigned operand_index, RzILOpBitVector *width) {
	ut64 immediate = (ut64)insn->detail->riscv.operands[operand_index].imm & 0x1f;
	return rvv_mask_to_width(rz_riscv_rvv_element_const(immediate), width);
}

typedef enum {
	RVV_MAC_VMACC,
	RVV_MAC_VNMSAC,
	RVV_MAC_VMADD,
	RVV_MAC_VNMSUB,
} RvvMacOperation;

static RzILOpBitVector *rvv_binary_mac_value(RvvMacOperation operation,
	RzILOpBitVector *source1, RzILOpBitVector *source2) {
	RzILOpBitVector *old_destination = rvv_binary_operand(RVV_DST_PHYREG);
	switch (operation) {
	case RVV_MAC_VMACC:
		return ADD(old_destination, MUL(source1, source2));
	case RVV_MAC_VNMSAC:
		return SUB(old_destination, MUL(source1, source2));
	case RVV_MAC_VMADD:
		return ADD(MUL(source1, old_destination), source2);
	case RVV_MAC_VNMSUB:
		return SUB(source2, MUL(source1, old_destination));
	}
	rz_il_op_pure_free(source1);
	rz_il_op_pure_free(source2);
	rz_il_op_pure_free(old_destination);
	return NULL;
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

static RzILOpBitVector *rvv_round_shift(RzILOpBitVector *value,
	RzILOpBitVector *distance, bool sign, ut32 bit_size, ut32 xlen) {
	RzILOpBitVector *increment = rvv_round_increment(DUP(value), DUP(distance), bit_size, xlen);
	RzILOpBitVector *shifted = sign ? SHIFTRA(value, distance) : SHIFTR0(value, distance);
	return ADD(shifted, increment);
}

static RzILOpBitVector *rvv_binary_average(RzAnalysis *analysis,
	RzILOpBitVector *source1, RzILOpBitVector *source2, bool subtract, bool sign) {
	/* Preserve the carry, borrow, or sign bit of the unrounded SEW+1 result. */
	const ut32 intermediate_size = RVV_VLEN + 1;
	if (sign) {
		RzILOpBitVector *width = rvv_binary_width();
		source1 = rz_riscv_rvv_element_sign_extend(source1, DUP(width));
		source2 = rz_riscv_rvv_element_sign_extend(source2, width);
	}
	source1 = CAST(intermediate_size, sign ? IL_TRUE : IL_FALSE, source1);
	source2 = CAST(intermediate_size, sign ? IL_TRUE : IL_FALSE, source2);
	RzILOpBitVector *value = subtract ? SUB(source1, source2) : ADD(source1, source2);
	RzILOpBitVector *rounded = rvv_round_shift(value, UN(intermediate_size, 1), sign, intermediate_size, analysis->bits);
	return CAST(RVV_VLEN, IL_FALSE, rounded);
}

static RzILOpBitVector *rvv_binary_scaling_shift(RzAnalysis *analysis,
	RzILOpBitVector *value, RzILOpBitVector *shift, bool arithmetic) {
	RzILOpBitVector *width = rvv_binary_width();
	if (arithmetic) {
		value = rz_riscv_rvv_element_sign_extend(value, DUP(width));
	}
	RzILOpBitVector *distance = LOGAND(shift, SUB(width, UN(RVV_VLEN, 1)));
	return rvv_round_shift(value, distance, arithmetic, RVV_VLEN, analysis->bits);
}

typedef enum {
	RVV_SAT_ADDU,
	RVV_SAT_ADD,
	RVV_SAT_SUBU,
	RVV_SAT_SUB,
	RVV_SAT_MUL,
} RvvSaturatingOperation;

typedef struct {
	RzILOpBitVector *value;
	RzILOpEffect *set_vxsat;
} RvvSaturatingResult;

static RzILOpBool *rvv_binary_saturation_condition(RvvSaturatingOperation operation,
	RzILOpBitVector *source1, RzILOpBitVector *source2, RzILOpBitVector *width) {
	if (operation == RVV_SAT_ADDU) {
		RzILOpBitVector *maximum = rvv_mask_to_width(
			LOGNOT(rz_riscv_rvv_element_const(0)), width);
		return UGT(ADD(source1, source2), maximum);
	}
	if (operation == RVV_SAT_SUBU) {
		rz_il_op_pure_free(width);
		return ULT(source1, source2);
	}
	if (operation == RVV_SAT_MUL) {
		RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
			SUB(width, rz_riscv_rvv_element_const(1)));
		return AND(EQ(source1, DUP(minimum)), EQ(source2, minimum));
	}
	RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(source1, DUP(width));
	RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(source2, DUP(width));
	RzILOpBitVector *raw = operation == RVV_SAT_SUB
		? SUB(signed_source1, signed_source2)
		: ADD(signed_source1, signed_source2);
	RzILOpBitVector *truncated = rvv_mask_to_width(DUP(raw), DUP(width));
	return NE(raw, rz_riscv_rvv_element_sign_extend(truncated, width));
}

static RzILOpBitVector *rvv_binary_saturating_value(RzAnalysis *analysis,
	RvvSaturatingOperation operation, RzILOpBitVector *source1,
	RzILOpBitVector *source2, RzILOpBitVector *width) {
	if (operation == RVV_SAT_ADDU) {
		RzILOpBitVector *maximum = rvv_mask_to_width(
			LOGNOT(rz_riscv_rvv_element_const(0)), width);
		RzILOpBitVector *sum = ADD(source1, source2);
		return ITE(UGT(DUP(sum), DUP(maximum)), maximum, sum);
	}
	if (operation == RVV_SAT_SUBU) {
		rz_il_op_pure_free(width);
		return ITE(ULT(DUP(source1), DUP(source2)),
			rz_riscv_rvv_element_const(0), SUB(source1, source2));
	}
	if (operation == RVV_SAT_MUL) {
		RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
			SUB(DUP(width), rz_riscv_rvv_element_const(1)));
		RzILOpBitVector *maximum = SUB(DUP(minimum), rz_riscv_rvv_element_const(1));
		RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(DUP(source1), DUP(width));
		RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(DUP(source2), DUP(width));
		RzILOpBitVector *rounded = rvv_round_shift(MUL(signed_source1, signed_source2),
			SUB(width, rz_riscv_rvv_element_const(1)), true, RVV_VLEN, analysis->bits);
		return ITE(AND(EQ(source1, DUP(minimum)), EQ(source2, minimum)), maximum, rounded);
	}
	RzILOpBitVector *signed_source1 = rz_riscv_rvv_element_sign_extend(source1, DUP(width));
	RzILOpBitVector *signed_source2 = rz_riscv_rvv_element_sign_extend(source2, DUP(width));
	RzILOpBitVector *raw = operation == RVV_SAT_SUB
		? SUB(DUP(signed_source1), signed_source2)
		: ADD(DUP(signed_source1), signed_source2);
	RzILOpBitVector *truncated = rvv_mask_to_width(DUP(raw), DUP(width));
	RzILOpBool *representable = EQ(raw,
		rz_riscv_rvv_element_sign_extend(DUP(truncated), DUP(width)));
	RzILOpBitVector *minimum = SHIFTL0(rz_riscv_rvv_element_const(1),
		SUB(width, rz_riscv_rvv_element_const(1)));
	RzILOpBitVector *maximum = SUB(DUP(minimum), rz_riscv_rvv_element_const(1));
	return ITE(representable, truncated,
		ITE(SLT(signed_source1, rz_riscv_rvv_element_const(0)), minimum, maximum));
}

static RvvSaturatingResult rvv_binary_saturating(RzAnalysis *analysis,
	RvvSaturatingOperation operation, RzILOpBitVector *source1,
	RzILOpBitVector *source2, RzILOpBitVector *width) {
	RzILOpBool *saturated = rvv_binary_saturation_condition(operation,
		DUP(source1), DUP(source2), DUP(width));
	RvvSaturatingResult result = {
		.value = rvv_binary_saturating_value(analysis, operation, source1, source2, width),
		.set_vxsat = BRANCH(saturated,
			SETG("vcsr", LOGOR(VARG("vcsr"), UN(analysis->bits, 1))), NOP()),
	};
	return result;
}

typedef struct {
	RvvOperandsEEWRelativeSize relative_size;
	RvvOperandRole small_eew_operands[2];
	RvvOperandRole large_eew_operands[2];
} RvvBinaryEEWGroups;

static const RvvBinaryEEWGroups *rvv_binary_eew_groups(const RvvOperandLayout *layout) {
	static const RvvBinaryEEWGroups equal = {
		.relative_size = ALL_OPERANDS_EQUAL_EEW,
	};
	static const RvvBinaryEEWGroups widen = {
		.relative_size = OPERANDS_EEW_SMALL_AND_LARGE,
		.small_eew_operands = { RVV_OPERAND_SRC1, RVV_OPERAND_SRC2 },
		.large_eew_operands = { RVV_OPERAND_DST, RVV_OPERAND_NONE },
	};
	static const RvvBinaryEEWGroups widen_wide_source = {
		.relative_size = OPERANDS_EEW_SMALL_AND_LARGE,
		.small_eew_operands = { RVV_OPERAND_SRC2, RVV_OPERAND_NONE },
		.large_eew_operands = { RVV_OPERAND_DST, RVV_OPERAND_SRC1 },
	};
	static const RvvBinaryEEWGroups narrow = {
		.relative_size = OPERANDS_EEW_SMALL_AND_LARGE,
		.small_eew_operands = { RVV_OPERAND_DST, RVV_OPERAND_SRC2 },
		.large_eew_operands = { RVV_OPERAND_SRC1, RVV_OPERAND_NONE },
	};
	int destination = layout->destination_eew_shift;
	int source1 = layout->source1_eew_shift;
	int source2 = layout->source2_eew_shift;
	if (destination == source1 && source1 == source2) {
		return &equal;
	}
	if (source1 == source2 && source1 < destination) {
		return &widen;
	}
	if (source2 < destination && destination == source1) {
		return &widen_wide_source;
	}
	if (destination == source2 && destination < source1) {
		return &narrow;
	}
	return NULL;
}

/**
 * Lift an equal-EEW elementwise operation with ordinary vector data in vd and
 * vs2, plus an optional vector in vs1. A negative optional_vs1 denotes a
 * scalar or immediate expression embedded directly in result. The operands
 * all have EEW = SEW, the destination is not a packed mask, and v0 may only be
 * the optional predicate. The result expression and optional effect are
 * evaluated once per active lane and may reference locals prepared by
 * foreach_vec_element_lanewise(). The effect runs after depositing the lane
 * result.
 */
static RzILOpEffect *rvv_lift_elementwise_eew_equals_sew(RzAnalysis *analysis,
	int vd, int vs2, int optional_vs1, bool masked,
	RzILOpBitVector *result, RzILOpEffect *effect) {
	RvvOperandLayout layout = {
		.xlen = analysis->bits,
		.destination_base = vd,
		.source1_base = vs2,
		.source2_base = optional_vs1,
		.masked = masked,
	};
	RzILOpBool *legal = rvv_layout_legal(&layout);
	RzILOpEffect *update = SETL(RVV_DST_PHYREG,
		rz_riscv_rvv_deposit_element(RVV_DST_PHYREG, result, VARL(RVV_EEW_BIT_OFFSET),
			CAST(RVV_VLEN, IL_FALSE, VARL(RVV_EEW))));
	if (effect) {
		update = SEQ2(update, effect);
	}
	const RvvBinaryEEWGroups *eew_groups = rvv_binary_eew_groups(&layout);
	RvvOperandsEEWInfo eew_info = { .relative_size = eew_groups->relative_size };
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, vd, vs2, optional_vs1, eew_info,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, masked, update),
		NOP());
}

static RzILOpEffect *rvv_lift_vv_elementwise_eew_equals_sew(RzAnalysis *analysis, cs_insn *insn,
	RzILOpBitVector *result, RzILOpEffect *effect) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_eew_equals_sew(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[1].reg),
		rvv_vreg_index(ri->operands[2].reg),
		rvv_has_mask_operand(ri, 3), result, effect);
}

/* Ordinary .vx forms use vd, vs2, rs1. MAC forms use vd, rs1, vs2,
 * hence vector_operand is explicit rather than assumed to be operand 1. */
static RzILOpEffect *rvv_lift_vx_elementwise_eew_equals_sew(RzAnalysis *analysis, cs_insn *insn,
	unsigned vector_operand, RzILOpBitVector *result, RzILOpEffect *effect) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_eew_equals_sew(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[vector_operand].reg), -1,
		rvv_has_mask_operand(ri, 3), result, effect);
}

static RzILOpEffect *rvv_lift_vi_elementwise_eew_equals_sew(RzAnalysis *analysis, cs_insn *insn,
	RzILOpBitVector *result, RzILOpEffect *effect) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_eew_equals_sew(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[1].reg), -1,
		rvv_has_mask_operand(ri, 3), result, effect);
}

static RzILOpEffect *rvv_lift_elementwise_splat(RzAnalysis *analysis, cs_insn *insn,
	RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_eew_equals_sew(analysis,
		rvv_vreg_index(ri->operands[0].reg), -1, -1, false, value, NULL);
}

static RzILOpEffect *rvv_lift_vv_saturating(RzAnalysis *analysis, cs_insn *insn,
	RvvSaturatingOperation operation) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis, operation,
		rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG),
		rvv_binary_width());
	return rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn,
		result.value, result.set_vxsat);
}

static RzILOpEffect *rvv_lift_vx_saturating(RzAnalysis *analysis, cs_insn *insn,
	RvvSaturatingOperation operation) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis, operation,
		rvv_binary_operand(RVV_SRC1_PHYREG),
		rvv_x_element_operand(analysis, insn, 2, rvv_binary_width()),
		rvv_binary_width());
	return rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1,
		result.value, result.set_vxsat);
}

static RzILOpEffect *rvv_lift_vi_saturating(RzAnalysis *analysis, cs_insn *insn,
	RvvSaturatingOperation operation) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis, operation,
		rvv_binary_operand(RVV_SRC1_PHYREG),
		rvv_simm5_element_operand(insn, 2, rvv_binary_width()),
		rvv_binary_width());
	return rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn,
		result.value, result.set_vxsat);
}

typedef enum {
	RVV_BINARY_WIDEN,
	RVV_BINARY_WIDEN_WIDE_SOURCE,
	RVV_BINARY_NARROW,
} RvvMixedWidthBinaryLayout;

static bool rvv_mixed_width_operand_is_large(RvvMixedWidthBinaryLayout width_layout, RvvOperandRole operand) {
	switch (width_layout) {
	case RVV_BINARY_WIDEN:
		return operand == RVV_OPERAND_DST;
	case RVV_BINARY_WIDEN_WIDE_SOURCE:
		return operand == RVV_OPERAND_DST || operand == RVV_OPERAND_SRC1;
	case RVV_BINARY_NARROW:
		return operand == RVV_OPERAND_SRC1;
	}
	return false;
}

static RzILOpBitVector *rvv_mixed_width_operand_width(RvvMixedWidthBinaryLayout width_layout, RvvOperandRole operand) {
	return CAST(RVV_VLEN, IL_FALSE,
		VARL(rvv_mixed_width_operand_is_large(width_layout, operand) ? RVV_LARGE_EEW : RVV_SMALL_EEW));
}

static RzILOpBitVector *rvv_mixed_width_operand_offset(RvvMixedWidthBinaryLayout width_layout, RvvOperandRole operand) {
	return VARL(rvv_mixed_width_operand_is_large(width_layout, operand) ? RVV_LARGE_EEW_BIT_OFFSET : RVV_SMALL_EEW_BIT_OFFSET);
}

static RzILOpBitVector *rvv_mixed_width_binary_operand(RvvMixedWidthBinaryLayout width_layout,
	RvvOperandRole operand, const char *source) {
	return rz_riscv_rvv_extract_element(source,
		rvv_mixed_width_operand_offset(width_layout, operand),
		rvv_mixed_width_operand_width(width_layout, operand));
}

static RzILOpBitVector *rvv_mixed_width_add_sub(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2, bool subtract, bool sign_extend) {
	if (sign_extend) {
		source1 = rz_riscv_rvv_element_sign_extend(source1,
			rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_SRC1));
		source2 = rz_riscv_rvv_element_sign_extend(source2,
			rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_SRC2));
	}
	return subtract ? SUB(source1, source2) : ADD(source1, source2);
}

static RzILOpBitVector *rvv_mixed_width_multiply(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2,
	bool source1_signed, bool source2_signed) {
	if (source1_signed) {
		source1 = rz_riscv_rvv_element_sign_extend(source1,
			rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_SRC1));
	}
	if (source2_signed) {
		source2 = rz_riscv_rvv_element_sign_extend(source2,
			rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_SRC2));
	}
	return MUL(source1, source2);
}

static RzILOpBitVector *rvv_mixed_width_multiply_accumulate(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2,
	bool source1_signed, bool source2_signed) {
	return ADD(
		rvv_mixed_width_multiply(width_layout, source1, source2, source1_signed, source2_signed),
		rvv_mixed_width_binary_operand(width_layout, RVV_OPERAND_DST, RVV_DST_PHYREG));
}

static RzILOpBitVector *rvv_mixed_width_shift_right(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2, bool arithmetic) {
	RzILOpBitVector *source1_width = rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_SRC1);
	return arithmetic
		? rz_riscv_rvv_binary_sra(source1, source2, source1_width)
		: rz_riscv_rvv_binary_srl(source1, source2, source1_width);
}

static RzILOpEffect *rvv_lift_mixed_width_binary_core(RzAnalysis *analysis,
	int vd, int vs2, int optional_vs1, bool masked,
	RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	RvvOperandLayout layout = {
		.xlen = analysis->bits,
		.destination_base = vd,
		.destination_eew_shift = rvv_mixed_width_operand_is_large(width_layout, RVV_OPERAND_DST),
		.source1_base = vs2,
		.source1_eew_shift = rvv_mixed_width_operand_is_large(width_layout, RVV_OPERAND_SRC1),
		.source2_base = optional_vs1,
		.source2_eew_shift = rvv_mixed_width_operand_is_large(width_layout, RVV_OPERAND_SRC2),
		.masked = masked,
	};
	RzILOpBool *legal = rvv_layout_legal(&layout);
	RzILOpEffect *update = SETL(RVV_DST_PHYREG,
		rz_riscv_rvv_deposit_element(RVV_DST_PHYREG, value,
			rvv_mixed_width_operand_offset(width_layout, RVV_OPERAND_DST),
			rvv_mixed_width_operand_width(width_layout, RVV_OPERAND_DST)));

	const RvvBinaryEEWGroups *eew_groups = rvv_binary_eew_groups(&layout);
	int small_eew_shift = RZ_MIN(layout.destination_eew_shift,
		RZ_MIN(layout.source1_eew_shift, layout.source2_eew_shift));
	int large_eew_shift = RZ_MAX(layout.destination_eew_shift,
		RZ_MAX(layout.source1_eew_shift, layout.source2_eew_shift));
	RvvOperandsEEWInfo eew_info = {
		.relative_size = eew_groups->relative_size,
		.small_and_large = {
			.small_eew_operands = {
				eew_groups->small_eew_operands[0],
				eew_groups->small_eew_operands[1],
			},
			.large_eew_operands = {
				eew_groups->large_eew_operands[0],
				eew_groups->large_eew_operands[1],
			},
			.small_eew = rvv_eew_for_shift(analysis->bits, small_eew_shift),
			.large_eew = rvv_eew_for_shift(analysis->bits, large_eew_shift),
		},
	};
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, vd, vs2, optional_vs1, eew_info,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, masked, update),
		NOP());
}

static RzILOpEffect *rvv_lift_vv_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_mixed_width_binary_core(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[1].reg),
		rvv_vreg_index(ri->operands[2].reg),
		rvv_has_mask_operand(ri, 3), width_layout, value);
}

static RzILOpEffect *rvv_lift_vx_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	unsigned vector_operand, RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_mixed_width_binary_core(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[vector_operand].reg), -1,
		rvv_has_mask_operand(ri, 3), width_layout, value);
}

static RzILOpEffect *rvv_lift_vi_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_mixed_width_binary_core(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[1].reg), -1,
		rvv_has_mask_operand(ri, 3), width_layout, value);
}

static RzILOpEffect *rvv_lift_vector_move(RzAnalysis *analysis, cs_insn *insn) {
	cs_riscv *ri = &insn->detail->riscv;

	int vd = rvv_vreg_index(ri->operands[0].reg);
	int source = rvv_vreg_index(ri->operands[1].reg);

	RvvOperandLayout layout = {
		.xlen = analysis->bits,
		.destination_base = vd,
		.source1_base = source,
		.source2_base = -1,
	};
	RzILOpBool *legal = rvv_layout_legal(&layout);
	// self-move optimizes to essentially nothing (but legality and zeroing vstart must be be done in all cases)
	if (vd == source) {
		return BRANCH(legal, SETG("vstart", UN(analysis->bits, 0)), NOP());
	}
	RzILOpBitVector *all_ones = LOGNOT(UN(RVV_VLEN, 0));
	RzILOpBitVector *range_mask = LOGAND(
		SHIFTR0(DUP(all_ones), SUB(UN(RVV_VLEN, RVV_VLEN), VARL(RVV_EFFECT_END_BIT))),
		SHIFTL0(all_ones, VARL(RVV_EEW_BIT_OFFSET)));
	RzILOpEffect *update = SETL(RVV_DST_PHYREG,
		LOGOR(LOGAND(VARL(RVV_DST_PHYREG), LOGNOT(VARL(RVV_RANGE_MASK))),
			LOGAND(VARL(RVV_SRC1_PHYREG), VARL(RVV_RANGE_MASK))));
	RzILOpEffect *effect = SEQ3(
		SETL(RVV_EFFECT_END_BIT,
			MUL(CAST(RVV_VLEN, IL_FALSE,
				    SUB(ADD(VARL(RVV_EFFECT_END_ELEM), VARL(RVV_EEW_ELEMENTS_PER_PHYREG)),
					    VARL(RVV_EEW_PHYREG_END_ELEM))),
				CAST(RVV_VLEN, IL_FALSE, VARL(RVV_EEW)))),
		SETL(RVV_RANGE_MASK, range_mask),
		update);
	RvvOperandsEEWInfo eew_info = { .relative_size = ALL_OPERANDS_EQUAL_EEW };
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, vd, source, -1, eew_info,
			RVV_LANEWISE_EFFECT_FULL_PHYREG, false, effect),
		NOP());
}

#define RVV_BINARY_VALUE(operation_name, source1, source2) \
	rz_riscv_rvv_binary_##operation_name(source1, source2, rvv_binary_width())

#define DEFINE_RVV_VV_BINARY_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG)), NULL))

#define DEFINE_RVV_VX_BINARY_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, rvv_binary_width())), NULL))

#define DEFINE_RVV_VI_BINARY_LIFTER(lifter_name, operation_name, immediate_builder) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), immediate_builder(insn, 2, rvv_binary_width())), NULL))

#define DEFINE_RVV_VV_MAC_LIFTER(lifter_name, operation) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rvv_binary_mac_value(operation, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG)), NULL))

#define DEFINE_RVV_VX_MAC_LIFTER(lifter_name, operation) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 2, rvv_binary_mac_value(operation, rvv_x_element_operand(analysis, insn, 1, rvv_binary_width()), rvv_binary_operand(RVV_SRC1_PHYREG)), NULL))

#define DEFINE_RVV_VV_AVERAGE_LIFTER(lifter_name, subtract, sign) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rvv_binary_average(analysis, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG), subtract, sign), NULL))

#define DEFINE_RVV_VX_AVERAGE_LIFTER(lifter_name, subtract, sign) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, rvv_binary_average(analysis, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, rvv_binary_width()), subtract, sign), NULL))

#define DEFINE_RVV_VV_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rvv_binary_scaling_shift(analysis, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG), arithmetic), NULL))

#define DEFINE_RVV_VX_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, rvv_binary_scaling_shift(analysis, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, rvv_binary_width()), arithmetic), NULL))

#define DEFINE_RVV_VI_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, rvv_binary_scaling_shift(analysis, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_uimm5_element_operand(insn, 2, rvv_binary_width()), arithmetic), NULL))

#define RVV_MIXED_VECTOR(width_layout, operand, source) \
	rvv_mixed_width_binary_operand(width_layout, operand, source)
#define RVV_MIXED_SCALAR(width_layout, operand, scalar_pos) \
	rvv_x_element_operand(analysis, insn, scalar_pos, rvv_mixed_width_operand_width(width_layout, operand))

#define DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(lifter_name, width_layout, subtract, sign_extend) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_mixed_width_binary(analysis, insn, width_layout, rvv_mixed_width_add_sub(width_layout, RVV_MIXED_VECTOR(width_layout, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_VECTOR(width_layout, RVV_OPERAND_SRC2, RVV_SRC2_PHYREG), subtract, sign_extend)))

#define DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(lifter_name, width_layout, subtract, sign_extend) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_mixed_width_binary(analysis, insn, 1, width_layout, rvv_mixed_width_add_sub(width_layout, RVV_MIXED_VECTOR(width_layout, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_SCALAR(width_layout, RVV_OPERAND_SRC2, 2), subtract, sign_extend)))

#define DEFINE_RVV_VV_MIXED_MULTIPLY_LIFTER(lifter_name, source1_signed, source2_signed) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_mixed_width_binary(analysis, insn, RVV_BINARY_WIDEN, rvv_mixed_width_multiply(RVV_BINARY_WIDEN, RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC2, RVV_SRC2_PHYREG), source1_signed, source2_signed)))

#define DEFINE_RVV_VX_MIXED_MULTIPLY_LIFTER(lifter_name, source1_signed, source2_signed) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_mixed_width_binary(analysis, insn, 1, RVV_BINARY_WIDEN, rvv_mixed_width_multiply(RVV_BINARY_WIDEN, RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_SCALAR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC2, 2), source1_signed, source2_signed)))

#define DEFINE_RVV_VV_MIXED_MAC_LIFTER(lifter_name, source1_signed, source2_signed) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_mixed_width_binary(analysis, insn, RVV_BINARY_WIDEN, rvv_mixed_width_multiply_accumulate(RVV_BINARY_WIDEN, RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC2, RVV_SRC2_PHYREG), source1_signed, source2_signed)))

#define DEFINE_RVV_VX_MIXED_MAC_LIFTER(lifter_name, vector_signed, scalar_signed) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_mixed_width_binary(analysis, insn, 2, RVV_BINARY_WIDEN, rvv_mixed_width_multiply_accumulate(RVV_BINARY_WIDEN, RVV_MIXED_VECTOR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_SCALAR(RVV_BINARY_WIDEN, RVV_OPERAND_SRC2, 1), vector_signed, scalar_signed)))

#define DEFINE_RVV_VV_NARROW_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_mixed_width_binary(analysis, insn, RVV_BINARY_NARROW, rvv_mixed_width_shift_right(RVV_BINARY_NARROW, RVV_MIXED_VECTOR(RVV_BINARY_NARROW, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_VECTOR(RVV_BINARY_NARROW, RVV_OPERAND_SRC2, RVV_SRC2_PHYREG), arithmetic)))

#define DEFINE_RVV_VX_NARROW_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_mixed_width_binary(analysis, insn, 1, RVV_BINARY_NARROW, rvv_mixed_width_shift_right(RVV_BINARY_NARROW, RVV_MIXED_VECTOR(RVV_BINARY_NARROW, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), RVV_MIXED_SCALAR(RVV_BINARY_NARROW, RVV_OPERAND_SRC2, 2), arithmetic)))

#define DEFINE_RVV_VI_NARROW_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_mixed_width_binary(analysis, insn, RVV_BINARY_NARROW, rvv_mixed_width_shift_right(RVV_BINARY_NARROW, RVV_MIXED_VECTOR(RVV_BINARY_NARROW, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), rvv_uimm5_element_operand(insn, 2, rvv_mixed_width_operand_width(RVV_BINARY_NARROW, RVV_OPERAND_SRC2)), arithmetic)))

DEFINE_RVV_VV_BINARY_LIFTER(vadd_vv, add)
DEFINE_RVV_VX_BINARY_LIFTER(vadd_vx, add)
DEFINE_RVV_VI_BINARY_LIFTER(vadd_vi, add, rvv_simm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vsub_vv, sub)
DEFINE_RVV_VX_BINARY_LIFTER(vsub_vx, sub)
DEFINE_RVV_LIFTER(vrsub_vx, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, RVV_BINARY_VALUE(sub, rvv_x_element_operand(analysis, insn, 2, rvv_binary_width()), rvv_binary_operand(RVV_SRC1_PHYREG)), NULL))
DEFINE_RVV_LIFTER(vrsub_vi, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(sub, rvv_simm5_element_operand(insn, 2, rvv_binary_width()), rvv_binary_operand(RVV_SRC1_PHYREG)), NULL))
DEFINE_RVV_VV_BINARY_LIFTER(vand_vv, and)
DEFINE_RVV_VX_BINARY_LIFTER(vand_vx, and)
DEFINE_RVV_VI_BINARY_LIFTER(vand_vi, and, rvv_simm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vor_vv, or)
DEFINE_RVV_VX_BINARY_LIFTER(vor_vx, or)
DEFINE_RVV_VI_BINARY_LIFTER(vor_vi, or, rvv_simm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vxor_vv, xor)
DEFINE_RVV_VX_BINARY_LIFTER(vxor_vx, xor)
DEFINE_RVV_VI_BINARY_LIFTER(vxor_vi, xor, rvv_simm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vsll_vv, sll)
DEFINE_RVV_VX_BINARY_LIFTER(vsll_vx, sll)
DEFINE_RVV_VI_BINARY_LIFTER(vsll_vi, sll, rvv_uimm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vsrl_vv, srl)
DEFINE_RVV_VX_BINARY_LIFTER(vsrl_vx, srl)
DEFINE_RVV_VI_BINARY_LIFTER(vsrl_vi, srl, rvv_uimm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vsra_vv, sra)
DEFINE_RVV_VX_BINARY_LIFTER(vsra_vx, sra)
DEFINE_RVV_VI_BINARY_LIFTER(vsra_vi, sra, rvv_uimm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vminu_vv, minu)
DEFINE_RVV_VX_BINARY_LIFTER(vminu_vx, minu)
DEFINE_RVV_VV_BINARY_LIFTER(vmin_vv, min)
DEFINE_RVV_VX_BINARY_LIFTER(vmin_vx, min)
DEFINE_RVV_VV_BINARY_LIFTER(vmaxu_vv, maxu)
DEFINE_RVV_VX_BINARY_LIFTER(vmaxu_vx, maxu)
DEFINE_RVV_VV_BINARY_LIFTER(vmax_vv, max)
DEFINE_RVV_VX_BINARY_LIFTER(vmax_vx, max)
DEFINE_RVV_VV_BINARY_LIFTER(vmul_vv, mul)
DEFINE_RVV_VX_BINARY_LIFTER(vmul_vx, mul)
DEFINE_RVV_VV_BINARY_LIFTER(vmulh_vv, mulh)
DEFINE_RVV_VX_BINARY_LIFTER(vmulh_vx, mulh)
DEFINE_RVV_VV_BINARY_LIFTER(vmulhu_vv, mulhu)
DEFINE_RVV_VX_BINARY_LIFTER(vmulhu_vx, mulhu)
DEFINE_RVV_VV_BINARY_LIFTER(vmulhsu_vv, mulhsu)
DEFINE_RVV_VX_BINARY_LIFTER(vmulhsu_vx, mulhsu)
DEFINE_RVV_VV_BINARY_LIFTER(vdivu_vv, divu)
DEFINE_RVV_VX_BINARY_LIFTER(vdivu_vx, divu)
DEFINE_RVV_VV_BINARY_LIFTER(vdiv_vv, div)
DEFINE_RVV_VX_BINARY_LIFTER(vdiv_vx, div)
DEFINE_RVV_VV_BINARY_LIFTER(vremu_vv, remu)
DEFINE_RVV_VX_BINARY_LIFTER(vremu_vx, remu)
DEFINE_RVV_VV_BINARY_LIFTER(vrem_vv, rem)
DEFINE_RVV_VX_BINARY_LIFTER(vrem_vx, rem)
DEFINE_RVV_VV_MAC_LIFTER(vmacc_vv, RVV_MAC_VMACC)
DEFINE_RVV_VX_MAC_LIFTER(vmacc_vx, RVV_MAC_VMACC)
DEFINE_RVV_VV_MAC_LIFTER(vnmsac_vv, RVV_MAC_VNMSAC)
DEFINE_RVV_VX_MAC_LIFTER(vnmsac_vx, RVV_MAC_VNMSAC)
DEFINE_RVV_VV_MAC_LIFTER(vmadd_vv, RVV_MAC_VMADD)
DEFINE_RVV_VX_MAC_LIFTER(vmadd_vx, RVV_MAC_VMADD)
DEFINE_RVV_VV_MAC_LIFTER(vnmsub_vv, RVV_MAC_VNMSUB)
DEFINE_RVV_VX_MAC_LIFTER(vnmsub_vx, RVV_MAC_VNMSUB)
DEFINE_RVV_VV_AVERAGE_LIFTER(vaaddu_vv, false, false)
DEFINE_RVV_VX_AVERAGE_LIFTER(vaaddu_vx, false, false)
DEFINE_RVV_VV_AVERAGE_LIFTER(vaadd_vv, false, true)
DEFINE_RVV_VX_AVERAGE_LIFTER(vaadd_vx, false, true)
DEFINE_RVV_VV_AVERAGE_LIFTER(vasubu_vv, true, false)
DEFINE_RVV_VX_AVERAGE_LIFTER(vasubu_vx, true, false)
DEFINE_RVV_VV_AVERAGE_LIFTER(vasub_vv, true, true)
DEFINE_RVV_VX_AVERAGE_LIFTER(vasub_vx, true, true)
DEFINE_RVV_VV_SCALING_SHIFT_LIFTER(vssrl_vv, false)
DEFINE_RVV_VX_SCALING_SHIFT_LIFTER(vssrl_vx, false)
DEFINE_RVV_VI_SCALING_SHIFT_LIFTER(vssrl_vi, false)
DEFINE_RVV_VV_SCALING_SHIFT_LIFTER(vssra_vv, true)
DEFINE_RVV_VX_SCALING_SHIFT_LIFTER(vssra_vx, true)
DEFINE_RVV_VI_SCALING_SHIFT_LIFTER(vssra_vi, true)
DEFINE_RVV_LIFTER(vsaddu_vv, rvv_lift_vv_saturating(analysis, insn, RVV_SAT_ADDU))
DEFINE_RVV_LIFTER(vsaddu_vx, rvv_lift_vx_saturating(analysis, insn, RVV_SAT_ADDU))
DEFINE_RVV_LIFTER(vsaddu_vi, rvv_lift_vi_saturating(analysis, insn, RVV_SAT_ADDU))
DEFINE_RVV_LIFTER(vsadd_vv, rvv_lift_vv_saturating(analysis, insn, RVV_SAT_ADD))
DEFINE_RVV_LIFTER(vsadd_vx, rvv_lift_vx_saturating(analysis, insn, RVV_SAT_ADD))
DEFINE_RVV_LIFTER(vsadd_vi, rvv_lift_vi_saturating(analysis, insn, RVV_SAT_ADD))
DEFINE_RVV_LIFTER(vssubu_vv, rvv_lift_vv_saturating(analysis, insn, RVV_SAT_SUBU))
DEFINE_RVV_LIFTER(vssubu_vx, rvv_lift_vx_saturating(analysis, insn, RVV_SAT_SUBU))
DEFINE_RVV_LIFTER(vssub_vv, rvv_lift_vv_saturating(analysis, insn, RVV_SAT_SUB))
DEFINE_RVV_LIFTER(vssub_vx, rvv_lift_vx_saturating(analysis, insn, RVV_SAT_SUB))
DEFINE_RVV_LIFTER(vsmul_vv, rvv_lift_vv_saturating(analysis, insn, RVV_SAT_MUL))
DEFINE_RVV_LIFTER(vsmul_vx, rvv_lift_vx_saturating(analysis, insn, RVV_SAT_MUL))

DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwaddu_vv, RVV_BINARY_WIDEN, false, false)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwaddu_vx, RVV_BINARY_WIDEN, false, false)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwadd_vv, RVV_BINARY_WIDEN, false, true)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwadd_vx, RVV_BINARY_WIDEN, false, true)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwsubu_vv, RVV_BINARY_WIDEN, true, false)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwsubu_vx, RVV_BINARY_WIDEN, true, false)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwsub_vv, RVV_BINARY_WIDEN, true, true)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwsub_vx, RVV_BINARY_WIDEN, true, true)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwaddu_wv, RVV_BINARY_WIDEN_WIDE_SOURCE, false, false)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwaddu_wx, RVV_BINARY_WIDEN_WIDE_SOURCE, false, false)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwadd_wv, RVV_BINARY_WIDEN_WIDE_SOURCE, false, true)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwadd_wx, RVV_BINARY_WIDEN_WIDE_SOURCE, false, true)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwsubu_wv, RVV_BINARY_WIDEN_WIDE_SOURCE, true, false)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwsubu_wx, RVV_BINARY_WIDEN_WIDE_SOURCE, true, false)
DEFINE_RVV_VV_MIXED_ADD_SUB_LIFTER(vwsub_wv, RVV_BINARY_WIDEN_WIDE_SOURCE, true, true)
DEFINE_RVV_VX_MIXED_ADD_SUB_LIFTER(vwsub_wx, RVV_BINARY_WIDEN_WIDE_SOURCE, true, true)
DEFINE_RVV_VV_MIXED_MULTIPLY_LIFTER(vwmulu_vv, false, false)
DEFINE_RVV_VX_MIXED_MULTIPLY_LIFTER(vwmulu_vx, false, false)
DEFINE_RVV_VV_MIXED_MULTIPLY_LIFTER(vwmul_vv, true, true)
DEFINE_RVV_VX_MIXED_MULTIPLY_LIFTER(vwmul_vx, true, true)
DEFINE_RVV_VV_MIXED_MULTIPLY_LIFTER(vwmulsu_vv, true, false)
DEFINE_RVV_VX_MIXED_MULTIPLY_LIFTER(vwmulsu_vx, true, false)
DEFINE_RVV_VV_MIXED_MAC_LIFTER(vwmaccu_vv, false, false)
DEFINE_RVV_VX_MIXED_MAC_LIFTER(vwmaccu_vx, false, false)
DEFINE_RVV_VV_MIXED_MAC_LIFTER(vwmacc_vv, true, true)
DEFINE_RVV_VX_MIXED_MAC_LIFTER(vwmacc_vx, true, true)
DEFINE_RVV_VV_MIXED_MAC_LIFTER(vwmaccsu_vv, true, false)
DEFINE_RVV_VX_MIXED_MAC_LIFTER(vwmaccsu_vx, false, true)
DEFINE_RVV_VX_MIXED_MAC_LIFTER(vwmaccus_vx, true, false)
DEFINE_RVV_VV_NARROW_SHIFT_LIFTER(vnsrl_wv, false)
DEFINE_RVV_VX_NARROW_SHIFT_LIFTER(vnsrl_wx, false)
DEFINE_RVV_VI_NARROW_SHIFT_LIFTER(vnsrl_wi, false)
DEFINE_RVV_VV_NARROW_SHIFT_LIFTER(vnsra_wv, true)
DEFINE_RVV_VX_NARROW_SHIFT_LIFTER(vnsra_wx, true)
DEFINE_RVV_VI_NARROW_SHIFT_LIFTER(vnsra_wi, true)

DEFINE_RVV_LIFTER(vmv_v_v, rvv_lift_vector_move(analysis, insn))
DEFINE_RVV_LIFTER(vmv_v_x, rvv_lift_elementwise_splat(analysis, insn, rvv_x_element_operand(analysis, insn, 1, rvv_binary_width())))
DEFINE_RVV_LIFTER(vmv_v_i, rvv_lift_elementwise_splat(analysis, insn, rvv_simm5_element_operand(insn, 1, rvv_binary_width())))
