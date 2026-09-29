// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v.h"
#include "riscv_il_v_base.h"
#include "riscv_il_v_elem_ops.h"
#include "riscv_il_lanewise.h"

#include "analysis_private.h"
#include "capstone.h"
#include "riscv_il_base.h"

#include <rz_il/rz_il_opbuilder_begin.h>

static const char *const RVV_BIT_OFFSET = "_rvv_bit_offset";
static const char *const RVV_CHUNK = "_rvv_chunk";
static const char *const RVV_CHUNK_BEGIN = "_rvv_chunk_begin";
static const char *const RVV_CHUNK_END = "_rvv_chunk_end";
static const char *const RVV_DST = "_rvv_dst";
static const char *const RVV_EFFECT_END_BIT = "_rvv_effect_end_bit";
static const char *const RVV_ELEMENTS = "_rvv_elements";
static const char *const RVV_EVL = "_rvv_evl";
static const char *const RVV_I = "_rvv_i";
static const char *const RVV_LOCAL_LANE = "_rvv_local_lane";
static const char *const RVV_RANGE_MASK = "_rvv_range_mask";
static const char *const RVV_SEW = "_rvv_sew";
static const char *const RVV_VS2 = "_rvv_vs2";

static RzILOpBitVector *rvv_chunk_offset(void) {
	return VARL(RVV_BIT_OFFSET);
}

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

static RzILOpEffect *rvv_lift_integer_extend(RzAnalysis *analysis, cs_insn *insn, unsigned factor, bool sign_extend) {
	cs_riscv *ri = &insn->detail->riscv;

	bool masked = rvv_has_mask_operand(ri, 2);

	int vd = rvv_vreg_index(ri->operands[0].reg);
	int vs2 = rvv_vreg_index(ri->operands[1].reg);

	int shift = factor == 2 ? 1 : factor == 4 ? 2
						  : 3;

	RvvOperandLayout layout = {
		.xlen = analysis->bits,
		.destination_base = vd,
		.source1_base = vs2,
		.source1_eew_shift = -shift,
		.source2_base = -1,
		.masked = masked,
	};
	RzILOpBool *legal = rvv_layout_legal(&layout);
	RzILOpBitVector *src_width = CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SMALL_EEW));
	RzILOpBitVector *source_element = rz_riscv_rvv_extract_element(RVV_SRC1_PHYREG,
		VARL(RVV_SMALL_EEW_BIT_OFFSET), sign_extend ? DUP(src_width) : src_width);
	RzILOpBitVector *result = sign_extend
		? rz_riscv_rvv_element_sign_extend(source_element, src_width)
		: source_element;
	RzILOpEffect *update = SETL(RVV_DST_PHYREG,
		rz_riscv_rvv_deposit_element(RVV_DST_PHYREG, result, VARL(RVV_LARGE_EEW_BIT_OFFSET),
			CAST(RVV_VLEN, IL_FALSE, VARL(RVV_LARGE_EEW))));
	RvvOperandsEEWInfo eew_info = {
		.relative_size = OPERANDS_EEW_SMALL_AND_LARGE,
		.small_and_large = {
			.small_eew_operands = { RVV_OPERAND_SRC1, RVV_OPERAND_NONE },
			.large_eew_operands = { RVV_OPERAND_DST, RVV_OPERAND_NONE },
			.small_eew = rvv_eew_for_shift(analysis->bits, -shift),
			.large_eew = rvv_eew_for_shift(analysis->bits, 0),
		},
	};
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, vd, vs2, -1, eew_info,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, masked, update),
		NOP());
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

static RzILOpEffect *rvv_copy_whole_registers(int vd, int vs2, unsigned nregs) {
	RzILOpEffect *result = SETG(rvv_vreg_name(vd), VARG(rvv_vreg_name(vs2)));
	for (unsigned j = 1; j < nregs; j++) {
		result = SEQ2(result, SETG(rvv_vreg_name(vd + j), VARG(rvv_vreg_name(vs2 + j))));
	}
	return result;
}

static RzILOpEffect *rvv_copy_remaining_whole_registers(int vd, int vs2, unsigned nregs, ut32 xlen) {
	RzILOpEffect *result = NOP();
	for (unsigned chunk = 1; chunk < nregs; chunk++) {
		result = SEQ2(result, BRANCH(ULT(VARL(RVV_CHUNK), UN(xlen, chunk)), SETG(rvv_vreg_name(vd + chunk), VARG(rvv_vreg_name(vs2 + chunk))), NOP()));
	}
	return result;
}

static RzILOpEffect *rvv_lift_whole_move(RzAnalysis *analysis, cs_insn *insn, unsigned nregs) {
	cs_riscv *ri = &insn->detail->riscv;

	int vd = rvv_vreg_index(ri->operands[0].reg);
	int vs2 = rvv_vreg_index(ri->operands[1].reg);

	if (!is_valid_base_for_group(vd, nregs == 1 ? 0 : nregs == 2 ? 1
			    : nregs == 4                             ? 2
								     : 3) ||
		!is_valid_base_for_group(vs2, nregs == 1 ? 0 : nregs == 2 ? 1
				: nregs == 4                              ? 2
									  : 3)) {
		return NOP();
	}
	RzILOpBitVector *width = CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW));
	RzILOpBitVector *value = rz_riscv_rvv_extract_element(RVV_VS2, rvv_chunk_offset(), DUP(width));
	RzILOpEffect *update = SETL(RVV_DST, rz_riscv_rvv_deposit_element(RVV_DST, value, rvv_chunk_offset(), CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW))));
	RzILOpEffect *body = SEQ4(
		SETL(RVV_LOCAL_LANE, SUB(VARL(RVV_I), VARL(RVV_CHUNK_BEGIN))),
		SETL(RVV_BIT_OFFSET, MUL(CAST(RVV_VLEN, IL_FALSE, VARL(RVV_LOCAL_LANE)), CAST(RVV_VLEN, IL_FALSE, VARL(RVV_SEW)))),
		update,
		SETL(RVV_I, ADD(VARL(RVV_I), UN(analysis->bits, 1))));
	RzILOpEffect *execute = SEQN(13,
		SETL(RVV_SEW, rvv_sew_xlen(analysis->bits)),
		SETL(RVV_ELEMENTS, DIV(UN(analysis->bits, RVV_VLEN), VARL(RVV_SEW))),
		SETL(RVV_EVL, MUL(UN(analysis->bits, nregs), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK, DIV(VARG("vstart"), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK_BEGIN, MUL(VARL(RVV_CHUNK), VARL(RVV_ELEMENTS))),
		SETL(RVV_CHUNK_END, ADD(VARL(RVV_CHUNK_BEGIN), VARL(RVV_ELEMENTS))),
		SETL(RVV_I, VARG("vstart")),
		SETL(RVV_VS2, rvv_select_physical_register(vs2, nregs, RVV_CHUNK, analysis->bits)),
		SETL(RVV_DST, rvv_select_physical_register(vd, nregs, RVV_CHUNK, analysis->bits)),
		REPEAT(AND(ULT(VARL(RVV_I), VARL(RVV_EVL)), ULT(VARL(RVV_I), VARL(RVV_CHUNK_END))), body),
		BRANCH(ULT(VARG("vstart"), VARL(RVV_EVL)),
			rvv_commit_physical_register(vd, nregs, RVV_CHUNK, RVV_DST, analysis->bits), NOP()),
		rvv_copy_remaining_whole_registers(vd, vs2, nregs, analysis->bits),
		SETG("vstart", UN(analysis->bits, 0)));
	/* At vstart=0 this is a vtype-independent whole-register copy.  A nonzero
	 * vstart selects one partial SEW chunk; all later physical registers copy whole. */
	return BRANCH(IS_ZERO(VARG("vstart")),
		SEQ2(rvv_copy_whole_registers(vd, vs2, nregs), SETG("vstart", UN(analysis->bits, 0))),
		execute);
}

static RzILOpBitVector *rvv_vlmax(ut32 xlen, RzILOpBitVector *vtype) {
	RzILOpBitVector *lmul = CAST(3, IL_FALSE, DUP(vtype));
	RzILOpBitVector *base = ITE(EQ(DUP(lmul), UN(3, 1)), UN(xlen, 128),
		ITE(EQ(DUP(lmul), UN(3, 2)), UN(xlen, 256), ITE(EQ(DUP(lmul), UN(3, 3)), UN(xlen, 512), ITE(EQ(DUP(lmul), UN(3, 5)), UN(xlen, 8), ITE(EQ(DUP(lmul), UN(3, 6)), UN(xlen, 16), ITE(EQ(lmul, UN(3, 7)), UN(xlen, 32), UN(xlen, 64)))))));
	RzILOpBitVector *vsew = CAST(3, IL_FALSE, SHIFTR0(vtype, UN(xlen, 3)));
	return SHIFTR0(base, CAST(xlen, IL_FALSE, vsew));
}

static RzILOpEffect *rvv_set_config(RzAnalysis *analysis, uint32_t rd,
	RzILOpBitVector *avl, RzILOpBitVector *vtype, RzILOpBool *extra_legal) {
	RzILOpBool *combination = NULL;
	for (unsigned sewlog = 0; sewlog < 4; sewlog++) {
		for (unsigned enc = 0; enc < 8; enc++) {
			RvvLmulExponent lmul = rvv_lmul_exp(enc);
			if (lmul.valid && (int)sewlog <= lmul.value + 3) {
				combination = rvv_or(combination, AND(EQ(CAST(3, IL_FALSE, SHIFTR0(DUP(vtype), UN(analysis->bits, 3))), UN(3, sewlog)), EQ(CAST(3, IL_FALSE, DUP(vtype)), UN(3, enc))));
			}
		}
	}
	RzILOpBool *legal = AND(EQ(SHIFTR0(DUP(vtype), UN(analysis->bits, 8)), UN(analysis->bits, 0)),
		AND(combination, extra_legal));
	RzILOpBitVector *vlmax = rvv_vlmax(analysis->bits, DUP(vtype));
	RzILOpBitVector *vl = ITE(ULE(DUP(avl), DUP(vlmax)), avl, vlmax);
	RzILOpBitVector *vill = UN(analysis->bits, analysis->bits == 64 ? (1ULL << 63) : (1ULL << 31));
	return SEQ2(
		BRANCH(legal,
			SEQ3(riscv_il_set_reg(rd, DUP(vl)), SETG("vl", vl), SETG("vtype", vtype)),
			SEQ3(riscv_il_set_reg(rd, UN(analysis->bits, 0)), SETG("vl", UN(analysis->bits, 0)), SETG("vtype", vill))),
		SETG("vstart", UN(analysis->bits, 0)));
}

static RzILOpEffect *rvv_lift_config_register_avl(RzAnalysis *analysis, cs_insn *insn, bool register_vtype) {
	cs_riscv *ri = &insn->detail->riscv;
	bool rd_is_zero = ri->operands[0].reg == RISCV_REG_X0;
	bool rs1_is_zero = ri->operands[1].reg == RISCV_REG_X0;
	RzILOpBitVector *vtype = register_vtype
		? riscv_il_get_reg(analysis->bits, ri->operands[2].reg)
		: UN(analysis->bits, ri->operands[2].imm);
	RzILOpBitVector *avl;
	RzILOpBool *extra_legal = IL_TRUE;
	if (!rs1_is_zero) {
		avl = riscv_il_get_reg(analysis->bits, ri->operands[1].reg);
	} else if (!rd_is_zero) {
		avl = UN(analysis->bits, UT64_MAX);
	} else {
		avl = VARG("vl");
		extra_legal = EQ(rvv_vlmax(analysis->bits, DUP(vtype)), rvv_vlmax(analysis->bits, VARG("vtype")));
	}
	return rvv_set_config(analysis, ri->operands[0].reg, avl, vtype, extra_legal);
}

static RzILOpEffect *rvv_lift_config_immediate_avl(RzAnalysis *analysis, cs_insn *insn) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_set_config(analysis, ri->operands[0].reg,
		UN(analysis->bits, ri->operands[1].imm & 0x1f),
		UN(analysis->bits, ri->operands[2].imm), IL_TRUE);
}

#define DEFINE_RVV_LIFTER(name, lift) \
	RzILOpEffect *rz_riscv_lift_##name(RzAnalysis *analysis, RzAnalysisOp *op, \
		cs_insn *insn, ut64 current_addr, size_t size) { \
		(void)op; \
		(void)current_addr; \
		(void)size; \
		return (lift); \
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

DEFINE_RVV_LIFTER(vzext_vf2, rvv_lift_integer_extend(analysis, insn, 2, false))
DEFINE_RVV_LIFTER(vzext_vf4, rvv_lift_integer_extend(analysis, insn, 4, false))
DEFINE_RVV_LIFTER(vzext_vf8, rvv_lift_integer_extend(analysis, insn, 8, false))
DEFINE_RVV_LIFTER(vsext_vf2, rvv_lift_integer_extend(analysis, insn, 2, true))
DEFINE_RVV_LIFTER(vsext_vf4, rvv_lift_integer_extend(analysis, insn, 4, true))
DEFINE_RVV_LIFTER(vsext_vf8, rvv_lift_integer_extend(analysis, insn, 8, true))

DEFINE_RVV_LIFTER(vsetvli, rvv_lift_config_register_avl(analysis, insn, false))
DEFINE_RVV_LIFTER(vsetivli, rvv_lift_config_immediate_avl(analysis, insn))
DEFINE_RVV_LIFTER(vsetvl, rvv_lift_config_register_avl(analysis, insn, true))

DEFINE_RVV_LIFTER(vmv_v_v, rvv_lift_vector_move(analysis, insn))
DEFINE_RVV_LIFTER(vmv1r_v, rvv_lift_whole_move(analysis, insn, 1))
DEFINE_RVV_LIFTER(vmv2r_v, rvv_lift_whole_move(analysis, insn, 2))
DEFINE_RVV_LIFTER(vmv4r_v, rvv_lift_whole_move(analysis, insn, 4))
DEFINE_RVV_LIFTER(vmv8r_v, rvv_lift_whole_move(analysis, insn, 8))
