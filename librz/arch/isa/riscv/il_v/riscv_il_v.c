// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#include "riscv_il_v.h"
#include "riscv_il_v_base.h"
#include "riscv_il_v_element_processor.h"
#include "riscv_il_lanewise.h"

#include "analysis_private.h"
#include "capstone.h"
#include "../riscv_il_base.h"

#include <rz_il/rz_il_opbuilder_begin.h>

static const char *const RVV_EFFECT_END_BIT = "_rvv_effect_end_bit";
static const char *const RVV_RANGE_MASK = "_rvv_range_mask";

static RzILOpBitVector *rvv_binary_operand(const char *source) {
	return rz_riscv_rvv_extract_element(source, VARL(RVV_EEW_BIT_OFFSET), RVV_EEW);
}

/* RVV scalar integer operands are sign-extended from XLEN and then truncated
 * to the operand EEW.  Keeping the upper container bits clear is important:
 * the fixed RVV_VLEN-bit value is a storage convention, not a widened value. */
static RzILOpBitVector *rvv_x_element_operand(RzAnalysis *analysis, cs_insn *insn,
	unsigned operand_index, const char *width_varname) {
	RzILOpBitVector *value = riscv_il_get_reg(analysis->bits,
		insn->detail->riscv.operands[operand_index].reg);
	value = CAST(RVV_VLEN, MSB(DUP(value)), value);
	return rz_riscv_rvv_element_mask_to_width(value, width_varname);
}

static RzILOpBitVector *rvv_simm5_element_operand(cs_insn *insn,
	unsigned operand_index, const char *width_varname) {
	ut64 immediate = (ut64)insn->detail->riscv.operands[operand_index].imm & 0x1f;
	RzILOpBitVector *value = UN(5, immediate);
	value = CAST(RVV_VLEN, MSB(DUP(value)), value);
	return rz_riscv_rvv_element_mask_to_width(value, width_varname);
}

static RzILOpBitVector *rvv_uimm5_element_operand(cs_insn *insn,
	unsigned operand_index, const char *width_varname) {
	ut64 immediate = (ut64)insn->detail->riscv.operands[operand_index].imm & 0x1f;
	return rz_riscv_rvv_element_mask_to_width(rz_riscv_rvv_element_const(immediate), width_varname);
}

typedef struct {
	RzILOpBitVector *value;
	RzILOpEffect *set_vxsat;
} RvvSaturatingResult;

typedef RzILOpBool *(*RvvSaturationCondition)(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname);
typedef RzILOpBitVector *(*RvvSaturatingValue)(RzILOpBitVector *source1,
	RzILOpBitVector *source2, const char *width_varname, ut32 xlen);

static RvvSaturatingResult rvv_binary_saturating(RzAnalysis *analysis,
	RvvSaturationCondition saturation_condition, RvvSaturatingValue saturating_value,
	RzILOpBitVector *source1, RzILOpBitVector *source2, const char *width_varname) {
	RzILOpBool *saturated = saturation_condition(DUP(source1), DUP(source2), width_varname);
	RvvSaturatingResult result = {
		.value = saturating_value(source1, source2, width_varname, analysis->bits),
		.set_vxsat = BRANCH(saturated,
			SETG("vcsr", LOGOR(VARG("vcsr"), UN(analysis->bits, 1))), NOP()),
	};
	return result;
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
		rz_riscv_rvv_deposit_element(RVV_DST_PHYREG, result, VARL(RVV_EEW_BIT_OFFSET), RVV_EEW));
	if (effect) {
		update = SEQ2(update, effect);
	}
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, &layout,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, update),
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
	RvvSaturationCondition saturation_condition, RvvSaturatingValue saturating_value) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis,
		saturation_condition, saturating_value,
		rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG),
		RVV_EEW);
	return rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn,
		result.value, result.set_vxsat);
}

static RzILOpEffect *rvv_lift_vx_saturating(RzAnalysis *analysis, cs_insn *insn,
	RvvSaturationCondition saturation_condition, RvvSaturatingValue saturating_value) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis,
		saturation_condition, saturating_value,
		rvv_binary_operand(RVV_SRC1_PHYREG),
		rvv_x_element_operand(analysis, insn, 2, RVV_EEW),
		RVV_EEW);
	return rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1,
		result.value, result.set_vxsat);
}

static RzILOpEffect *rvv_lift_vi_saturating(RzAnalysis *analysis, cs_insn *insn,
	RvvSaturationCondition saturation_condition, RvvSaturatingValue saturating_value) {
	RvvSaturatingResult result = rvv_binary_saturating(analysis,
		saturation_condition, saturating_value,
		rvv_binary_operand(RVV_SRC1_PHYREG),
		rvv_simm5_element_operand(insn, 2, RVV_EEW),
		RVV_EEW);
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

static const char *rvv_mixed_width_operand_width_varname(RvvMixedWidthBinaryLayout width_layout, RvvOperandRole operand) {
	return rvv_mixed_width_operand_is_large(width_layout, operand) ? RVV_LARGE_EEW : RVV_SMALL_EEW;
}

static RzILOpBitVector *rvv_mixed_width_operand_offset(RvvMixedWidthBinaryLayout width_layout, RvvOperandRole operand) {
	return VARL(rvv_mixed_width_operand_is_large(width_layout, operand) ? RVV_LARGE_EEW_BIT_OFFSET : RVV_SMALL_EEW_BIT_OFFSET);
}

static RzILOpBitVector *rvv_mixed_width_binary_operand(RvvMixedWidthBinaryLayout width_layout,
	RvvOperandRole operand, const char *source) {
	return rz_riscv_rvv_extract_element(source,
		rvv_mixed_width_operand_offset(width_layout, operand),
		rvv_mixed_width_operand_width_varname(width_layout, operand));
}

static RzILOpBitVector *rvv_mixed_width_add_sub(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2, bool subtract, bool sign_extend) {
	return rz_riscv_rvv_widening_add_sub(
		source1, rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_SRC1),
		source2, rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_SRC2),
		subtract, sign_extend);
}

static RzILOpBitVector *rvv_mixed_width_multiply(RvvMixedWidthBinaryLayout width_layout,
	RzILOpBitVector *source1, RzILOpBitVector *source2,
	bool source1_signed, bool source2_signed) {
	return rz_riscv_rvv_widening_multiply(
		source1, rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_SRC1), source1_signed,
		source2, rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_SRC2), source2_signed);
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
	const char *source1_width_varname = rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_SRC1);
	return arithmetic
		? rz_riscv_rvv_binary_sra(source1, source2, source1_width_varname)
		: rz_riscv_rvv_binary_srl(source1, source2, source1_width_varname);
}

static RzILOpEffect *rvv_lift_elementwise_mixed_eews(RzAnalysis *analysis,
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
			rvv_mixed_width_operand_width_varname(width_layout, RVV_OPERAND_DST)));

	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, &layout,
			RVV_LANEWISE_EFFECT_ONE_ELEMENT, update),
		NOP());
}

static RzILOpEffect *rvv_lift_vv_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_mixed_eews(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[1].reg),
		rvv_vreg_index(ri->operands[2].reg),
		rvv_has_mask_operand(ri, 3), width_layout, value);
}

static RzILOpEffect *rvv_lift_vx_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	unsigned vector_operand, RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_mixed_eews(analysis,
		rvv_vreg_index(ri->operands[0].reg),
		rvv_vreg_index(ri->operands[vector_operand].reg), -1,
		rvv_has_mask_operand(ri, 3), width_layout, value);
}

static RzILOpEffect *rvv_lift_vi_mixed_width_binary(RzAnalysis *analysis, cs_insn *insn,
	RvvMixedWidthBinaryLayout width_layout, RzILOpBitVector *value) {
	cs_riscv *ri = &insn->detail->riscv;
	return rvv_lift_elementwise_mixed_eews(analysis,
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
	return BRANCH(legal,
		foreach_vec_element_lanewise(analysis, &layout,
			RVV_LANEWISE_EFFECT_FULL_PHYREG, effect),
		NOP());
}

#define RVV_BINARY_VALUE(operation_name, source1, source2) \
	rz_riscv_rvv_binary_##operation_name(source1, source2, RVV_EEW)

#define DEFINE_RVV_VV_BINARY_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG)), NULL))

#define DEFINE_RVV_VX_BINARY_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, RVV_EEW)), NULL))

#define DEFINE_RVV_VI_BINARY_LIFTER(lifter_name, operation_name, immediate_builder) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(operation_name, rvv_binary_operand(RVV_SRC1_PHYREG), immediate_builder(insn, 2, RVV_EEW)), NULL))

#define DEFINE_RVV_VV_SATURATING_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_saturating(analysis, insn, rz_riscv_rvv_saturation_condition_##operation_name, rz_riscv_rvv_saturating_value_##operation_name))

#define DEFINE_RVV_VX_SATURATING_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_saturating(analysis, insn, rz_riscv_rvv_saturation_condition_##operation_name, rz_riscv_rvv_saturating_value_##operation_name))

#define DEFINE_RVV_VI_SATURATING_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_saturating(analysis, insn, rz_riscv_rvv_saturation_condition_##operation_name, rz_riscv_rvv_saturating_value_##operation_name))

#define DEFINE_RVV_VV_MAC_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rz_riscv_rvv_mac_##operation_name(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG), rvv_binary_operand(RVV_DST_PHYREG)), NULL))

#define DEFINE_RVV_VX_MAC_LIFTER(lifter_name, operation_name) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 2, rz_riscv_rvv_mac_##operation_name(rvv_x_element_operand(analysis, insn, 1, RVV_EEW), rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_DST_PHYREG)), NULL))

#define DEFINE_RVV_VV_AVERAGE_LIFTER(lifter_name, subtract, sign) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rz_riscv_rvv_average(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG), RVV_EEW, subtract, sign, analysis->bits), NULL))

#define DEFINE_RVV_VX_AVERAGE_LIFTER(lifter_name, subtract, sign) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, rz_riscv_rvv_average(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, RVV_EEW), RVV_EEW, subtract, sign, analysis->bits), NULL))

#define DEFINE_RVV_VV_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vv_elementwise_eew_equals_sew(analysis, insn, rz_riscv_rvv_scaling_shift(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_binary_operand(RVV_SRC2_PHYREG), RVV_EEW, arithmetic, analysis->bits), NULL))

#define DEFINE_RVV_VX_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, rz_riscv_rvv_scaling_shift(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_x_element_operand(analysis, insn, 2, RVV_EEW), RVV_EEW, arithmetic, analysis->bits), NULL))

#define DEFINE_RVV_VI_SCALING_SHIFT_LIFTER(lifter_name, arithmetic) \
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, rz_riscv_rvv_scaling_shift(rvv_binary_operand(RVV_SRC1_PHYREG), rvv_uimm5_element_operand(insn, 2, RVV_EEW), RVV_EEW, arithmetic, analysis->bits), NULL))

#define RVV_MIXED_VECTOR(width_layout, operand, source) \
	rvv_mixed_width_binary_operand(width_layout, operand, source)
#define RVV_MIXED_SCALAR(width_layout, operand, scalar_pos) \
	rvv_x_element_operand(analysis, insn, scalar_pos, rvv_mixed_width_operand_width_varname(width_layout, operand))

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
	DEFINE_RVV_LIFTER(lifter_name, rvv_lift_vi_mixed_width_binary(analysis, insn, RVV_BINARY_NARROW, rvv_mixed_width_shift_right(RVV_BINARY_NARROW, RVV_MIXED_VECTOR(RVV_BINARY_NARROW, RVV_OPERAND_SRC1, RVV_SRC1_PHYREG), rvv_uimm5_element_operand(insn, 2, rvv_mixed_width_operand_width_varname(RVV_BINARY_NARROW, RVV_OPERAND_SRC2)), arithmetic)))

DEFINE_RVV_VV_BINARY_LIFTER(vadd_vv, add)
DEFINE_RVV_VX_BINARY_LIFTER(vadd_vx, add)
DEFINE_RVV_VI_BINARY_LIFTER(vadd_vi, add, rvv_simm5_element_operand)
DEFINE_RVV_VV_BINARY_LIFTER(vsub_vv, sub)
DEFINE_RVV_VX_BINARY_LIFTER(vsub_vx, sub)
DEFINE_RVV_LIFTER(vrsub_vx, rvv_lift_vx_elementwise_eew_equals_sew(analysis, insn, 1, RVV_BINARY_VALUE(sub, rvv_x_element_operand(analysis, insn, 2, RVV_EEW), rvv_binary_operand(RVV_SRC1_PHYREG)), NULL))
DEFINE_RVV_LIFTER(vrsub_vi, rvv_lift_vi_elementwise_eew_equals_sew(analysis, insn, RVV_BINARY_VALUE(sub, rvv_simm5_element_operand(insn, 2, RVV_EEW), rvv_binary_operand(RVV_SRC1_PHYREG)), NULL))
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
DEFINE_RVV_VV_MAC_LIFTER(vmacc_vv, vmacc)
DEFINE_RVV_VX_MAC_LIFTER(vmacc_vx, vmacc)
DEFINE_RVV_VV_MAC_LIFTER(vnmsac_vv, vnmsac)
DEFINE_RVV_VX_MAC_LIFTER(vnmsac_vx, vnmsac)
DEFINE_RVV_VV_MAC_LIFTER(vmadd_vv, vmadd)
DEFINE_RVV_VX_MAC_LIFTER(vmadd_vx, vmadd)
DEFINE_RVV_VV_MAC_LIFTER(vnmsub_vv, vnmsub)
DEFINE_RVV_VX_MAC_LIFTER(vnmsub_vx, vnmsub)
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
DEFINE_RVV_VV_SATURATING_LIFTER(vsaddu_vv, addu)
DEFINE_RVV_VX_SATURATING_LIFTER(vsaddu_vx, addu)
DEFINE_RVV_VI_SATURATING_LIFTER(vsaddu_vi, addu)
DEFINE_RVV_VV_SATURATING_LIFTER(vsadd_vv, add)
DEFINE_RVV_VX_SATURATING_LIFTER(vsadd_vx, add)
DEFINE_RVV_VI_SATURATING_LIFTER(vsadd_vi, add)
DEFINE_RVV_VV_SATURATING_LIFTER(vssubu_vv, subu)
DEFINE_RVV_VX_SATURATING_LIFTER(vssubu_vx, subu)
DEFINE_RVV_VV_SATURATING_LIFTER(vssub_vv, sub)
DEFINE_RVV_VX_SATURATING_LIFTER(vssub_vx, sub)
DEFINE_RVV_VV_SATURATING_LIFTER(vsmul_vv, mul)
DEFINE_RVV_VX_SATURATING_LIFTER(vsmul_vx, mul)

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
DEFINE_RVV_LIFTER(vmv_v_x, rvv_lift_elementwise_splat(analysis, insn, rvv_x_element_operand(analysis, insn, 1, RVV_EEW)))
DEFINE_RVV_LIFTER(vmv_v_i, rvv_lift_elementwise_splat(analysis, insn, rvv_simm5_element_operand(insn, 1, RVV_EEW)))
