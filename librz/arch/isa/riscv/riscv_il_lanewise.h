// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#ifndef RISCV_IL_LANEWISE_H
#define RISCV_IL_LANEWISE_H

#include "riscv_il_v_base.h"

typedef enum {
	// all operands in the instruction is SEW
	ALL_OPERANDS_EQUAL_EEW,
	// some operands are EEW-sized and others are more (typically 2x and occasionally 4x or 8x)
	OPERANDS_EEW_SMALL_AND_LARGE,
} RvvOperandsEEWRelativeSize;

typedef enum {
	RVV_OPERAND_NONE,
	RVV_OPERAND_DST,
	RVV_OPERAND_SRC1,
	RVV_OPERAND_SRC2,
} RvvOperandRole;

typedef struct {
	RvvOperandsEEWRelativeSize relative_size;
	union {
		struct {
			RvvOperandRole small_eew_operands[2];
			RvvOperandRole large_eew_operands[2];
			RzILOpBitVector *small_eew;
			RzILOpBitVector *large_eew;
		} small_and_large;
	};
} RvvOperandsEEWInfo;

typedef enum {
	RVV_LANEWISE_EFFECT_ONE_ELEMENT,
	RVV_LANEWISE_EFFECT_FULL_PHYREG,
} RvvLanewiseEffectSize;

extern const char *const RVV_DST_PHYREG;
extern const char *const RVV_EEW;
extern const char *const RVV_EEW_BIT_OFFSET;
extern const char *const RVV_EEW_ELEMENTS_PER_PHYREG;
extern const char *const RVV_EEW_PHYREG_END_ELEM;
extern const char *const RVV_EFFECT_END_ELEM;
extern const char *const RVV_LARGE_EEW;
extern const char *const RVV_LARGE_EEW_BIT_OFFSET;
extern const char *const RVV_SMALL_EEW;
extern const char *const RVV_SMALL_EEW_BIT_OFFSET;
extern const char *const RVV_SRC1_PHYREG;
extern const char *const RVV_SRC2_PHYREG;

RzILOpEffect *foreach_vec_element_lanewise(RzAnalysis *analysis,
	int destination_base, int source1_base, int source2_base, RvvOperandsEEWInfo eew_info,
	RvvLanewiseEffectSize effect_size, bool masked, RzILOpEffect *lanewise_effect);

#endif // RISCV_IL_LANEWISE_H
