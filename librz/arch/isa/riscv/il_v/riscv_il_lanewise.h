// SPDX-FileCopyrightText: 2026 Mostafa Mahmoud <ubermenchun@gmail.com>
// SPDX-License-Identifier: BSD-3-Clause

#ifndef RISCV_IL_LANEWISE_H
#define RISCV_IL_LANEWISE_H

#include "riscv_il_v_base.h"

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
	const RvvOperandLayout *layout, RvvLanewiseEffectSize effect_size,
	RzILOpEffect *lanewise_effect);

#endif // RISCV_IL_LANEWISE_H
