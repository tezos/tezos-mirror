/*
 * Copyright (c) 2012-2020 MIRACL UK Ltd.
 *
 * This file is part of MIRACL Core
 * (see https://github.com/miracl/core).
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

/**
 * @file config_field.h
 * @author Mike Scott
 * @brief Config Curve  Header File
 *
 */

#ifndef CONFIG_FIELD_BLS48581_H
#define CONFIG_FIELD_BLS48581_H

#include"core.h"
#include "config_big_584_60.h"

// FP stuff

#define MBITS_BLS48581 581	/**< Modulus bits */
#define PM1D2_BLS48581 1     /**< Largest m such that 2^m|(p-1) */
#define MODTYPE_BLS48581 NOT_SPECIAL  /**< Modulus type */
#define MAXXES_BLS48581 19     /**< Maximum excess for lazy reduction */
#define QNRI_BLS48581 0       /**< Small Quadratic Non-Residue */
#define RIADZ_BLS48581 2      /**< Z for hash to Curve */
#define RIADZG2A_BLS48581 2     /**< real part of Z in G2 for Hash to Curve */
#define RIADZG2B_BLS48581 0     /**< imaginary part of Z in G2 for Hash to Curve */
#define TOWER_BLS48581 POSITOWER          /**< Postive or Negative towering */

#endif
