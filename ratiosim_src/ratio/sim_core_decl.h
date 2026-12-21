#ifndef __SIM_CORE_DECL_H__
#define __SIM_CORE_DECL_H__
#include "sim_core_config.h"
extern avr_kind_t mega48;
extern avr_kind_t mega88;
extern avr_kind_t mega168;
extern avr_kind_t mega328;
extern avr_kind_t mega8;
extern avr_kind_t mega16;
extern avr_kind_t mega32;
extern avr_kind_t mega164;
extern avr_kind_t mega324a;
extern avr_kind_t mega644;
extern avr_kind_t mega1284;
extern avr_kind_t mega128;
extern avr_kind_t mega1280;
extern avr_kind_t mega1281;
extern avr_kind_t mega2560;
extern avr_kind_t mega32u4;
extern avr_kind_t tiny13;
extern avr_kind_t tiny25;
extern avr_kind_t tiny45;
extern avr_kind_t tiny85;
extern avr_kind_t tiny24;
extern avr_kind_t tiny44;
extern avr_kind_t tiny84;
extern avr_kind_t tiny2313;
extern avr_kind_t tiny2313a;
extern avr_kind_t tiny4313;
extern avr_kind_t * avr_kind[];
#ifdef AVR_KIND_DECL
avr_kind_t * avr_kind[] = {
	&mega48,
	&mega88,
	&mega168,
	&mega328,
	&mega8,
	&mega16,
	&mega32,
	&mega164,
	&mega324a,
	&mega644,
	&mega1284,
	&mega128,
	&mega1280,
	&mega1281,
	&mega2560,
	&mega32u4,
	&tiny13,
	&tiny25,
	&tiny45,
	&tiny85,
	&tiny24,
	&tiny44,
	&tiny84,
	&tiny2313,
	&tiny2313a,
	&tiny4313,
	NULL
};
#endif
#endif
