#ifndef RS_RP_H
#define RS_RP_H

#include <stdint.h>

#ifdef __cplusplus
extern "C"
{
#endif

struct rs_t;

void *rp_crea(struct rs_t *rs, int modello);
void rp_libera(void *h);
int rp_carica_elf(void *h, const char *file);
void rp_reset(void *h);
int rp_esegui(void *h, int64_t ns, int msMax);
int64_t rp_ora(void *h);
void rp_ingresso(void *h, int p, int livello);
int rp_info(void *h, int k);
int rp_memoria(void *h, int tipo, int ind);
uint32_t rp_registro(void *h, int core, int r);
int rp_uart_baud(void *h, int n);
int rp_uart_leggi(void *h, int n, uint8_t *buf, int max);
void rp_uart_scrivi(void *h, int n, const uint8_t *buf, int len);
const char *rp_errore(void *h);
int rp_flash(void *h, uint8_t *buf, int max, int scrivi);
void rp_cattura_fine(void *h, int64_t t);

void rs_rp_pin(struct rs_t *rs, int p, int64_t t, int oe, int livello, int pull, int perif);
void rs_rp_onda(struct rs_t *rs, int p, int64_t t, int livello);
void rs_rp_nota(struct rs_t *rs, int p, int64_t t0, int64_t t1, const char *testo);
int rs_rp_i2c_start(struct rs_t *rs, int bus, int ind7, int lettura);
int rs_rp_i2c_scrivi(struct rs_t *rs, int bus, uint8_t v);
int rs_rp_i2c_leggi(struct rs_t *rs, int bus, int ack);
void rs_rp_i2c_stop(struct rs_t *rs, int bus);
int rs_rp_spi(struct rs_t *rs, int bus, uint8_t v);
int rs_rp_adc(struct rs_t *rs, int canale);
void rs_rp_bb(struct rs_t *rs, int p, int64_t t, int livello);
int64_t rs_timer_prossimo(struct rs_t *rs);
void rs_timer_scadenze(struct rs_t *rs, int64_t t);

#ifdef __cplusplus
}
#endif

#endif
