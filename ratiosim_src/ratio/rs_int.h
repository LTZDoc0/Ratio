#ifndef RS_INT_H
#define RS_INT_H

#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include "sim_avr.h"
#include "sim_irq.h"
#include "sim_cycle_timers.h"
#include "avr_ioport.h"
#include "avr_uart.h"
#include "avr_spi.h"
#include "avr_twi.h"
#include "avr_adc.h"
#include "avr_eeprom.h"

#ifdef _WIN32
#define RS_API __declspec(dllexport)
#else
#define RS_API __attribute__((visibility("default")))
#endif

#define RS_NPORTE 12
#define RS_NPIN 96
#define RS_NADC 16
#define RS_MAXPARTI 64
#define RS_EV_MAX 2000000
#define RS_NOTE_MAX 200000

typedef struct rs_t rs_t;
typedef avr_cycle_count_t (*rs_timer_cb)(avr_t *avr, avr_cycle_count_t when, void *param);
typedef struct rs_parte_t rs_parte_t;

typedef struct rs_pin_t
{
    int esiste;
    avr_irq_t *irq;
    int livello;
    int micro;
    int n_basso;
    int n_alto;
    int pilota;
    int pullup_est;
    int perif;
    int adc;
    uint64_t *ev;
    int nev;
    int cap;
    int nasc;
    rs_parte_t *asc[8];
    int asc_slot[8];
    int rp_oe;
    int rp_liv;
    int rp_pull;
    int bb;
} rs_pin_t;

typedef struct rs_nota_t
{
    int64_t t0;
    int64_t t1;
    int pin;
    char testo[20];
} rs_nota_t;

typedef struct rs_pctx_t
{
    rs_t *rs;
    int n;
} rs_pctx_t;

typedef struct rs_uart_t
{
    rs_t *rs;
    int n;
    avr_uart_t *u;
    avr_irq_t *irq;
    int tx;
    int rx;
    int64_t tx_libero;
    int64_t rx_libero;
    uint8_t *in;
    int nin;
    int capin;
    int in_testa;
    uint8_t out[65536];
    int nout;
    int attiva_tx;
    int attiva_rx;
    int timer_rx;
} rs_uart_t;

struct rs_parte_t
{
    rs_t *rs;
    int tipo;
    int id;
    int npin;
    int pin[16];
    int guida[16];
    uint32_t opz;
    uint32_t val;
    void *st;
    void (*pin_cambia)(rs_parte_t *p, int slot, int livello, int micro);
    int (*i2c_cerca)(rs_parte_t *p, int ind7);
    int (*i2c_start)(rs_parte_t *p, int ind7, int lettura);
    int (*i2c_scrivi)(rs_parte_t *p, uint8_t v);
    uint8_t (*i2c_leggi)(rs_parte_t *p, int ack);
    void (*i2c_stop)(rs_parte_t *p);
    int (*spi_byte)(rs_parte_t *p, uint8_t v);
    int (*dati)(rs_parte_t *p, uint8_t *buf, int max);
    void (*imposta)(rs_parte_t *p, int k, int v);
    int (*analogico)(rs_parte_t *p, int pin, int *mv);
    int (*pixel)(rs_parte_t *p, uint32_t *dst, int max);
    void (*carica)(rs_parte_t *p, const uint8_t *buf, int n);
    void (*azzera)(rs_parte_t *p);
    void (*libera)(rs_parte_t *p);
};

struct rs_t
{
    avr_t *avr;
    void *rp;
    int rp_modello;
    int64_t rp_t;
    int rp_t_valido;
    rs_parte_t *i2c_parte[2];
    int ntimer;
    int64_t timer_t[64];
    rs_timer_cb timer_cb[64];
    void *timer_par[64];
    uint32_t freq;
    int vcc;
    int porte;
    avr_ioport_t *ioport[RS_NPORTE];
    rs_pctx_t pctx[RS_NPORTE];
    int in_periferiche;
    uint8_t c_port[RS_NPORTE];
    uint8_t c_ddr[RS_NPORTE];
    rs_pin_t pin[RS_NPIN];
    rs_nota_t *note;
    int nnote;
    int capnote;
    int osservato;
    int64_t ferma_a;
    rs_uart_t uart[4];
    int uart_sel;
    avr_spi_t *spi;
    avr_irq_t *spi_irq;
    int p_mosi;
    int p_miso;
    int p_sck;
    int spi_attiva;
    avr_twi_t *twi;
    avr_irq_t *twi_irq;
    int p_sda;
    int p_scl;
    int twi_attiva;
    int64_t twi_t;
    int twi_occupato;
    rs_parte_t *twi_parte;
    int twi_lettura;
    int twi_ind;
    avr_irq_t *adc_irq;
    int adc_mv[RS_NADC];
    int adc_pin[RS_NADC];
    rs_parte_t *parti[RS_MAXPARTI];
    int nparti;
    int prossimo_id;
};

int64_t rs_ora(rs_t *rs);
void rs_ev(rs_t *rs, int p, int64_t t, int lv);
void rs_annota(rs_t *rs, int p, int64_t t0, int64_t t1, const char *testo);
void rs_guida(rs_parte_t *pt, int slot, int v);
int rs_livello(rs_t *rs, int p);
int rs_livello_slot(rs_parte_t *pt, int slot);
void rs_ascolta(rs_parte_t *pt, int slot);
void rs_pullup(rs_t *rs, int p, int on);
int64_t rs_us(rs_t *rs, double us);
void rs_timer_registra(rs_t *rs, int64_t ritardo, rs_timer_cb cb, void *param);
void rs_timer_annulla(rs_t *rs, rs_timer_cb cb, void *param);
int64_t rs_timer_prossimo(rs_t *rs);
void rs_timer_scadenze(rs_t *rs, int64_t t);

rs_parte_t *rs_parte_nuova(rs_t *rs, int tipo, const int *pins, int npin, uint32_t opz, uint32_t val);
void rs_parti_crea_tipo(rs_parte_t *pt);

#include "rs_rp.h"

#endif
