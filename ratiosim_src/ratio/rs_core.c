#include "rs_int.h"
#include "sim_elf.h"
#ifdef _WIN32
#include <windows.h>
#else
#include <time.h>
#endif

static uint64_t rs_ms(void)
{
#ifdef _WIN32
    return GetTickCount64();
#else
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000 + ts.tv_nsec / 1000000;
#endif
}

int elf_read_firmware(const char *file, elf_firmware_t *firmware)
{
    (void)file;
    (void)firmware;
    return -1;
}

void sim_default_mcu(elf_firmware_t *firmware, const char *filename)
{
    (void)firmware;
    (void)filename;
}

static void rs_logger_nulla(avr_t *avr, const int level, const char *format, va_list ap)
{
    (void)avr;
    (void)level;
    (void)format;
    (void)ap;
}

static void rs_sleep_nulla(avr_t *avr, avr_cycle_count_t howLong)
{
    (void)avr;
    (void)howLong;
}

static void rs_periferiche(rs_t *rs);
static void rs_svuota_eventi(rs_t *rs);

int64_t rs_ora(rs_t *rs)
{
    if (rs->rp)
    {
        if (rs->rp_t_valido)
        {
            return rs->rp_t;
        }
        return rp_ora(rs->rp);
    }
    return (int64_t)rs->avr->cycle;
}

int64_t rs_us(rs_t *rs, double us)
{
    return (int64_t)(us * rs->freq / 1000000.0 + 0.5);
}

static void rs_ev_aggiungi(rs_pin_t *pp, uint64_t v)
{
    if (pp->nev >= pp->cap)
    {
        if (pp->cap >= RS_EV_MAX)
        {
            int via = pp->nev / 4;
            memmove(pp->ev, pp->ev + via, (size_t)(pp->nev - via) * sizeof(uint64_t));
            pp->nev -= via;
        }
        else
        {
            int nc = pp->cap ? pp->cap * 2 : 1024;
            if (nc > RS_EV_MAX)
            {
                nc = RS_EV_MAX;
            }
            uint64_t *n = realloc(pp->ev, (size_t)nc * sizeof(uint64_t));
            if (!n)
            {
                return;
            }
            pp->ev = n;
            pp->cap = nc;
        }
    }
    pp->ev[pp->nev++] = v;
}

void rs_ev(rs_t *rs, int p, int64_t t, int lv)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return;
    }
    rs_pin_t *pp = &rs->pin[p];
    if (t < 0)
    {
        t = 0;
    }
    while (pp->nev > 0 && (int64_t)(pp->ev[pp->nev - 1] >> 2) > t)
    {
        pp->nev--;
    }
    int prec = pp->nev > 0 ? (int)(pp->ev[pp->nev - 1] & 3) : -1;
    if (prec == lv)
    {
        return;
    }
    if (pp->nev > 0 && (int64_t)(pp->ev[pp->nev - 1] >> 2) == t)
    {
        pp->nev--;
        int prec2 = pp->nev > 0 ? (int)(pp->ev[pp->nev - 1] & 3) : -1;
        if (prec2 == lv)
        {
            return;
        }
    }
    rs_ev_aggiungi(pp, ((uint64_t)t << 2) | (uint64_t)(lv & 3));
    if (p == rs->osservato && prec >= 0)
    {
        if (rs->ferma_a < 0 || t < rs->ferma_a)
        {
            rs->ferma_a = t;
        }
    }
}

void rs_annota(rs_t *rs, int p, int64_t t0, int64_t t1, const char *testo)
{
    if (p < 0)
    {
        return;
    }
    if (rs->nnote >= rs->capnote)
    {
        if (rs->capnote >= RS_NOTE_MAX)
        {
            int via = rs->nnote / 4;
            memmove(rs->note, rs->note + via, (size_t)(rs->nnote - via) * sizeof(rs_nota_t));
            rs->nnote -= via;
        }
        else
        {
            int nc = rs->capnote ? rs->capnote * 2 : 1024;
            rs_nota_t *n = realloc(rs->note, (size_t)nc * sizeof(rs_nota_t));
            if (!n)
            {
                return;
            }
            rs->note = n;
            rs->capnote = nc;
        }
    }
    int k = rs->nnote;
    while (k > 0 && rs->note[k - 1].t1 > t1)
    {
        k--;
    }
    if (k < rs->nnote)
    {
        memmove(rs->note + k + 1, rs->note + k, (size_t)(rs->nnote - k) * sizeof(rs_nota_t));
    }
    rs_nota_t *n = &rs->note[k];
    n->t0 = t0;
    n->t1 = t1;
    n->pin = p;
    snprintf(n->testo, sizeof(n->testo), "%s", testo);
    rs->nnote++;
}

static void rs_notifica(rs_t *rs, int p, int lv, int micro)
{
    rs_pin_t *pp = &rs->pin[p];
    for (int k = 0; k < pp->nasc; k++)
    {
        rs_parte_t *pt = pp->asc[k];
        if (pt->pin_cambia)
        {
            pt->pin_cambia(pt, pp->asc_slot[k], lv, micro);
        }
    }
}

void rs_timer_registra(rs_t *rs, int64_t ritardo, rs_timer_cb cb, void *param)
{
    if (!rs->rp)
    {
        avr_cycle_timer_register(rs->avr, (avr_cycle_count_t)ritardo, cb, param);
        return;
    }
    rs_timer_annulla(rs, cb, param);
    if (rs->ntimer >= 64)
    {
        return;
    }
    int k = rs->ntimer++;
    rs->timer_t[k] = rs_ora(rs) + (ritardo > 0 ? ritardo : 1);
    rs->timer_cb[k] = cb;
    rs->timer_par[k] = param;
}

void rs_timer_annulla(rs_t *rs, rs_timer_cb cb, void *param)
{
    if (!rs->rp)
    {
        avr_cycle_timer_cancel(rs->avr, cb, param);
        return;
    }
    for (int k = 0; k < rs->ntimer; k++)
    {
        if (rs->timer_cb[k] == cb && rs->timer_par[k] == param)
        {
            rs->ntimer--;
            rs->timer_t[k] = rs->timer_t[rs->ntimer];
            rs->timer_cb[k] = rs->timer_cb[rs->ntimer];
            rs->timer_par[k] = rs->timer_par[rs->ntimer];
            k--;
        }
    }
}

int64_t rs_timer_prossimo(rs_t *rs)
{
    int64_t m = INT64_MAX;
    for (int k = 0; k < rs->ntimer; k++)
    {
        if (rs->timer_t[k] < m)
        {
            m = rs->timer_t[k];
        }
    }
    return m;
}

void rs_timer_scadenze(rs_t *rs, int64_t t)
{
    for (int giri = 0; giri < 256; giri++)
    {
        int scelto = -1;
        for (int k = 0; k < rs->ntimer; k++)
        {
            if (rs->timer_t[k] <= t && (scelto < 0 || rs->timer_t[k] < rs->timer_t[scelto]))
            {
                scelto = k;
            }
        }
        if (scelto < 0)
        {
            return;
        }
        int64_t quando = rs->timer_t[scelto];
        rs_timer_cb cb = rs->timer_cb[scelto];
        void *par = rs->timer_par[scelto];
        rs->ntimer--;
        rs->timer_t[scelto] = rs->timer_t[rs->ntimer];
        rs->timer_cb[scelto] = rs->timer_cb[rs->ntimer];
        rs->timer_par[scelto] = rs->timer_par[rs->ntimer];
        rs->rp_t = quando;
        rs->rp_t_valido = 1;
        avr_cycle_count_t r = cb(NULL, (avr_cycle_count_t)quando, par);
        rs->rp_t_valido = 0;
        if (r && rs->ntimer < 64)
        {
            int k = rs->ntimer++;
            rs->timer_t[k] = (int64_t)r > quando ? (int64_t)r : quando + 1;
            rs->timer_cb[k] = cb;
            rs->timer_par[k] = par;
        }
    }
}

static int rs_risolvi_rp(rs_t *rs, int p, int *micro, int *esterno)
{
    rs_pin_t *pp = &rs->pin[p];
    *esterno = 2;
    if (pp->n_basso > 0 || pp->pilota == 0)
    {
        *esterno = 0;
    }
    else if (pp->n_alto > 0 || pp->pilota == 1)
    {
        *esterno = 1;
    }
    else if (pp->pullup_est)
    {
        *esterno = 1;
    }
    if (pp->rp_oe)
    {
        *micro = pp->rp_liv;
        return pp->rp_liv;
    }
    *micro = -1;
    if (pp->bb == 0)
    {
        return 0;
    }
    if (*esterno != 2)
    {
        return *esterno;
    }
    if (pp->rp_pull == 1)
    {
        return 1;
    }
    if (pp->rp_pull == 2)
    {
        return 0;
    }
    return 2;
}

static int rs_risolvi(rs_t *rs, int p, int *micro)
{
    int n = p >> 3;
    int b = p & 7;
    rs_pin_t *pp = &rs->pin[p];
    int ddr = (rs->c_ddr[n] >> b) & 1;
    int port = (rs->c_port[n] >> b) & 1;
    if (ddr)
    {
        *micro = port;
        return port;
    }
    *micro = -1;
    if (pp->n_basso > 0 || pp->pilota == 0)
    {
        return 0;
    }
    if (pp->n_alto > 0 || pp->pilota == 1)
    {
        return 1;
    }
    if (port || pp->pullup_est)
    {
        return 1;
    }
    return 2;
}

static void rs_aggiorna_pin(rs_t *rs, int p, int alza)
{
    rs_pin_t *pp = &rs->pin[p];
    if (!pp->esiste)
    {
        return;
    }
    int n = p >> 3;
    int b = p & 7;
    int micro;
    if (rs->rp)
    {
        int esterno;
        int lvr = rs_risolvi_rp(rs, p, &micro, &esterno);
        rp_ingresso(rs->rp, p, esterno);
        if (lvr != pp->livello || micro != pp->micro)
        {
            int cambiato = lvr != pp->livello;
            pp->livello = lvr;
            pp->micro = micro;
            if (cambiato && !pp->perif)
            {
                rs_ev(rs, p, rs->rp_t_valido ? rs->rp_t : rs_ora(rs), lvr);
            }
            rs_notifica(rs, p, lvr, micro);
        }
        return;
    }
    int lv = rs_risolvi(rs, p, &micro);
    avr_ioport_t *io = rs->ioport[n];
    if (micro < 0 && io)
    {
        io->external.pull_mask |= (uint8_t)(1 << b);
        if (lv == 1)
        {
            io->external.pull_value |= (uint8_t)(1 << b);
        }
        else
        {
            io->external.pull_value &= (uint8_t)~(1 << b);
        }
        if (alza && pp->irq)
        {
            avr_raise_irq(pp->irq, lv == 1 ? 1 : 0);
        }
    }
    if (lv != pp->livello || micro != pp->micro)
    {
        int cambiato = lv != pp->livello;
        pp->livello = lv;
        pp->micro = micro;
        if (cambiato && !pp->perif)
        {
            rs_ev(rs, p, rs_ora(rs), lv);
        }
        rs_notifica(rs, p, lv, micro);
    }
}

static void rs_aggiorna_porta(rs_t *rs, int n)
{
    for (int b = 0; b < 8; b++)
    {
        rs_aggiorna_pin(rs, n * 8 + b, 0);
    }
}

static void rs_cb_port(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_pctx_t *c = (rs_pctx_t *)param;
    c->rs->c_port[c->n] = (uint8_t)value;
    rs_aggiorna_porta(c->rs, c->n);
}

static void rs_cb_ddr(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_pctx_t *c = (rs_pctx_t *)param;
    c->rs->c_ddr[c->n] = (uint8_t)value;
    rs_aggiorna_porta(c->rs, c->n);
}

void rs_guida(rs_parte_t *pt, int slot, int v)
{
    if (slot < 0 || slot >= 16)
    {
        return;
    }
    int p = pt->pin[slot];
    int vecchio = pt->guida[slot];
    if (vecchio == v)
    {
        return;
    }
    pt->guida[slot] = v;
    if (p < 0 || p >= RS_NPIN)
    {
        return;
    }
    rs_pin_t *pp = &pt->rs->pin[p];
    if (vecchio == 0)
    {
        pp->n_basso--;
    }
    else if (vecchio == 1)
    {
        pp->n_alto--;
    }
    if (v == 0)
    {
        pp->n_basso++;
    }
    else if (v == 1)
    {
        pp->n_alto++;
    }
    rs_aggiorna_pin(pt->rs, p, 1);
}

int rs_livello(rs_t *rs, int p)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 2;
    }
    return rs->pin[p].livello;
}

int rs_livello_slot(rs_parte_t *pt, int slot)
{
    if (slot < 0 || slot >= pt->npin)
    {
        return 2;
    }
    return rs_livello(pt->rs, pt->pin[slot]);
}

void rs_ascolta(rs_parte_t *pt, int slot)
{
    int p = pt->pin[slot];
    if (p < 0 || p >= RS_NPIN || !pt->rs->pin[p].esiste)
    {
        return;
    }
    rs_pin_t *pp = &pt->rs->pin[p];
    if (pp->nasc >= 8)
    {
        return;
    }
    pp->asc[pp->nasc] = pt;
    pp->asc_slot[pp->nasc] = slot;
    pp->nasc++;
}

void rs_pullup(rs_t *rs, int p, int on)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return;
    }
    rs->pin[p].pullup_est += on ? 1 : -1;
    if (rs->pin[p].pullup_est < 0)
    {
        rs->pin[p].pullup_est = 0;
    }
    rs_aggiorna_pin(rs, p, 1);
}

static int rs_bit_uart(rs_uart_t *u, int *bits, int *stop)
{
    avr_t *avr = u->rs->avr;
    uint32_t val = avr_regbit_get(avr, u->u->ubrrl) | (avr_regbit_get(avr, u->u->ubrrh) << 8);
    static const int db[] = { 5, 6, 7, 8, 8, 8, 8, 9 };
    *bits = db[avr_regbit_get(avr, u->u->ucsz) | (avr_regbit_get(avr, u->u->ucsz2) << 2)];
    *stop = 1 + avr_regbit_get(avr, u->u->usbs);
    int c = (int)(val + 1) * 8;
    if (!avr_regbit_get(avr, u->u->u2x))
    {
        c *= 2;
    }
    return c;
}

static void rs_testo_byte(char *s, int n, uint8_t v)
{
    if (v >= 32 && v < 127)
    {
        snprintf(s, n, "0x%02X '%c'", v, v);
    }
    else
    {
        snprintf(s, n, "0x%02X", v);
    }
}

static int64_t rs_sint_uart(rs_t *rs, int p, int64_t t, int bitc, uint8_t v, int bits, int stop)
{
    int64_t t0 = t;
    rs_ev(rs, p, t, 0);
    t += bitc;
    for (int k = 0; k < bits && k < 8; k++)
    {
        rs_ev(rs, p, t, (v >> k) & 1);
        t += bitc;
    }
    if (bits > 8)
    {
        rs_ev(rs, p, t, 0);
        t += bitc;
    }
    rs_ev(rs, p, t, 1);
    t += (int64_t)bitc * stop;
    char s[20];
    rs_testo_byte(s, sizeof(s), v);
    rs_annota(rs, p, t0, t, s);
    return t;
}

static void rs_cb_uart_out(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_uart_t *u = (rs_uart_t *)param;
    rs_t *rs = u->rs;
    rs_periferiche(rs);
    if (u->nout < (int)sizeof(u->out))
    {
        u->out[u->nout++] = (uint8_t)value;
    }
    else
    {
        memmove(u->out, u->out + 1024, sizeof(u->out) - 1024);
        u->nout -= 1024;
        u->out[u->nout++] = (uint8_t)value;
    }
    int bits;
    int stop;
    int bitc = rs_bit_uart(u, &bits, &stop);
    int64_t t = rs_ora(rs);
    if (u->tx_libero > t)
    {
        t = u->tx_libero;
    }
    if (u->tx >= 0 && rs->pin[u->tx].perif)
    {
        u->tx_libero = rs_sint_uart(rs, u->tx, t, bitc, (uint8_t)value, bits, stop);
    }
    else
    {
        u->tx_libero = t + (int64_t)bitc * (bits + 1 + stop);
    }
}

static avr_cycle_count_t rs_cb_uart_rx(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    rs_uart_t *u = (rs_uart_t *)param;
    rs_t *rs = u->rs;
    if (u->in_testa >= u->nin)
    {
        u->nin = 0;
        u->in_testa = 0;
        u->timer_rx = 0;
        return 0;
    }
    uint8_t v = u->in[u->in_testa++];
    int bits;
    int stop;
    int bitc = rs_bit_uart(u, &bits, &stop);
    avr_raise_irq(u->irq + UART_IRQ_INPUT, v);
    int64_t fine = (int64_t)when + (int64_t)bitc * (bits + 1 + stop);
    if (u->rx >= 0 && rs->pin[u->rx].perif)
    {
        fine = rs_sint_uart(rs, u->rx, (int64_t)when, bitc, v, bits, stop);
    }
    if (u->in_testa >= u->nin)
    {
        u->nin = 0;
        u->in_testa = 0;
        u->timer_rx = 0;
        return 0;
    }
    return (avr_cycle_count_t)(fine + bitc);
}

static void rs_sint_spi(rs_t *rs, uint8_t mosi, uint8_t miso, int rispondi)
{
    avr_t *avr = rs->avr;
    uint8_t spcr = avr->data[rs->spi->r_spcr];
    static const int divs[4] = { 4, 16, 64, 128 };
    int div = divs[spcr & 3];
    if (avr_regbit_get(avr, rs->spi->spr[2]))
    {
        div >>= 1;
    }
    int cpol = (spcr >> 3) & 1;
    int cpha = (spcr >> 2) & 1;
    int lsb = (spcr >> 5) & 1;
    int64_t fine = rs_ora(rs);
    int64_t t = fine - (int64_t)div * 8;
    int pins[3] = { rs->p_sck, rs->p_mosi, rs->p_miso };
    for (int k = 0; k < 3; k++)
    {
        int p = pins[k];
        if (p >= 0 && rs->pin[p].esiste && rs->pin[p].nev > 0)
        {
            int64_t ul = (int64_t)(rs->pin[p].ev[rs->pin[p].nev - 1] >> 2);
            if (ul >= t)
            {
                t = ul + 1;
            }
        }
    }
    int64_t t0 = t;
    for (int k = 0; k < 8; k++)
    {
        int b = lsb ? k : 7 - k;
        int bo = (mosi >> b) & 1;
        int bi = (miso >> b) & 1;
        int64_t ta = t;
        int64_t tm = t + div / 2;
        if (cpha == 0)
        {
            if (rs->p_mosi >= 0)
            {
                rs_ev(rs, rs->p_mosi, ta, bo);
            }
            if (rs->p_miso >= 0 && rispondi)
            {
                rs_ev(rs, rs->p_miso, ta, bi);
            }
            if (rs->p_sck >= 0)
            {
                rs_ev(rs, rs->p_sck, tm, !cpol);
                rs_ev(rs, rs->p_sck, t + div, cpol);
            }
        }
        else
        {
            if (rs->p_sck >= 0)
            {
                rs_ev(rs, rs->p_sck, ta, !cpol);
                rs_ev(rs, rs->p_sck, tm, cpol);
            }
            if (rs->p_mosi >= 0)
            {
                rs_ev(rs, rs->p_mosi, ta, bo);
            }
            if (rs->p_miso >= 0 && rispondi)
            {
                rs_ev(rs, rs->p_miso, ta, bi);
            }
        }
        t += div;
    }
    char s[20];
    snprintf(s, sizeof(s), "0x%02X", mosi);
    rs_annota(rs, rs->p_mosi, t0, t, s);
    if (rispondi)
    {
        snprintf(s, sizeof(s), "0x%02X", miso);
        rs_annota(rs, rs->p_miso, t0, t, s);
    }
}

static void rs_cb_spi_out(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_t *rs = (rs_t *)param;
    rs_periferiche(rs);
    int risposta = -1;
    for (int k = 0; k < rs->nparti; k++)
    {
        rs_parte_t *pt = rs->parti[k];
        if (pt->spi_byte)
        {
            int r = pt->spi_byte(pt, (uint8_t)value);
            if (r >= 0 && risposta < 0)
            {
                risposta = r;
            }
        }
    }
    uint8_t miso = risposta >= 0 ? (uint8_t)risposta : 0xFF;
    if (rs->spi_attiva)
    {
        rs_sint_spi(rs, (uint8_t)value, miso, 1);
    }
    avr_raise_irq(rs->spi_irq + SPI_IRQ_INPUT, miso);
}

static int64_t rs_twi_periodo(rs_t *rs)
{
    avr_t *avr = rs->avr;
    int twbr = avr->data[rs->twi->r_twbr];
    int ps = avr->data[rs->twi->r_twsr] & 3;
    int64_t m = 1;
    for (int k = 0; k < ps; k++)
    {
        m *= 4;
    }
    int64_t c = 16 + 2 * (int64_t)twbr * m;
    return c < 4 ? 4 : c;
}

static int64_t rs_twi_cursore(rs_t *rs)
{
    int64_t t = rs_ora(rs);
    if (rs->twi_t > t)
    {
        t = rs->twi_t;
    }
    return t;
}

static void rs_twi_bit(rs_t *rs, int64_t *t, int64_t T, int b)
{
    rs_ev(rs, rs->p_sda, *t, b);
    rs_ev(rs, rs->p_scl, *t + T / 4, 1);
    rs_ev(rs, rs->p_scl, *t + (3 * T) / 4, 0);
    *t += T;
}

static void rs_twi_byte(rs_t *rs, uint8_t v, int ack, const char *testo)
{
    if (!rs->twi_attiva)
    {
        return;
    }
    int64_t T = rs_twi_periodo(rs);
    int64_t t = rs_twi_cursore(rs);
    int64_t t0 = t;
    for (int k = 7; k >= 0; k--)
    {
        rs_twi_bit(rs, &t, T, (v >> k) & 1);
    }
    rs_twi_bit(rs, &t, T, ack ? 0 : 1);
    rs_annota(rs, rs->p_sda, t0, t, testo);
    rs->twi_t = t;
}

static void rs_cb_twi_out(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_t *rs = (rs_t *)param;
    rs_periferiche(rs);
    avr_twi_msg_irq_t m;
    m.u.v = value;
    int msg = m.u.twi.msg;
    char s[20];
    if (msg & TWI_COND_START)
    {
        int ind8 = m.u.twi.addr;
        int ind7 = ind8 >> 1;
        int lett = ind8 & 1;
        if (rs->twi_attiva)
        {
            int64_t T = rs_twi_periodo(rs);
            int64_t t = rs_twi_cursore(rs);
            if (rs->twi_occupato)
            {
                rs_ev(rs, rs->p_sda, t, 1);
                rs_ev(rs, rs->p_scl, t + T / 4, 1);
                rs_ev(rs, rs->p_sda, t + T / 2, 0);
                rs_ev(rs, rs->p_scl, t + (3 * T) / 4, 0);
                t += T;
            }
            else
            {
                rs_ev(rs, rs->p_sda, t, 1);
                rs_ev(rs, rs->p_scl, t, 1);
                rs_ev(rs, rs->p_sda, t + T / 4, 0);
                rs_ev(rs, rs->p_scl, t + T / 2, 0);
                t += T / 2 + T / 4;
            }
            rs->twi_t = t;
        }
        rs->twi_occupato = 1;
        rs->twi_parte = NULL;
        rs->twi_lettura = lett;
        rs->twi_ind = ind7;
        int ack = 0;
        for (int k = 0; k < rs->nparti; k++)
        {
            rs_parte_t *pt = rs->parti[k];
            if (pt->i2c_cerca && pt->i2c_cerca(pt, ind7))
            {
                rs->twi_parte = pt;
                ack = pt->i2c_start ? pt->i2c_start(pt, ind7, lett) : 1;
                if (!ack)
                {
                    rs->twi_parte = NULL;
                }
                break;
            }
        }
        if (ack)
        {
            avr_raise_irq(rs->twi_irq + TWI_IRQ_INPUT, avr_twi_irq_msg(TWI_COND_ACK, ind8, 1));
        }
        snprintf(s, sizeof(s), "0x%02X %c%s", ind7, lett ? 'R' : 'W', ack ? "" : " NACK");
        rs_twi_byte(rs, (uint8_t)ind8, ack, s);
    }
    if (msg & TWI_COND_WRITE)
    {
        int ack = 0;
        if (rs->twi_parte && rs->twi_parte->i2c_scrivi)
        {
            ack = rs->twi_parte->i2c_scrivi(rs->twi_parte, m.u.twi.data);
        }
        avr_raise_irq(rs->twi_irq + TWI_IRQ_INPUT, avr_twi_irq_msg(TWI_COND_ACK, m.u.twi.addr, ack ? 1 : 0));
        snprintf(s, sizeof(s), "0x%02X%s", m.u.twi.data, ack ? "" : " NACK");
        rs_twi_byte(rs, m.u.twi.data, ack, s);
    }
    if (msg & TWI_COND_READ)
    {
        int ackm = (msg & TWI_COND_ACK) ? 1 : 0;
        uint8_t v = 0xFF;
        if (rs->twi_parte && rs->twi_parte->i2c_leggi)
        {
            v = rs->twi_parte->i2c_leggi(rs->twi_parte, ackm);
        }
        avr_raise_irq(rs->twi_irq + TWI_IRQ_INPUT, avr_twi_irq_msg(TWI_COND_READ, m.u.twi.addr, v));
        snprintf(s, sizeof(s), "0x%02X%s", v, ackm ? "" : " NACK");
        rs_twi_byte(rs, v, ackm, s);
    }
    if (msg & TWI_COND_STOP)
    {
        if (rs->twi_parte && rs->twi_parte->i2c_stop)
        {
            rs->twi_parte->i2c_stop(rs->twi_parte);
        }
        rs->twi_parte = NULL;
        if (rs->twi_attiva && rs->twi_occupato)
        {
            int64_t T = rs_twi_periodo(rs);
            int64_t t = rs_twi_cursore(rs);
            rs_ev(rs, rs->p_sda, t, 0);
            rs_ev(rs, rs->p_scl, t + T / 4, 1);
            rs_ev(rs, rs->p_sda, t + T / 2, 1);
            rs->twi_t = t + T;
        }
        rs->twi_occupato = 0;
    }
}

static void rs_cb_adc(avr_irq_t *irq, uint32_t value, void *param)
{
    (void)irq;
    rs_t *rs = (rs_t *)param;
    union
    {
        avr_adc_mux_t mux;
        uint32_t v;
    } e;
    e.v = value;
    int canali[2] = { -1, -1 };
    if (e.mux.kind == ADC_MUX_SINGLE)
    {
        canali[0] = e.mux.src;
    }
    else if (e.mux.kind == ADC_MUX_DIFF)
    {
        canali[0] = e.mux.src;
        canali[1] = e.mux.diff;
    }
    for (int k = 0; k < 2; k++)
    {
        int c = canali[k];
        if (c < 0 || c >= RS_NADC)
        {
            continue;
        }
        int mv = rs->adc_mv[c];
        int p = rs->adc_pin[c];
        if (p >= 0)
        {
            for (int j = 0; j < rs->nparti; j++)
            {
                rs_parte_t *pt = rs->parti[j];
                int v;
                if (pt->analogico && pt->analogico(pt, p, &v))
                {
                    mv = v;
                    break;
                }
            }
        }
        avr_raise_irq(rs->adc_irq + ADC_IRQ_ADC0 + c, (uint32_t)(mv < 0 ? 0 : mv));
    }
}

static void rs_periferiche(rs_t *rs)
{
    avr_t *avr = rs->avr;
    if (!avr)
    {
        return;
    }
    int64_t ora = rs_ora(rs);
    for (int n = 0; n < 4; n++)
    {
        rs_uart_t *u = &rs->uart[n];
        if (!u->u)
        {
            continue;
        }
        int tx = avr_regbit_get(avr, u->u->txen) ? 1 : 0;
        int rx = avr_regbit_get(avr, u->u->rxen) ? 1 : 0;
        if (tx != u->attiva_tx)
        {
            u->attiva_tx = tx;
            if (u->tx >= 0)
            {
                rs->pin[u->tx].perif = tx;
                rs_ev(rs, u->tx, ora, tx ? 1 : rs->pin[u->tx].livello);
            }
        }
        if (rx != u->attiva_rx)
        {
            u->attiva_rx = rx;
            if (u->rx >= 0)
            {
                rs->pin[u->rx].perif = rx;
                rs_ev(rs, u->rx, ora, rx ? 1 : rs->pin[u->rx].livello);
            }
        }
    }
    if (rs->spi)
    {
        int on = avr_regbit_get(avr, rs->spi->spe) && avr_regbit_get(avr, rs->spi->mstr);
        if (on != rs->spi_attiva)
        {
            rs->spi_attiva = on;
            int cpol = (avr->data[rs->spi->r_spcr] >> 3) & 1;
            int pins[3] = { rs->p_sck, rs->p_mosi, rs->p_miso };
            for (int k = 0; k < 3; k++)
            {
                int p = pins[k];
                if (p < 0)
                {
                    continue;
                }
                rs->pin[p].perif = on;
                if (on && k == 0)
                {
                    rs_ev(rs, p, ora, cpol);
                }
                else if (!on)
                {
                    rs_ev(rs, p, ora, rs->pin[p].livello);
                }
            }
        }
    }
    if (rs->twi)
    {
        int on = avr_regbit_get(avr, rs->twi->twen) ? 1 : 0;
        if (on != rs->twi_attiva)
        {
            rs->twi_attiva = on;
            int pins[2] = { rs->p_sda, rs->p_scl };
            for (int k = 0; k < 2; k++)
            {
                int p = pins[k];
                if (p < 0)
                {
                    continue;
                }
                rs->pin[p].perif = on;
                rs_ev(rs, p, ora, on ? 1 : rs->pin[p].livello);
            }
        }
    }
}

static avr_io_t *rs_modulo(avr_t *avr, const char *tipo, char nome)
{
    for (avr_io_t *io = avr->io_port; io; io = io->next)
    {
        if (strcmp(io->kind, tipo) != 0)
        {
            continue;
        }
        if (strcmp(tipo, "uart") == 0 && ((avr_uart_t *)io)->name != nome)
        {
            continue;
        }
        if (strcmp(tipo, "port") == 0 && ((avr_ioport_t *)io)->name != nome)
        {
            continue;
        }
        return io;
    }
    return NULL;
}

static void rs_pin_iniziali(rs_t *rs)
{
    avr_t *avr = rs->avr;
    if (rs->rp)
    {
        for (int p = 0; p < RS_NPIN; p++)
        {
            rs_pin_t *pp = &rs->pin[p];
            if (!pp->esiste)
            {
                continue;
            }
            pp->livello = -1;
            pp->micro = -2;
            rs_aggiorna_pin(rs, p, 1);
        }
        return;
    }
    for (int n = 0; n < RS_NPORTE; n++)
    {
        avr_ioport_t *io = rs->ioport[n];
        if (!io)
        {
            continue;
        }
        rs->c_port[n] = avr->data[io->r_port];
        rs->c_ddr[n] = avr->data[io->r_ddr];
    }
    for (int p = 0; p < RS_NPIN; p++)
    {
        rs_pin_t *pp = &rs->pin[p];
        if (!pp->esiste)
        {
            continue;
        }
        pp->livello = -1;
        pp->micro = -2;
        rs_aggiorna_pin(rs, p, 1);
    }
}

static void rs_uart_spegni(rs_t *rs)
{
    if (rs->rp)
    {
        return;
    }
    for (int n = 0; n < 4; n++)
    {
        rs_uart_t *u = &rs->uart[n];
        if (!u->u)
        {
            continue;
        }
        avr_regbit_clear(rs->avr, u->u->txen);
        uint32_t f = 0;
        avr_ioctl(rs->avr, AVR_IOCTL_UART_SET_FLAGS('0' + n), &f);
        u->attiva_tx = 0;
        u->attiva_rx = 0;
        u->tx_libero = 0;
        u->rx_libero = 0;
        u->nin = 0;
        u->in_testa = 0;
        u->timer_rx = 0;
    }
}

static void *rs_crea_rp(int modello)
{
    rs_t *rs = calloc(1, sizeof(rs_t));
    rs->freq = 1000000000u;
    rs->vcc = 3300;
    rs->rp_modello = modello;
    rs->osservato = -1;
    rs->ferma_a = -1;
    rs->p_mosi = rs->p_miso = rs->p_sck = rs->p_sda = rs->p_scl = -1;
    for (int c = 0; c < RS_NADC; c++)
    {
        rs->adc_pin[c] = -1;
        rs->adc_mv[c] = -1;
    }
    rs->porte = 0xf;
    int npin = (modello == 2351) ? 48 : 30;
    int nadc = (modello == 2351) ? 8 : 4;
    int adc0 = (modello == 2351) ? 40 : 26;
    for (int p = 0; p < npin; p++)
    {
        rs_pin_t *pp = &rs->pin[p];
        pp->esiste = 1;
        pp->pilota = -1;
        pp->adc = -1;
        pp->bb = 2;
    }
    for (int c = 0; c < nadc; c++)
    {
        rs->adc_pin[c] = adc0 + c;
        rs->pin[adc0 + c].adc = c;
    }
    for (int n = 0; n < 4; n++)
    {
        rs->uart[n].rs = rs;
        rs->uart[n].n = n;
        rs->uart[n].tx = -1;
        rs->uart[n].rx = -1;
    }
    rs->uart_sel = 0;
    rs->rp = rp_crea(rs, modello);
    rs_pin_iniziali(rs);
    return rs;
}

RS_API void *rs_crea(const char *mcu, uint32_t freq, int vcc)
{
    if (mcu && (strcmp(mcu, "rp2040") == 0))
    {
        return rs_crea_rp(2040);
    }
    if (mcu && (strcmp(mcu, "rp2350") == 0))
    {
        return rs_crea_rp(2350);
    }
    if (mcu && (strcmp(mcu, "rp2350b") == 0))
    {
        return rs_crea_rp(2351);
    }
    if (mcu && (strcmp(mcu, "cattura") == 0))
    {
        return rs_crea_rp(1);
    }
    avr_global_logger_set(rs_logger_nulla);
    avr_t *avr = avr_make_mcu_by_name(mcu);
    if (!avr)
    {
        return NULL;
    }
    if (avr_init(avr) != 0)
    {
        return NULL;
    }
    rs_t *rs = calloc(1, sizeof(rs_t));
    rs->avr = avr;
    rs->freq = freq ? freq : 16000000;
    rs->vcc = vcc > 0 ? vcc : 5000;
    avr->frequency = rs->freq;
    avr->vcc = rs->vcc;
    avr->avcc = rs->vcc;
    avr->aref = rs->vcc;
    avr->sleep = rs_sleep_nulla;
    avr->log = 0;
    rs->osservato = -1;
    rs->ferma_a = -1;
    rs->p_mosi = rs->p_miso = rs->p_sck = rs->p_sda = rs->p_scl = -1;
    for (int c = 0; c < RS_NADC; c++)
    {
        rs->adc_pin[c] = -1;
    }
    for (int n = 0; n < RS_NPORTE; n++)
    {
        avr_ioport_t *io = (avr_ioport_t *)rs_modulo(avr, "port", (char)('A' + n));
        if (!io || !io->io.irq || io->r_port == 0)
        {
            continue;
        }
        rs->ioport[n] = io;
        rs->porte |= 1 << n;
        rs->pctx[n].rs = rs;
        rs->pctx[n].n = n;
        avr_irq_register_notify(io->io.irq + IOPORT_IRQ_REG_PORT, rs_cb_port, &rs->pctx[n]);
        avr_irq_register_notify(io->io.irq + IOPORT_IRQ_DIRECTION_ALL, rs_cb_ddr, &rs->pctx[n]);
        for (int b = 0; b < 8; b++)
        {
            rs_pin_t *pp = &rs->pin[n * 8 + b];
            pp->esiste = 1;
            pp->irq = io->io.irq + b;
            pp->pilota = -1;
            pp->adc = -1;
        }
    }
    for (int n = 0; n < 4; n++)
    {
        rs_uart_t *u = &rs->uart[n];
        u->rs = rs;
        u->n = n;
        u->tx = -1;
        u->rx = -1;
        u->u = (avr_uart_t *)rs_modulo(avr, "uart", (char)('0' + n));
        if (!u->u)
        {
            continue;
        }
        u->irq = u->u->io.irq;
        avr_irq_register_notify(u->irq + UART_IRQ_OUTPUT, rs_cb_uart_out, u);
    }
    rs->uart_sel = rs->uart[0].u ? 0 : -1;
    rs->spi = (avr_spi_t *)rs_modulo(avr, "spi", 0);
    if (rs->spi)
    {
        rs->spi_irq = rs->spi->io.irq;
        avr_irq_register_notify(rs->spi_irq + SPI_IRQ_OUTPUT, rs_cb_spi_out, rs);
    }
    rs->twi = (avr_twi_t *)rs_modulo(avr, "twi", 0);
    if (rs->twi)
    {
        rs->twi_irq = rs->twi->io.irq;
        avr_irq_register_notify(rs->twi_irq + TWI_IRQ_OUTPUT, rs_cb_twi_out, rs);
    }
    avr_io_t *adc = rs_modulo(avr, "adc", 0);
    if (adc)
    {
        rs->adc_irq = adc->irq;
        avr_irq_register_notify(rs->adc_irq + ADC_IRQ_OUT_TRIGGER, rs_cb_adc, rs);
    }
    rs_uart_spegni(rs);
    rs_pin_iniziali(rs);
    return rs;
}

static void rs_parti_libera(rs_t *rs)
{
    for (int k = 0; k < rs->nparti; k++)
    {
        rs_parte_t *pt = rs->parti[k];
        for (int s = 0; s < pt->npin; s++)
        {
            rs_guida(pt, s, -1);
        }
        if (pt->libera)
        {
            pt->libera(pt);
        }
        free(pt->st);
        free(pt);
    }
    rs->nparti = 0;
    for (int p = 0; p < RS_NPIN; p++)
    {
        rs->pin[p].nasc = 0;
        rs->pin[p].pullup_est = 0;
    }
}

RS_API void rs_libera(void *h)
{
    rs_t *rs = (rs_t *)h;
    if (!rs)
    {
        return;
    }
    rs_parti_libera(rs);
    for (int p = 0; p < RS_NPIN; p++)
    {
        free(rs->pin[p].ev);
    }
    for (int n = 0; n < 4; n++)
    {
        free(rs->uart[n].in);
    }
    free(rs->note);
    if (rs->rp)
    {
        rp_libera(rs->rp);
        free(rs);
        return;
    }
    avr_terminate(rs->avr);
    free(rs->avr);
    free(rs);
}

static uint32_t rs_le32(const uint8_t *p)
{
    return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static uint16_t rs_le16(const uint8_t *p)
{
    return (uint16_t)(p[0] | (p[1] << 8));
}

RS_API int rs_carica_elf(void *h, const char *file)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        int e = rp_carica_elf(rs->rp, file);
        rs_svuota_eventi(rs);
        rs_pin_iniziali(rs);
        return e;
    }
    FILE *f = fopen(file, "rb");
    if (!f)
    {
        return 1;
    }
    fseek(f, 0, SEEK_END);
    long n = ftell(f);
    fseek(f, 0, SEEK_SET);
    if (n < 52)
    {
        fclose(f);
        return 2;
    }
    uint8_t *b = malloc((size_t)n);
    if (fread(b, 1, (size_t)n, f) != (size_t)n)
    {
        fclose(f);
        free(b);
        return 2;
    }
    fclose(f);
    if (b[0] != 0x7F || b[1] != 'E' || b[2] != 'L' || b[3] != 'F' || b[4] != 1 || b[5] != 1)
    {
        free(b);
        return 3;
    }
    uint32_t phoff = rs_le32(b + 28);
    uint16_t phentsize = rs_le16(b + 42);
    uint16_t phnum = rs_le16(b + 44);
    avr_t *avr = rs->avr;
    uint32_t fsize = avr->flashend + 1;
    uint8_t *flash = malloc(fsize);
    memset(flash, 0xFF, fsize);
    uint32_t fmax = 0;
    uint32_t esize = avr->e2end + 1;
    uint8_t *ee = malloc(esize ? esize : 1);
    memset(ee, 0xFF, esize ? esize : 1);
    int ceee = 0;
    for (int k = 0; k < phnum; k++)
    {
        const uint8_t *ph = b + phoff + (uint32_t)k * phentsize;
        if ((long)(ph - b) + 32 > n)
        {
            break;
        }
        uint32_t tipo = rs_le32(ph);
        uint32_t off = rs_le32(ph + 4);
        uint32_t paddr = rs_le32(ph + 12);
        uint32_t filesz = rs_le32(ph + 16);
        if (tipo != 1 || filesz == 0 || (long)off + (long)filesz > n)
        {
            continue;
        }
        if (paddr < 0x800000)
        {
            if (paddr + filesz <= fsize)
            {
                memcpy(flash + paddr, b + off, filesz);
                if (paddr + filesz > fmax)
                {
                    fmax = paddr + filesz;
                }
            }
        }
        else if (paddr >= 0x810000 && paddr < 0x820000)
        {
            uint32_t a = paddr - 0x810000;
            if (a + filesz <= esize)
            {
                memcpy(ee + a, b + off, filesz);
                ceee = 1;
            }
        }
    }
    free(b);
    if (fmax == 0)
    {
        free(flash);
        free(ee);
        return 4;
    }
    avr_loadcode(avr, flash, fmax, 0);
    free(flash);
    if (ceee && esize)
    {
        avr_eeprom_desc_t d;
        d.ee = ee;
        d.offset = 0;
        d.size = esize;
        avr_ioctl(avr, AVR_IOCTL_EEPROM_SET, &d);
    }
    free(ee);
    avr->pc = 0;
    return 0;
}

static void rs_svuota_eventi(rs_t *rs)
{
    for (int p = 0; p < RS_NPIN; p++)
    {
        rs->pin[p].nev = 0;
    }
    rs->nnote = 0;
}

RS_API void rs_reset(void *h)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        rp_reset(rs->rp);
        rs->ntimer = 0;
        rs_svuota_eventi(rs);
        rs->ferma_a = -1;
        rs->i2c_parte[0] = NULL;
        rs->i2c_parte[1] = NULL;
        for (int p = 0; p < RS_NPIN; p++)
        {
            rs->pin[p].perif = 0;
            rs->pin[p].bb = 2;
        }
        for (int k = 0; k < rs->nparti; k++)
        {
            if (rs->parti[k]->azzera)
            {
                rs->parti[k]->azzera(rs->parti[k]);
            }
        }
        rs_pin_iniziali(rs);
        return;
    }
    avr_reset(rs->avr);
    rs_svuota_eventi(rs);
    rs_uart_spegni(rs);
    rs->spi_attiva = 0;
    rs->twi_attiva = 0;
    rs->twi_t = 0;
    rs->twi_occupato = 0;
    rs->twi_parte = NULL;
    rs->ferma_a = -1;
    for (int p = 0; p < RS_NPIN; p++)
    {
        rs->pin[p].perif = 0;
    }
    for (int k = 0; k < rs->nparti; k++)
    {
        if (rs->parti[k]->azzera)
        {
            rs->parti[k]->azzera(rs->parti[k]);
        }
    }
    rs_pin_iniziali(rs);
}

static int rs_stato(avr_t *avr)
{
    if (avr->state == cpu_Done)
    {
        return 2;
    }
    if (avr->state == cpu_Crashed)
    {
        return 3;
    }
    return 0;
}

static void rs_rp_raccogli(rs_t *rs)
{
    for (int n = 0; n < 3; n++)
    {
        rs_uart_t *u = &rs->uart[n];
        uint8_t b[1024];
        int k;
        while ((k = rp_uart_leggi(rs->rp, n, b, (int)sizeof(b))) > 0)
        {
            if (u->nout + k > (int)sizeof(u->out))
            {
                int via = u->nout + k - (int)sizeof(u->out) + 1024;
                if (via > u->nout)
                {
                    via = u->nout;
                }
                memmove(u->out, u->out + via, (size_t)(u->nout - via));
                u->nout -= via;
            }
            memcpy(u->out + u->nout, b, (size_t)k);
            u->nout += k;
        }
    }
}

static int rs_esegui_rp(rs_t *rs, int64_t ns, int msMax)
{
    if (rs->rp_modello == 1)
    {
        return 0;
    }
    uint64_t inizio = rs_ms();
    int64_t fine = rp_ora(rs->rp) + ns;
    while (rp_ora(rs->rp) < fine)
    {
        int64_t passo = fine - rp_ora(rs->rp);
        if (passo > 200000)
        {
            passo = 200000;
        }
        int s = rp_esegui(rs->rp, passo, 0);
        rs_rp_raccogli(rs);
        if (s)
        {
            return s;
        }
        if (rs->ferma_a >= 0 && rp_ora(rs->rp) >= rs->ferma_a)
        {
            rs->ferma_a = -1;
            return 1;
        }
        if (msMax > 0 && rs_ms() - inizio > (uint64_t)msMax)
        {
            break;
        }
    }
    return 0;
}

RS_API int rs_esegui(void *h, int64_t cicli, int msMax)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return rs_esegui_rp(rs, cicli, msMax);
    }
    avr_t *avr = rs->avr;
    int s = rs_stato(avr);
    if (s)
    {
        return s;
    }
    uint64_t inizio = rs_ms();
    avr_cycle_count_t meta = avr->cycle + (avr_cycle_count_t)cicli;
    unsigned conta = 0;
    while (avr->cycle < meta)
    {
        avr_run(avr);
        s = rs_stato(avr);
        if (s)
        {
            rs_periferiche(rs);
            return s;
        }
        if (rs->ferma_a >= 0 && (int64_t)avr->cycle >= rs->ferma_a)
        {
            rs->ferma_a = -1;
            rs_periferiche(rs);
            return 1;
        }
        if ((++conta & 511) == 0)
        {
            rs_periferiche(rs);
            if ((conta & 8191) == 0 && msMax > 0 && rs_ms() - inizio > (uint64_t)msMax)
            {
                break;
            }
        }
    }
    rs_periferiche(rs);
    return 0;
}

RS_API int rs_passo(void *h)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return rs_esegui_rp(rs, 10, 0);
    }
    int s = rs_stato(rs->avr);
    if (s)
    {
        return s;
    }
    avr_run(rs->avr);
    rs_periferiche(rs);
    s = rs_stato(rs->avr);
    if (s)
    {
        return s;
    }
    if (rs->ferma_a >= 0 && (int64_t)rs->avr->cycle >= rs->ferma_a)
    {
        rs->ferma_a = -1;
        return 1;
    }
    return 0;
}

RS_API int64_t rs_ciclo(void *h)
{
    rs_t *rs = (rs_t *)h;
    return rs_ora(rs);
}

RS_API uint32_t rs_registro(void *h, int core, int r)
{
    rs_t *rs = (rs_t *)h;
    if (!rs->rp)
    {
        return 0;
    }
    return rp_registro(rs->rp, core, r);
}

RS_API int rs_errore(void *h, char *buf, int max)
{
    rs_t *rs = (rs_t *)h;
    if (!rs->rp || max <= 0)
    {
        return 0;
    }
    snprintf(buf, (size_t)max, "%s", rp_errore(rs->rp));
    return (int)strlen(buf);
}

RS_API int rs_flash(void *h, uint8_t *buf, int max, int scrivi)
{
    rs_t *rs = (rs_t *)h;
    if (!rs->rp)
    {
        return 0;
    }
    return rp_flash(rs->rp, buf, max, scrivi);
}

RS_API int rs_info(void *h, int k)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return rp_info(rs->rp, k);
    }
    avr_t *avr = rs->avr;
    switch (k)
    {
        case 0:
            return avr->ramend;
        case 1:
            return (int)avr->flashend;
        case 2:
            return avr->e2end;
        case 3:
            return avr->ioend;
        case 4:
            return (int)avr->pc;
        case 5:
            return avr->data[R_SPL] | (avr->data[R_SPH] << 8);
        case 6:
        {
            int v = 0;
            for (int b = 0; b < 8; b++)
            {
                if (avr->sreg[b])
                {
                    v |= 1 << b;
                }
            }
            return v;
        }
        case 7:
            return (int)rs->freq;
        case 8:
            return rs->vcc;
        case 9:
            return rs->porte;
    }
    return 0;
}

RS_API int rs_memoria(void *h, int tipo, int ind)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return rp_memoria(rs->rp, tipo, ind);
    }
    avr_t *avr = rs->avr;
    if (ind < 0)
    {
        return -1;
    }
    if (tipo == 0)
    {
        if (ind > avr->ramend)
        {
            return -1;
        }
        if (ind == R_SREG)
        {
            return rs_info(h, 6);
        }
        return avr->data[ind];
    }
    if (tipo == 1)
    {
        if ((uint32_t)ind > avr->e2end)
        {
            return -1;
        }
        avr_eeprom_desc_t d;
        d.ee = NULL;
        d.offset = (uint16_t)ind;
        d.size = 1;
        if (avr_ioctl(avr, AVR_IOCTL_EEPROM_GET, &d) != 0 || !d.ee)
        {
            return -1;
        }
        return d.ee[0];
    }
    if (tipo == 2)
    {
        if ((uint32_t)ind > avr->flashend)
        {
            return -1;
        }
        return avr->flash[ind];
    }
    return -1;
}

static int rs_ev_visibili(rs_t *rs, int p)
{
    rs_pin_t *pp = &rs->pin[p];
    int64_t ora = rs_ora(rs);
    int n = pp->nev;
    while (n > 0 && (int64_t)(pp->ev[n - 1] >> 2) > ora)
    {
        n--;
    }
    return n;
}

RS_API int rs_pin(void *h, int p)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 2;
    }
    int n = rs_ev_visibili(rs, p);
    if (n > 0)
    {
        return (int)(rs->pin[p].ev[n - 1] & 3);
    }
    return rs->pin[p].livello;
}

RS_API int rs_pin_uscita(void *h, int p)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 0;
    }
    if (rs->rp)
    {
        return rs->pin[p].rp_oe ? 1 : 0;
    }
    if (rs->pin[p].perif)
    {
        for (int n = 0; n < 4; n++)
        {
            if (rs->uart[n].tx == p && rs->uart[n].attiva_tx)
            {
                return 1;
            }
        }
        if ((p == rs->p_sck || p == rs->p_mosi) && rs->spi_attiva)
        {
            return 1;
        }
    }
    return (rs->c_ddr[p >> 3] >> (p & 7)) & 1;
}

RS_API void rs_pilota(void *h, int p, int v)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return;
    }
    rs->pin[p].pilota = v < 0 ? -1 : (v ? 1 : 0);
    rs_aggiorna_pin(rs, p, 1);
}

RS_API void rs_adc(void *h, int canale, int mv)
{
    rs_t *rs = (rs_t *)h;
    if (canale < 0 || canale >= RS_NADC)
    {
        return;
    }
    rs->adc_mv[canale] = mv;
    if (rs->rp)
    {
        return;
    }
    if (rs->adc_irq)
    {
        avr_raise_irq(rs->adc_irq + ADC_IRQ_ADC0 + canale, (uint32_t)(mv < 0 ? 0 : mv));
    }
}

RS_API void rs_adc_pin(void *h, int canale, int p)
{
    rs_t *rs = (rs_t *)h;
    if (canale < 0 || canale >= RS_NADC)
    {
        return;
    }
    rs->adc_pin[canale] = p;
    if (p >= 0 && p < RS_NPIN)
    {
        rs->pin[p].adc = canale;
    }
}

RS_API int rs_pin_misura(void *h, int p, double *f, double *d, double *altoUs)
{
    rs_t *rs = (rs_t *)h;
    *f = 0;
    *d = 0;
    *altoUs = 0;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 0;
    }
    rs_pin_t *pp = &rs->pin[p];
    int n = rs_ev_visibili(rs, p);
    int64_t salite[3];
    int ns = 0;
    int64_t discesa = -1;
    for (int k = n - 1; k >= 1 && ns < 3; k--)
    {
        int lv = (int)(pp->ev[k] & 3);
        int lp = (int)(pp->ev[k - 1] & 3);
        int64_t t = (int64_t)(pp->ev[k] >> 2);
        if (lv == 1 && lp != 1)
        {
            salite[ns++] = t;
        }
        else if (lv != 1 && lp == 1 && ns == 1 && discesa < 0)
        {
            discesa = t;
        }
        else if (lv != 1 && lp == 1 && ns == 0)
        {
            discesa = t;
        }
    }
    if (ns >= 1)
    {
        int64_t alto = -1;
        for (int k = n - 1; k >= 1; k--)
        {
            int lv = (int)(pp->ev[k] & 3);
            int lp = (int)(pp->ev[k - 1] & 3);
            if (lv != 1 && lp == 1)
            {
                int64_t tf = (int64_t)(pp->ev[k] >> 2);
                for (int j = k - 1; j >= 1; j--)
                {
                    int a = (int)(pp->ev[j] & 3);
                    int b = (int)(pp->ev[j - 1] & 3);
                    if (a == 1 && b != 1)
                    {
                        alto = tf - (int64_t)(pp->ev[j] >> 2);
                        break;
                    }
                }
                break;
            }
        }
        if (alto > 0)
        {
            *altoUs = (double)alto * 1000000.0 / rs->freq;
        }
    }
    if (ns < 2)
    {
        return 0;
    }
    int64_t periodo = salite[0] - salite[1];
    if (periodo <= 0)
    {
        return 0;
    }
    int64_t ora = rs_ora(rs);
    if (ora - salite[0] > periodo * 3)
    {
        return 0;
    }
    *f = (double)rs->freq / (double)periodo;
    if (*altoUs > 0)
    {
        *d = (*altoUs * rs->freq / 1000000.0) / (double)periodo;
        if (*d > 1)
        {
            *d = 1;
        }
    }
    return 1;
}

RS_API int rs_eventi_conta(void *h, int p)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 0;
    }
    return rs_ev_visibili(rs, p);
}

RS_API int rs_evento(void *h, int p, int k, int64_t *t)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste || k < 0 || k >= rs->pin[p].nev)
    {
        if (t)
        {
            *t = 0;
        }
        return 2;
    }
    uint64_t v = rs->pin[p].ev[k];
    if (t)
    {
        *t = (int64_t)(v >> 2);
    }
    return (int)(v & 3);
}

RS_API int rs_evento_cerca(void *h, int p, int64_t t)
{
    rs_t *rs = (rs_t *)h;
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return -1;
    }
    int n = rs_ev_visibili(rs, p);
    uint64_t *ev = rs->pin[p].ev;
    int a = 0;
    int b = n - 1;
    int r = -1;
    while (a <= b)
    {
        int m = (a + b) / 2;
        if ((int64_t)(ev[m] >> 2) <= t)
        {
            r = m;
            a = m + 1;
        }
        else
        {
            b = m - 1;
        }
    }
    return r;
}

RS_API int rs_cattura(void *h, const uint8_t *dati, int campioni, int byte_campione, double hz)
{
    rs_t *rs = (rs_t *)h;
    if (!rs || rs->rp_modello != 1 || !dati || campioni <= 0 || hz <= 0.0 || byte_campione < 1 || byte_campione > 4)
    {
        return -1;
    }
    rs_svuota_eventi(rs);
    int canali = byte_campione * 8;
    double passo = 1e9 / hz;
    for (int p = 0; p < canali && p < RS_NPIN; p++)
    {
        int prec = -1;
        for (int i = 0; i < campioni; i++)
        {
            uint32_t v = 0;
            for (int b = 0; b < byte_campione; b++)
            {
                v |= (uint32_t)dati[(size_t)i * (size_t)byte_campione + (size_t)b] << (8 * b);
            }
            int lv = (int)((v >> p) & 1u);
            if (lv != prec)
            {
                rs_ev(rs, p, (int64_t)((double)i * passo + 0.5), lv);
                prec = lv;
            }
        }
    }
    rp_cattura_fine(rs->rp, (int64_t)((double)campioni * passo + 0.5));
    return 0;
}

RS_API int rs_note_conta(void *h)
{
    rs_t *rs = (rs_t *)h;
    int64_t ora = rs_ora(rs);
    int n = rs->nnote;
    while (n > 0 && rs->note[n - 1].t1 > ora)
    {
        n--;
    }
    return n;
}

RS_API int rs_nota(void *h, int k, int64_t *t0, int64_t *t1, int *p, char *testo)
{
    rs_t *rs = (rs_t *)h;
    if (k < 0 || k >= rs->nnote)
    {
        return 0;
    }
    rs_nota_t *n = &rs->note[k];
    *t0 = n->t0;
    *t1 = n->t1;
    *p = n->pin;
    strcpy(testo, n->testo);
    return 1;
}

RS_API void rs_osserva(void *h, int p)
{
    rs_t *rs = (rs_t *)h;
    rs->osservato = p;
    rs->ferma_a = -1;
}

RS_API void rs_pin_periferica(void *h, int tipo, int n, int p)
{
    rs_t *rs = (rs_t *)h;
    if (p >= RS_NPIN || (p >= 0 && !rs->pin[p].esiste))
    {
        p = -1;
    }
    switch (tipo)
    {
        case 0:
            if (n >= 0 && n < 4)
            {
                rs->uart[n].tx = p;
            }
            break;
        case 1:
            if (n >= 0 && n < 4)
            {
                rs->uart[n].rx = p;
            }
            break;
        case 2:
            rs->p_sda = p;
            break;
        case 3:
            rs->p_scl = p;
            break;
        case 4:
            rs->p_mosi = p;
            break;
        case 5:
            rs->p_miso = p;
            break;
        case 6:
            rs->p_sck = p;
            break;
    }
}

RS_API int rs_uart_presenti(void *h)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return 7;
    }
    int m = 0;
    for (int n = 0; n < 4; n++)
    {
        if (rs->uart[n].u)
        {
            m |= 1 << n;
        }
    }
    return m;
}

RS_API void rs_uart_scegli(void *h, int n)
{
    rs_t *rs = (rs_t *)h;
    if (n >= 0 && n < 4 && (rs->uart[n].u || (rs->rp && n < 3)))
    {
        rs->uart_sel = n;
    }
}

RS_API int rs_uart_baud(void *h, int n)
{
    rs_t *rs = (rs_t *)h;
    if (rs->rp)
    {
        return rp_uart_baud(rs->rp, n);
    }
    if (n < 0 || n >= 4 || !rs->uart[n].u)
    {
        return 0;
    }
    rs_uart_t *u = &rs->uart[n];
    if (!avr_regbit_get(rs->avr, u->u->txen) && !avr_regbit_get(rs->avr, u->u->rxen))
    {
        return 0;
    }
    int bits;
    int stop;
    int c = rs_bit_uart(u, &bits, &stop);
    if (c <= 0)
    {
        return 0;
    }
    return (int)((double)rs->freq / c + 0.5);
}

RS_API int rs_uart_leggi(void *h, uint8_t *buf, int max)
{
    rs_t *rs = (rs_t *)h;
    if (rs->uart_sel < 0)
    {
        return 0;
    }
    rs_uart_t *u = &rs->uart[rs->uart_sel];
    int n = u->nout < max ? u->nout : max;
    memcpy(buf, u->out, (size_t)n);
    memmove(u->out, u->out + n, (size_t)(u->nout - n));
    u->nout -= n;
    for (int k = 0; k < 4; k++)
    {
        if (k != rs->uart_sel && rs->uart[k].nout > 32768)
        {
            rs->uart[k].nout = 0;
        }
    }
    return n;
}

RS_API void rs_uart_scrivi(void *h, const uint8_t *buf, int n)
{
    rs_t *rs = (rs_t *)h;
    if (rs->uart_sel < 0 || n <= 0)
    {
        return;
    }
    if (rs->rp)
    {
        rp_uart_scrivi(rs->rp, rs->uart_sel, buf, n);
        return;
    }
    rs_uart_t *u = &rs->uart[rs->uart_sel];
    if (u->nin + n > u->capin)
    {
        int nc = u->nin + n + 256;
        uint8_t *nb = realloc(u->in, (size_t)nc);
        if (!nb)
        {
            return;
        }
        u->in = nb;
        u->capin = nc;
    }
    memcpy(u->in + u->nin, buf, (size_t)n);
    u->nin += n;
    if (!u->timer_rx)
    {
        u->timer_rx = 1;
        avr_cycle_timer_register(rs->avr, 1, rs_cb_uart_rx, u);
    }
}

RS_API void rs_parti_svuota(void *h)
{
    rs_t *rs = (rs_t *)h;
    rs_parti_libera(rs);
}

RS_API int rs_parte_crea(void *h, int tipo, const int *pins, int npin, uint32_t opz, uint32_t val)
{
    rs_t *rs = (rs_t *)h;
    if (rs->nparti >= RS_MAXPARTI)
    {
        return -1;
    }
    rs_parte_t *pt = rs_parte_nuova(rs, tipo, pins, npin, opz, val);
    if (!pt)
    {
        return -1;
    }
    return pt->id;
}

rs_parte_t *rs_parte_nuova(rs_t *rs, int tipo, const int *pins, int npin, uint32_t opz, uint32_t val)
{
    rs_parte_t *pt = calloc(1, sizeof(rs_parte_t));
    pt->rs = rs;
    pt->tipo = tipo;
    pt->id = rs->prossimo_id++;
    pt->npin = npin < 0 ? 0 : (npin > 16 ? 16 : npin);
    for (int k = 0; k < 16; k++)
    {
        pt->pin[k] = -1;
        pt->guida[k] = -1;
    }
    for (int k = 0; k < pt->npin; k++)
    {
        int p = pins ? pins[k] : -1;
        pt->pin[k] = (p >= 0 && p < RS_NPIN && rs->pin[p].esiste) ? p : -1;
    }
    pt->opz = opz;
    pt->val = val;
    rs->parti[rs->nparti++] = pt;
    rs_parti_crea_tipo(pt);
    if (!pt->st && !pt->pin_cambia && !pt->i2c_cerca && !pt->spi_byte && !pt->dati)
    {
        rs->nparti--;
        free(pt);
        return NULL;
    }
    return pt;
}

static rs_parte_t *rs_trova_parte(rs_t *rs, int id)
{
    for (int k = 0; k < rs->nparti; k++)
    {
        if (rs->parti[k]->id == id)
        {
            return rs->parti[k];
        }
    }
    return NULL;
}

RS_API void rs_parte_imposta(void *h, int id, int k, int v)
{
    rs_parte_t *pt = rs_trova_parte((rs_t *)h, id);
    if (pt && pt->imposta)
    {
        pt->imposta(pt, k, v);
    }
}

RS_API int rs_parte_dati(void *h, int id, uint8_t *buf, int max)
{
    rs_parte_t *pt = rs_trova_parte((rs_t *)h, id);
    if (!pt || !pt->dati)
    {
        return 0;
    }
    return pt->dati(pt, buf, max);
}

RS_API int rs_parte_pixel(void *h, int id, uint32_t *dst, int max)
{
    rs_parte_t *pt = rs_trova_parte((rs_t *)h, id);
    if (!pt || !pt->pixel)
    {
        return 0;
    }
    return pt->pixel(pt, dst, max);
}

RS_API void rs_parte_carica(void *h, int id, const uint8_t *buf, int n)
{
    rs_parte_t *pt = rs_trova_parte((rs_t *)h, id);
    if (pt && pt->carica)
    {
        pt->carica(pt, buf, n);
    }
}

void *rs_trova_parte_ext(rs_t *rs, int id)
{
    return rs_trova_parte(rs, id);
}

void rs_rp_pin(rs_t *rs, int p, int64_t t, int oe, int livello, int pull, int perif)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return;
    }
    rs_pin_t *pp = &rs->pin[p];
    pp->rp_oe = oe;
    pp->rp_liv = livello;
    pp->rp_pull = pull;
    if (!rs->rp)
    {
        pp->perif = perif;
        return;
    }
    if (perif != pp->perif)
    {
        pp->perif = perif;
        int lv = pp->livello;
        if (perif)
        {
            lv = 1;
            if (oe)
            {
                lv = livello;
            }
        }
        rs_ev(rs, p, t, lv);
    }
    rs->rp_t = t;
    rs->rp_t_valido = 1;
    rs_aggiorna_pin(rs, p, 0);
    rs->rp_t_valido = 0;
}

void rs_rp_onda(rs_t *rs, int p, int64_t t, int livello)
{
    rs_ev(rs, p, t, livello);
}

void rs_rp_nota(rs_t *rs, int p, int64_t t0, int64_t t1, const char *testo)
{
    rs_annota(rs, p, t0, t1, testo);
}

int rs_rp_i2c_start(rs_t *rs, int bus, int ind7, int lettura)
{
    bus &= 1;
    if (rs->i2c_parte[bus] && rs->i2c_parte[bus]->i2c_stop)
    {
        rs_parte_t *v = rs->i2c_parte[bus];
        rs->i2c_parte[bus] = NULL;
        (void)v;
    }
    rs->i2c_parte[bus] = NULL;
    for (int k = 0; k < rs->nparti; k++)
    {
        rs_parte_t *pt = rs->parti[k];
        if (pt->i2c_cerca && pt->i2c_cerca(pt, ind7))
        {
            int ack = pt->i2c_start ? pt->i2c_start(pt, ind7, lettura) : 1;
            if (ack)
            {
                rs->i2c_parte[bus] = pt;
            }
            return ack;
        }
    }
    return 0;
}

int rs_rp_i2c_scrivi(rs_t *rs, int bus, uint8_t v)
{
    rs_parte_t *pt = rs->i2c_parte[bus & 1];
    if (pt && pt->i2c_scrivi)
    {
        return pt->i2c_scrivi(pt, v);
    }
    return 0;
}

int rs_rp_i2c_leggi(rs_t *rs, int bus, int ack)
{
    rs_parte_t *pt = rs->i2c_parte[bus & 1];
    if (pt && pt->i2c_leggi)
    {
        return pt->i2c_leggi(pt, ack);
    }
    return 0xff;
}

void rs_rp_i2c_stop(rs_t *rs, int bus)
{
    rs_parte_t *pt = rs->i2c_parte[bus & 1];
    if (pt && pt->i2c_stop)
    {
        pt->i2c_stop(pt);
    }
    rs->i2c_parte[bus & 1] = NULL;
}

int rs_rp_spi(rs_t *rs, int bus, uint8_t v)
{
    (void)bus;
    int risposta = -1;
    for (int k = 0; k < rs->nparti; k++)
    {
        rs_parte_t *pt = rs->parti[k];
        if (pt->spi_byte)
        {
            int r = pt->spi_byte(pt, v);
            if (r >= 0 && risposta < 0)
            {
                risposta = r;
            }
        }
    }
    return risposta;
}

int rs_rp_adc(rs_t *rs, int canale)
{
    if (canale < 0 || canale >= RS_NADC)
    {
        return 0;
    }
    int p = rs->adc_pin[canale];
    if (p >= 0)
    {
        for (int j = 0; j < rs->nparti; j++)
        {
            rs_parte_t *pt = rs->parti[j];
            int v;
            if (pt->analogico && pt->analogico(pt, p, &v))
            {
                return v;
            }
        }
        if (rs->adc_mv[canale] < 0)
        {
            int lv = rs->pin[p].livello;
            return lv == 1 ? rs->vcc : 0;
        }
    }
    return rs->adc_mv[canale] < 0 ? 0 : rs->adc_mv[canale];
}

void rs_rp_bb(rs_t *rs, int p, int64_t t, int livello)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste || !rs->rp)
    {
        return;
    }
    rs->pin[p].bb = livello;
    rs->rp_t = t;
    rs->rp_t_valido = 1;
    rs_aggiorna_pin(rs, p, 0);
    rs->rp_t_valido = 0;
}
