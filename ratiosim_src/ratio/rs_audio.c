#include "rs_int.h"
#include <math.h>

void *rs_trova_parte_ext(rs_t *rs, int id);

static int rs_profondita = 0;

int rs_fonte_mv(rs_t *rs, int codice, int *mv)
{
    if (codice < 0 || rs_profondita > 6)
    {
        return 0;
    }
    rs_parte_t *d = rs_trova_parte_ext(rs, codice >> 3);
    if (!d || !d->analogico)
    {
        return 0;
    }
    rs_profondita++;
    int ok = d->analogico(d, -1000 - (codice & 7), mv);
    rs_profondita--;
    return ok;
}

int rs_pin_mv(rs_t *rs, int p)
{
    if (p < 0 || p >= RS_NPIN || !rs->pin[p].esiste)
    {
        return 0;
    }
    if (rs_profondita <= 6)
    {
        for (int k = 0; k < rs->nparti; k++)
        {
            rs_parte_t *pt = rs->parti[k];
            int v;
            if (pt->analogico)
            {
                rs_profondita++;
                int ok = pt->analogico(pt, p, &v);
                rs_profondita--;
                if (ok)
                {
                    return v;
                }
            }
        }
    }
    return rs->pin[p].livello == 1 ? rs->vcc : 0;
}

static void scrivi32(uint8_t *b, int32_t v)
{
    memcpy(b, &v, 4);
}

static int32_t satura24(double v)
{
    if (v > 8388607.0)
    {
        return 8388607;
    }
    if (v < -8388608.0)
    {
        return -8388608;
    }
    return (int32_t)(v < 0 ? v - 0.5 : v + 0.5);
}

typedef struct nau_t
{
    uint8_t reg[32];
    int ptr;
    int nb;
    int uv[2];
    int fonte[2];
    int32_t ultimo;
    int64_t pur_t;
    int64_t cal_t;
} nau_t;

static int nau_sps(nau_t *n)
{
    switch ((n->reg[2] >> 4) & 7)
    {
        case 0:
            return 10;
        case 1:
            return 20;
        case 2:
            return 40;
        case 3:
            return 80;
        default:
            return 320;
    }
}

static int nau_ingresso_uv(rs_parte_t *pt, int ch)
{
    nau_t *n = pt->st;
    int mv;
    if (n->fonte[ch] >= 0 && rs_fonte_mv(pt->rs, n->fonte[ch], &mv))
    {
        return mv * 1000;
    }
    return n->uv[ch];
}

static void nau_drdy(rs_parte_t *pt)
{
    nau_t *n = pt->st;
    int pronto = (n->reg[0] >> 5) & 1;
    int pol = (n->reg[1] >> 7) & 1;
    rs_guida(pt, 2, pol ? !pronto : pronto);
}

static avr_cycle_count_t nau_fine(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    rs_parte_t *pt = param;
    nau_t *n = pt->st;
    uint8_t pu = n->reg[0];
    if (!(pu & 0x02) || !(pu & 0x04) || !(pu & 0x10))
    {
        return 0;
    }
    int ch = (n->reg[2] >> 7) & 1;
    int gain = 1 << (n->reg[1] & 7);
    double vref;
    if (pu & 0x80)
    {
        static const int ldo[8] = { 4500, 4200, 3900, 3600, 3300, 3000, 2700, 2400 };
        vref = ldo[(n->reg[1] >> 3) & 7] * 1000.0;
    }
    else
    {
        vref = pt->rs->vcc * 1000.0;
    }
    double vin = nau_ingresso_uv(pt, ch);
    int32_t c = satura24(vin * gain / (0.5 * vref) * 8388608.0);
    n->ultimo = c;
    n->reg[0x12] = (uint8_t)(c >> 16);
    n->reg[0x13] = (uint8_t)(c >> 8);
    n->reg[0x14] = (uint8_t)c;
    n->reg[0] |= 0x20;
    nau_drdy(pt);
    return when + (avr_cycle_count_t)((double)pt->rs->freq / nau_sps(n));
}

static void nau_ciclo(rs_parte_t *pt)
{
    nau_t *n = pt->st;
    rs_timer_annulla(pt->rs, nau_fine, pt);
    if ((n->reg[0] & 0x16) == 0x16)
    {
        rs_timer_registra(pt->rs, (int64_t)((double)pt->rs->freq / nau_sps(n)), nau_fine, pt);
    }
}

static void nau_reset(rs_parte_t *pt)
{
    nau_t *n = pt->st;
    memset(n->reg, 0, sizeof(n->reg));
    n->reg[0x1F] = 0x0F;
    n->pur_t = -1;
    n->cal_t = -1;
    rs_timer_annulla(pt->rs, nau_fine, pt);
    nau_drdy(pt);
}

static void nau_scrivi_reg(rs_parte_t *pt, int r, uint8_t v)
{
    nau_t *n = pt->st;
    if (r == 0)
    {
        if (v & 0x01)
        {
            nau_reset(pt);
            n->reg[0] = 0x01;
            return;
        }
        uint8_t vecchio = n->reg[0];
        n->reg[0] = (uint8_t)((v & 0xD7) | (vecchio & 0x28));
        if ((v & 0x06) == 0x06 && !(vecchio & 0x08) && n->pur_t < 0)
        {
            n->pur_t = rs_ora(pt->rs) + rs_us(pt->rs, 200);
        }
        if ((v & 0x06) != 0x06)
        {
            n->reg[0] &= (uint8_t)~0x08;
            n->pur_t = -1;
        }
        nau_ciclo(pt);
        return;
    }
    if (r == 2)
    {
        n->reg[2] = (uint8_t)(v & ~0x08);
        if (v & 0x04)
        {
            n->cal_t = rs_ora(pt->rs) + (int64_t)((double)pt->rs->freq / nau_sps(n));
        }
        nau_ciclo(pt);
        return;
    }
    if (r == 0x12 || r == 0x13 || r == 0x14 || r == 0x1F)
    {
        return;
    }
    if (r >= 0 && r < 32)
    {
        n->reg[r] = v;
    }
    if (r == 1)
    {
        nau_drdy(pt);
    }
}

static void nau_aggiorna_stato(rs_parte_t *pt)
{
    nau_t *n = pt->st;
    int64_t ora = rs_ora(pt->rs);
    if (n->pur_t >= 0 && ora >= n->pur_t)
    {
        n->reg[0] |= 0x08;
        n->pur_t = -1;
    }
    if (n->cal_t >= 0 && ora >= n->cal_t)
    {
        n->reg[2] &= (uint8_t)~0x0C;
        n->cal_t = -1;
    }
}

static int nau_cerca(rs_parte_t *pt, int ind7)
{
    (void)pt;
    return ind7 == 0x2A;
}

static int nau_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    nau_t *n = pt->st;
    nau_aggiorna_stato(pt);
    if (!lett)
    {
        n->nb = 0;
    }
    return 1;
}

static int nau_scrivi(rs_parte_t *pt, uint8_t v)
{
    nau_t *n = pt->st;
    if (n->nb == 0)
    {
        n->ptr = v & 0x1F;
        n->nb = 1;
        return 1;
    }
    nau_scrivi_reg(pt, n->ptr, v);
    n->ptr = (n->ptr + 1) & 0x1F;
    return 1;
}

static uint8_t nau_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    nau_t *n = pt->st;
    nau_aggiorna_stato(pt);
    uint8_t v = n->reg[n->ptr];
    if (n->ptr == 0x12)
    {
        n->reg[0] &= (uint8_t)~0x20;
        nau_drdy(pt);
    }
    n->ptr = (n->ptr + 1) & 0x1F;
    return v;
}

static void nau_imposta(rs_parte_t *pt, int k, int v)
{
    nau_t *n = pt->st;
    if (k == 0 || k == 1)
    {
        n->uv[k] = v;
    }
    else if (k == 2 || k == 3)
    {
        n->fonte[k - 2] = v;
    }
}

static void nau_azzera(rs_parte_t *pt)
{
    nau_reset(pt);
}

static int nau_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    nau_t *n = pt->st;
    if (max < 48)
    {
        return 0;
    }
    nau_aggiorna_stato(pt);
    memset(buf, 0, 48);
    memcpy(buf, n->reg, 32);
    scrivi32(buf + 32, n->ultimo);
    scrivi32(buf + 36, nau_ingresso_uv(pt, 0));
    scrivi32(buf + 40, nau_ingresso_uv(pt, 1));
    scrivi32(buf + 44, nau_sps(n));
    return 48;
}

static void nau_libera(rs_parte_t *pt)
{
    rs_timer_annulla(pt->rs, nau_fine, pt);
}

typedef struct hx_t
{
    int uv[2];
    int fonte[2];
    int veloce;
    int sel;
    int sel_conv;
    int npulse;
    int pronto;
    int spento;
    int sck;
    int32_t dato;
    int32_t ultimo;
    int64_t t_alto;
    int assestamento;
} hx_t;

static int64_t hx_periodo(rs_parte_t *pt)
{
    hx_t *h = pt->st;
    return (int64_t)((double)pt->rs->freq / (h->veloce ? 80.0 : 10.0));
}

static int hx_ingresso_uv(rs_parte_t *pt, int ch)
{
    hx_t *h = pt->st;
    int mv;
    if (h->fonte[ch] >= 0 && rs_fonte_mv(pt->rs, h->fonte[ch], &mv))
    {
        return mv * 1000;
    }
    return h->uv[ch];
}

static avr_cycle_count_t hx_conv(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    rs_parte_t *pt = param;
    hx_t *h = pt->st;
    if (h->spento)
    {
        return 0;
    }
    if (h->npulse >= 25)
    {
        h->npulse = 0;
        h->sel_conv = h->sel;
    }
    if (h->assestamento > 0)
    {
        h->assestamento--;
        return when + (avr_cycle_count_t)hx_periodo(pt);
    }
    if (h->npulse == 0)
    {
        int ch = h->sel_conv == 2 ? 1 : 0;
        int gain = h->sel_conv == 2 ? 32 : (h->sel_conv == 3 ? 64 : 128);
        double fs = 0.5 * pt->rs->vcc * 1000.0 / gain;
        h->dato = satura24(hx_ingresso_uv(pt, ch) / fs * 8388608.0);
        h->ultimo = h->dato;
        h->pronto = 1;
        rs_guida(pt, 0, 0);
    }
    return when + (avr_cycle_count_t)hx_periodo(pt);
}

static avr_cycle_count_t hx_spegni(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    (void)when;
    rs_parte_t *pt = param;
    hx_t *h = pt->st;
    if (h->sck)
    {
        h->spento = 1;
        h->pronto = 0;
        h->npulse = 0;
        rs_timer_annulla(pt->rs, hx_conv, pt);
        rs_guida(pt, 0, 1);
    }
    return 0;
}

static void hx_riparti(rs_parte_t *pt)
{
    hx_t *h = pt->st;
    h->spento = 0;
    h->pronto = 0;
    h->npulse = 0;
    h->sel = 1;
    h->sel_conv = 1;
    h->assestamento = 3;
    rs_guida(pt, 0, 1);
    rs_timer_annulla(pt->rs, hx_conv, pt);
    rs_timer_registra(pt->rs, hx_periodo(pt), hx_conv, pt);
}

static void hx_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    hx_t *h = pt->st;
    if (slot != 1)
    {
        return;
    }
    int alto = lv == 1;
    if (alto == h->sck)
    {
        return;
    }
    h->sck = alto;
    if (alto)
    {
        h->t_alto = rs_ora(pt->rs);
        rs_timer_annulla(pt->rs, hx_spegni, pt);
        rs_timer_registra(pt->rs, rs_us(pt->rs, 60), hx_spegni, pt);
        if (h->spento)
        {
            return;
        }
        if (h->pronto || (h->npulse > 0 && h->npulse < 27))
        {
            h->npulse++;
            h->pronto = 0;
            if (h->npulse <= 24)
            {
                rs_guida(pt, 0, (h->dato >> (24 - h->npulse)) & 1);
            }
            else
            {
                rs_guida(pt, 0, 1);
                h->sel = h->npulse - 24;
            }
        }
    }
    else
    {
        rs_timer_annulla(pt->rs, hx_spegni, pt);
        if (h->spento)
        {
            hx_riparti(pt);
        }
    }
}

static void hx_imposta(rs_parte_t *pt, int k, int v)
{
    hx_t *h = pt->st;
    if (k == 0 || k == 1)
    {
        h->uv[k] = v;
    }
    else if (k == 2 || k == 3)
    {
        h->fonte[k - 2] = v;
    }
    else if (k == 4)
    {
        h->veloce = v ? 1 : 0;
    }
}

static void hx_azzera(rs_parte_t *pt)
{
    hx_t *h = pt->st;
    h->sck = rs_livello_slot(pt, 1) == 1;
    hx_riparti(pt);
}

static int hx_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    hx_t *h = pt->st;
    if (max < 32)
    {
        return 0;
    }
    memset(buf, 0, 32);
    scrivi32(buf, h->ultimo);
    scrivi32(buf + 4, h->sel_conv);
    scrivi32(buf + 8, h->spento ? 2 : (h->assestamento > 0 ? 1 : 0));
    scrivi32(buf + 12, hx_ingresso_uv(pt, 0));
    scrivi32(buf + 16, hx_ingresso_uv(pt, 1));
    scrivi32(buf + 20, h->veloce ? 80 : 10);
    return 32;
}

static void hx_libera(rs_parte_t *pt)
{
    rs_timer_annulla(pt->rs, hx_conv, pt);
    rs_timer_annulla(pt->rs, hx_spegni, pt);
}

typedef struct mux_t
{
    int mv[16];
    int fonte[16];
} mux_t;

static int mux_canale(rs_parte_t *pt)
{
    int c = 0;
    for (int k = 0; k < 4; k++)
    {
        if (rs_livello_slot(pt, k) == 1)
        {
            c |= 1 << k;
        }
    }
    return c;
}

static int mux_attivo(rs_parte_t *pt)
{
    return pt->pin[4] < 0 || rs_livello_slot(pt, 4) != 1;
}

static int mux_valore(rs_parte_t *pt, int c)
{
    mux_t *m = pt->st;
    int mv;
    if (m->fonte[c] >= 0 && rs_fonte_mv(pt->rs, m->fonte[c], &mv))
    {
        return mv;
    }
    return m->mv[c];
}

static int mux_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (!(p == -1000 || (p >= 0 && p == pt->pin[5])))
    {
        return 0;
    }
    if (!mux_attivo(pt))
    {
        return 0;
    }
    *mv = mux_valore(pt, mux_canale(pt));
    return 1;
}

static void mux_imposta(rs_parte_t *pt, int k, int v)
{
    mux_t *m = pt->st;
    if (k >= 0 && k < 16)
    {
        m->mv[k] = v;
    }
    else if (k >= 16 && k < 32)
    {
        m->fonte[k - 16] = v;
    }
}

static int mux_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    if (max < 72)
    {
        return 0;
    }
    memset(buf, 0, 72);
    scrivi32(buf, mux_canale(pt));
    scrivi32(buf + 4, mux_attivo(pt));
    for (int c = 0; c < 16; c++)
    {
        scrivi32(buf + 8 + c * 4, mux_valore(pt, c));
    }
    return 72;
}

static int dac08_codice(rs_parte_t *pt)
{
    int d = 0;
    for (int k = 0; k < 8; k++)
    {
        if (rs_livello_slot(pt, k) == 1)
        {
            d |= 0x80 >> k;
        }
    }
    return d;
}

static int dac08_mv(rs_parte_t *pt)
{
    double i_ua = (double)pt->opz * dac08_codice(pt) / 256.0;
    return (int)(i_ua * (double)pt->val / 1000.0 + 0.5);
}

static int dac08_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p == -1000 || (p >= 0 && p == pt->pin[8]))
    {
        *mv = dac08_mv(pt);
        return 1;
    }
    return 0;
}

static void dac08_imposta(rs_parte_t *pt, int k, int v)
{
    if (k == 0)
    {
        pt->opz = (uint32_t)v;
    }
    else if (k == 1)
    {
        pt->val = (uint32_t)v;
    }
}

static int dac08_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    if (max < 8)
    {
        return 0;
    }
    scrivi32(buf, dac08_codice(pt));
    scrivi32(buf + 4, dac08_mv(pt));
    return 8;
}

typedef struct mcp_canale_t
{
    uint16_t codice;
    int vref;
    int gain;
    int pd;
} mcp_canale_t;

typedef struct mcp_t
{
    int ind;
    mcp_canale_t in[4];
    mcp_canale_t out[4];
    mcp_canale_t ee[4];
    int nb;
    uint8_t cmd;
    uint8_t b[3];
    int nbuf;
    int canale;
    int udac;
    int generale;
    int rd;
    int64_t fine_ee;
    int ldac;
} mcp_t;

static int mcp_ldac_basso(rs_parte_t *pt)
{
    return pt->pin[2] < 0 || rs_livello_slot(pt, 2) == 0;
}

static void mcp_aggiorna(rs_parte_t *pt, int c)
{
    mcp_t *m = pt->st;
    if (c < 0)
    {
        for (int k = 0; k < 4; k++)
        {
            m->out[k] = m->in[k];
        }
    }
    else
    {
        m->out[c] = m->in[c];
    }
}

static int mcp_mv(rs_parte_t *pt, int c)
{
    mcp_t *m = pt->st;
    mcp_canale_t *o = &m->out[c];
    if (o->pd)
    {
        return 0;
    }
    double v;
    if (o->vref)
    {
        v = 2048.0 * (o->gain ? 2 : 1) * o->codice / 4096.0;
    }
    else
    {
        v = (double)pt->rs->vcc * o->codice / 4096.0;
    }
    if (v > pt->rs->vcc)
    {
        v = pt->rs->vcc;
    }
    return (int)(v + 0.5);
}

static int mcp_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p <= -1000 && p >= -1003)
    {
        *mv = mcp_mv(pt, -1000 - p);
        return 1;
    }
    for (int c = 0; c < 4; c++)
    {
        if (p >= 0 && p == pt->pin[4 + c])
        {
            *mv = mcp_mv(pt, c);
            return 1;
        }
    }
    return 0;
}

static void mcp_rdy(rs_parte_t *pt)
{
    mcp_t *m = pt->st;
    int pronto = rs_ora(pt->rs) >= m->fine_ee;
    rs_guida(pt, 3, pronto ? -1 : 0);
}

static avr_cycle_count_t mcp_ee_fine(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    (void)when;
    mcp_rdy(param);
    return 0;
}

static void mcp_scrivi_ee(rs_parte_t *pt, int c)
{
    mcp_t *m = pt->st;
    m->ee[c] = m->in[c];
    m->fine_ee = rs_ora(pt->rs) + rs_us(pt->rs, 50000);
    mcp_rdy(pt);
    rs_timer_annulla(pt->rs, mcp_ee_fine, pt);
    rs_timer_registra(pt->rs, rs_us(pt->rs, 50000) + 1, mcp_ee_fine, pt);
}

static int mcp_cerca(rs_parte_t *pt, int ind7)
{
    mcp_t *m = pt->st;
    return ind7 == m->ind || ind7 == 0;
}

static int mcp_start(rs_parte_t *pt, int ind7, int lett)
{
    mcp_t *m = pt->st;
    m->generale = ind7 == 0;
    m->nb = 0;
    m->nbuf = 0;
    m->rd = lett ? 0 : -1;
    return 1;
}

static void mcp_dato_canale(rs_parte_t *pt, int c, uint8_t a, uint8_t b, int pieno)
{
    mcp_t *m = pt->st;
    if (pieno)
    {
        m->in[c].vref = (a >> 7) & 1;
        m->in[c].gain = (a >> 4) & 1;
    }
    m->in[c].pd = (a >> 5) & 3;
    m->in[c].codice = (uint16_t)(((a & 0x0F) << 8) | b);
}

static int mcp_scrivi(rs_parte_t *pt, uint8_t v)
{
    mcp_t *m = pt->st;
    if (m->generale)
    {
        if (m->nb == 0)
        {
            if (v == 0x06)
            {
                for (int k = 0; k < 4; k++)
                {
                    m->in[k] = m->ee[k];
                }
                mcp_aggiorna(pt, -1);
            }
            else if (v == 0x08)
            {
                mcp_aggiorna(pt, -1);
            }
            else if (v == 0x09)
            {
                for (int k = 0; k < 4; k++)
                {
                    m->in[k].pd = 0;
                    m->out[k].pd = 0;
                }
            }
        }
        m->nb++;
        return 1;
    }
    if (m->nb == 0)
    {
        m->nb = 1;
        if ((v >> 6) == 0)
        {
            m->cmd = 0;
            m->canale = 0;
            m->b[0] = v;
            m->nbuf = 1;
            return 1;
        }
        m->cmd = v;
        m->nbuf = 0;
        int alto = v >> 5;
        if (alto == 2)
        {
            m->canale = (v >> 1) & 3;
            m->udac = v & 1;
        }
        else if (alto == 4)
        {
            for (int k = 0; k < 4; k++)
            {
                m->in[k].vref = (v >> (3 - k)) & 1;
                m->out[k].vref = m->in[k].vref;
            }
        }
        else if (alto == 6)
        {
            for (int k = 0; k < 4; k++)
            {
                m->in[k].gain = (v >> (3 - k)) & 1;
                m->out[k].gain = m->in[k].gain;
            }
        }
        else if (alto == 5)
        {
            m->in[0].pd = (v >> 2) & 3;
            m->in[1].pd = v & 3;
            m->out[0].pd = m->in[0].pd;
            m->out[1].pd = m->in[1].pd;
        }
        return 1;
    }
    if (m->cmd == 0)
    {
        m->b[m->nbuf++] = v;
        if (m->nbuf == 2)
        {
            mcp_dato_canale(pt, m->canale, m->b[0], m->b[1], 0);
            if (mcp_ldac_basso(pt))
            {
                mcp_aggiorna(pt, m->canale);
            }
            m->canale = (m->canale + 1) & 3;
            m->nbuf = 0;
        }
        return 1;
    }
    int alto = m->cmd >> 5;
    if (alto == 5)
    {
        if (m->nbuf == 0)
        {
            m->in[2].pd = (v >> 6) & 3;
            m->in[3].pd = (v >> 4) & 3;
            m->out[2].pd = m->in[2].pd;
            m->out[3].pd = m->in[3].pd;
            m->nbuf = 1;
        }
        return 1;
    }
    if (alto != 2)
    {
        return 1;
    }
    int tipo = (m->cmd >> 3) & 3;
    if (tipo == 0 && m->nbuf == 0 && (v >> 3) == 0x08)
    {
        m->cmd = v;
        m->canale = (v >> 1) & 3;
        m->udac = v & 1;
        return 1;
    }
    m->b[m->nbuf++] = v;
    if (m->nbuf < 2)
    {
        return 1;
    }
    m->nbuf = 0;
    mcp_dato_canale(pt, m->canale, m->b[0], m->b[1], 1);
    int aggiorna = m->udac == 0 || mcp_ldac_basso(pt);
    if (tipo == 0)
    {
        if (aggiorna)
        {
            mcp_aggiorna(pt, m->canale);
        }
    }
    else if (tipo == 2)
    {
        mcp_scrivi_ee(pt, m->canale);
        if (aggiorna)
        {
            mcp_aggiorna(pt, m->canale);
        }
        if (m->canale < 3)
        {
            m->canale++;
        }
    }
    else if (tipo == 3)
    {
        mcp_scrivi_ee(pt, m->canale);
        if (aggiorna)
        {
            mcp_aggiorna(pt, m->canale);
        }
    }
    return 1;
}

static uint8_t mcp_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    mcp_t *m = pt->st;
    int k = m->rd % 24;
    m->rd++;
    int c = k / 6;
    int j = k % 6;
    int pronto = rs_ora(pt->rs) >= m->fine_ee;
    mcp_canale_t *s = j < 3 ? &m->in[c] : &m->ee[c];
    switch (j % 3)
    {
        case 0:
            return (uint8_t)((pronto ? 0x80 : 0) | 0x40 | (c << 4) | (m->ind & 7));
        case 1:
            return (uint8_t)((s->vref << 7) | (s->pd << 5) | (s->gain << 4) | (s->codice >> 8));
        default:
            return (uint8_t)(s->codice & 0xFF);
    }
}

static void mcp_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    mcp_t *m = pt->st;
    if (slot != 2)
    {
        return;
    }
    if (m->ldac == 1 && lv == 0)
    {
        mcp_aggiorna(pt, -1);
    }
    m->ldac = lv;
}

static void mcp_azzera(rs_parte_t *pt);

static void mcp_imposta(rs_parte_t *pt, int k, int v)
{
    mcp_t *m = pt->st;
    if (k >= 0 && k < 4)
    {
        m->ee[k].codice = (uint16_t)(v & 0x0FFF);
        m->ee[k].gain = (v >> 12) & 1;
        m->ee[k].pd = (v >> 13) & 3;
        m->ee[k].vref = (v >> 15) & 1;
    }
    else if (k == 99)
    {
        mcp_azzera(pt);
    }
}

static void mcp_azzera(rs_parte_t *pt)
{
    mcp_t *m = pt->st;
    for (int k = 0; k < 4; k++)
    {
        m->in[k] = m->ee[k];
        m->out[k] = m->ee[k];
    }
    m->fine_ee = 0;
    m->ldac = rs_livello_slot(pt, 2);
    mcp_rdy(pt);
}

static int mcp_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    mcp_t *m = pt->st;
    if (max < 64)
    {
        return 0;
    }
    memset(buf, 0, 64);
    for (int c = 0; c < 4; c++)
    {
        mcp_canale_t *o = &m->out[c];
        scrivi32(buf + c * 16, o->codice);
        scrivi32(buf + c * 16 + 4, o->vref | (o->gain << 1) | (o->pd << 2));
        scrivi32(buf + c * 16 + 8, mcp_mv(pt, c));
        mcp_canale_t *e = &m->ee[c];
        scrivi32(buf + c * 16 + 12, e->codice | (e->gain << 12) | (e->pd << 13) | (e->vref << 15));
    }
    return 64;
}

static void mcp_libera(rs_parte_t *pt)
{
    rs_timer_annulla(pt->rs, mcp_ee_fine, pt);
}

typedef struct ad_t
{
    int ind;
    uint16_t input;
    uint16_t dac;
    uint16_t ctrl;
    int nb;
    uint8_t b[3];
    int ultimo;
    int rd;
    int ldac;
} ad_t;

static int ad_ldac_basso(rs_parte_t *pt)
{
    return pt->pin[3] < 0 || rs_livello_slot(pt, 3) == 0;
}

static int ad_mv(rs_parte_t *pt)
{
    ad_t *a = pt->st;
    if ((a->ctrl >> 13) & 3)
    {
        return 0;
    }
    double v = 2500.0 * ((a->ctrl >> 11) & 1 ? 2 : 1) * a->dac / 65536.0;
    if (v > pt->rs->vcc)
    {
        v = pt->rs->vcc;
    }
    return (int)(v + 0.5);
}

static int ad_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p == -1000 || (p >= 0 && p == pt->pin[2]))
    {
        *mv = ad_mv(pt);
        return 1;
    }
    return 0;
}

static int ad_cerca(rs_parte_t *pt, int ind7)
{
    return ind7 == ((ad_t *)pt->st)->ind;
}

static int ad_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    ad_t *a = pt->st;
    a->nb = 0;
    a->rd = lett ? 0 : -1;
    return 1;
}

static int ad_scrivi(rs_parte_t *pt, uint8_t v)
{
    ad_t *a = pt->st;
    a->b[a->nb++] = v;
    if (a->nb < 3)
    {
        return 1;
    }
    a->nb = 0;
    int c = a->b[0] >> 4;
    uint16_t d = (uint16_t)((a->b[1] << 8) | a->b[2]);
    a->ultimo = c;
    switch (c)
    {
        case 1:
            a->input = d;
            if (ad_ldac_basso(pt))
            {
                a->dac = a->input;
            }
            break;
        case 2:
            a->dac = a->input;
            break;
        case 3:
            a->input = d;
            a->dac = d;
            break;
        case 4:
            if (d & 0x8000)
            {
                a->input = 0;
                a->dac = 0;
                a->ctrl = 0;
            }
            else
            {
                a->ctrl = (uint16_t)(d & 0x7800);
            }
            break;
    }
    return 1;
}

static uint8_t ad_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    ad_t *a = pt->st;
    uint16_t w = a->ultimo == 4 ? a->ctrl : (a->ultimo == 1 ? a->input : a->dac);
    uint8_t v = (a->rd & 1) ? (uint8_t)(w & 0xFF) : (uint8_t)(w >> 8);
    a->rd++;
    return v;
}

static void ad_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    ad_t *a = pt->st;
    if (slot == 3)
    {
        if (a->ldac == 1 && lv == 0)
        {
            a->dac = a->input;
        }
        a->ldac = lv;
    }
}

static void ad_azzera(rs_parte_t *pt)
{
    ad_t *a = pt->st;
    a->input = 0;
    a->dac = 0;
    a->ctrl = 0;
    a->nb = 0;
    a->ultimo = 3;
    a->ldac = rs_livello_slot(pt, 3);
}

static int ad_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    ad_t *a = pt->st;
    if (max < 16)
    {
        return 0;
    }
    scrivi32(buf, a->dac);
    scrivi32(buf + 4, a->input);
    scrivi32(buf + 8, a->ctrl);
    scrivi32(buf + 12, ad_mv(pt));
    return 16;
}

static int i2s_frequenza(double hz)
{
    static const int std[] = { 8000, 11025, 12000, 16000, 22050, 24000, 32000, 44100, 48000, 88200, 96000, 176400, 192000 };
    for (unsigned k = 0; k < sizeof(std) / sizeof(std[0]); k++)
    {
        if (fabs(hz - std[k]) < std[k] * 0.005)
        {
            return std[k];
        }
    }
    return (int)(hz + 0.5);
}

#define I2S_RING 65536

typedef struct i2sd_t
{
    int modello;
    int lj;
    int lr_prec;
    uint64_t acc;
    int nbit;
    int bit_slot;
    int32_t parola[2];
    int64_t t_frame;
    double periodo;
    int nperiodi;
    int64_t frame_tot;
    int16_t *ring;
    int wr;
    int rd;
    int mv[2];
    int picco[2];
    uint8_t reg[256];
    int ptr;
    int nb;
    int autoinc;
    int ind;
} i2sd_t;

static double i2sd_vpicco(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    switch (d->modello)
    {
        case 1:
            return 1273.0 * pt->rs->vcc / 3000.0;
        case 2:
        {
            static const double g[5] = { 3, 6, 9, 12, 15 };
            int k = (pt->opz >> 12) & 7;
            if (k > 4)
            {
                k = 2;
            }
            return 1414.2 * pow(10.0, (2.1 + g[k]) / 20.0);
        }
        default:
            return 2970.0;
    }
}

static int i2sd_formato_lj(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    if (d->modello == 3)
    {
        return ((d->reg[40] >> 4) & 3) == 3;
    }
    return d->lj;
}

static int i2sd_spento(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    int lv = pt->pin[3] < 0 ? -1 : rs_livello_slot(pt, 3);
    switch (d->modello)
    {
        case 0:
            return lv == 0;
        case 1:
            return lv == 1;
        case 2:
            return lv == 0;
        default:
            return lv == 0 || (d->reg[3] & 0x11) == 0x11 || (d->reg[2] & 0x11);
    }
}

static double i2sd_volume(rs_parte_t *pt, int c)
{
    i2sd_t *d = pt->st;
    if (d->modello != 3)
    {
        return 1.0;
    }
    if (d->reg[3] & (c == 0 ? 0x10 : 0x01))
    {
        return 0;
    }
    int r = d->reg[c == 0 ? 61 : 62];
    if (r == 255)
    {
        return 0;
    }
    return pow(10.0, (24.0 - r * 0.5) / 20.0);
}

static void i2sd_frame(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    int64_t ora = rs_ora(pt->rs);
    if (d->t_frame > 0)
    {
        double p = (double)(ora - d->t_frame);
        if (d->periodo <= 0 || fabs(p - d->periodo) > d->periodo * 0.2)
        {
            d->periodo = p;
            d->nperiodi = 1;
        }
        else
        {
            d->periodo += (p - d->periodo) / 32.0;
            d->nperiodi++;
        }
    }
    d->t_frame = ora;
    d->frame_tot++;
    double s[2];
    int spento = i2sd_spento(pt);
    for (int c = 0; c < 2; c++)
    {
        s[c] = spento ? 0 : d->parola[c] / 2147483648.0 * i2sd_volume(pt, c);
        if (s[c] > 1)
        {
            s[c] = 1;
        }
        if (s[c] < -1)
        {
            s[c] = -1;
        }
    }
    if (d->modello == 2)
    {
        int sel = (pt->opz >> 8) & 3;
        double m = sel == 0 ? s[0] : (sel == 1 ? s[1] : (s[0] + s[1]) / 2);
        s[0] = m;
        s[1] = m;
    }
    double vp = i2sd_vpicco(pt);
    for (int c = 0; c < 2; c++)
    {
        double v = s[c] * vp;
        if (d->modello == 2)
        {
            if (v > pt->rs->vcc)
            {
                v = pt->rs->vcc;
            }
            if (v < -pt->rs->vcc)
            {
                v = -pt->rs->vcc;
            }
        }
        d->mv[c] = (int)(v < 0 ? v - 0.5 : v + 0.5);
        int a = (int)(fabs(s[c]) * 1000);
        if (a > d->picco[c])
        {
            d->picco[c] = a;
        }
    }
    int succ = (d->wr + 1) % I2S_RING;
    if (succ == d->rd)
    {
        d->rd = (d->rd + 1) % I2S_RING;
    }
    d->ring[d->wr * 2] = (int16_t)(s[0] * 32767);
    d->ring[d->wr * 2 + 1] = (int16_t)(s[1] * 32767);
    d->wr = succ;
}

static int32_t i2s_valore(uint64_t acc, int nbit)
{
    if (nbit <= 0)
    {
        return 0;
    }
    if (nbit >= 32)
    {
        return (int32_t)(uint32_t)(acc >> (nbit - 32));
    }
    return (int32_t)(uint32_t)(acc << (32 - nbit));
}

static void i2sd_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    i2sd_t *d = pt->st;
    if (slot != 0 || lv != 1)
    {
        return;
    }
    int lr = rs_livello_slot(pt, 2) == 1;
    int bit = rs_livello_slot(pt, 1) == 1;
    int lj = i2sd_formato_lj(pt);
    if (lr != d->lr_prec)
    {
        int c_prec;
        if (lj)
        {
            c_prec = d->lr_prec ? 0 : 1;
            d->parola[c_prec] = i2s_valore(d->acc, d->nbit);
            d->bit_slot = d->nbit;
            d->acc = (uint64_t)bit;
            d->nbit = 1;
            if (lr == 1)
            {
                i2sd_frame(pt);
            }
        }
        else
        {
            c_prec = d->lr_prec ? 1 : 0;
            d->acc = (d->acc << 1) | (uint64_t)bit;
            d->nbit++;
            d->parola[c_prec] = i2s_valore(d->acc, d->nbit);
            d->bit_slot = d->nbit;
            d->acc = 0;
            d->nbit = 0;
            if (lr == 0)
            {
                i2sd_frame(pt);
            }
        }
        d->lr_prec = lr;
        return;
    }
    if (d->nbit < 64)
    {
        d->acc = (d->acc << 1) | (uint64_t)bit;
        d->nbit++;
    }
}

static int i2sd_analogico(rs_parte_t *pt, int p, int *mv)
{
    i2sd_t *d = pt->st;
    if (p == -1000 || p == -1001)
    {
        int64_t ora = rs_ora(pt->rs);
        if (d->t_frame == 0 || ora - d->t_frame > (int64_t)pt->rs->freq / 20)
        {
            *mv = 0;
            return 1;
        }
        *mv = d->mv[-1000 - p];
        return 1;
    }
    return 0;
}

static void i2sd_reg_reset(i2sd_t *d)
{
    memset(d->reg, 0, sizeof(d->reg));
    d->reg[40] = 0x02;
    d->reg[61] = 0x30;
    d->reg[62] = 0x30;
}

static int i2sd_cerca(rs_parte_t *pt, int ind7)
{
    i2sd_t *d = pt->st;
    return d->modello == 3 && ind7 == d->ind;
}

static int i2sd_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    i2sd_t *d = pt->st;
    if (!lett)
    {
        d->nb = 0;
    }
    return 1;
}

static int i2sd_scrivi(rs_parte_t *pt, uint8_t v)
{
    i2sd_t *d = pt->st;
    if (d->nb == 0)
    {
        d->ptr = v & 0x7F;
        d->autoinc = (v >> 7) & 1;
        d->nb = 1;
        return 1;
    }
    if (d->reg[0] == 0)
    {
        if (d->ptr == 1 && (v & 0x10))
        {
            i2sd_reg_reset(d);
        }
        else
        {
            d->reg[d->ptr] = v;
        }
    }
    if (d->autoinc)
    {
        d->ptr = (d->ptr + 1) & 0x7F;
    }
    return 1;
}

static uint8_t i2sd_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    i2sd_t *d = pt->st;
    uint8_t v = d->reg[0] == 0 ? d->reg[d->ptr] : 0;
    if (d->autoinc)
    {
        d->ptr = (d->ptr + 1) & 0x7F;
    }
    return v;
}

static void i2sd_imposta(rs_parte_t *pt, int k, int v)
{
    if (k == 0)
    {
        pt->opz = (uint32_t)v;
        i2sd_t *d = pt->st;
        d->lj = (v >> 4) & 1;
    }
}

static void i2sd_azzera(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    d->lr_prec = rs_livello_slot(pt, 2) == 1;
    d->acc = 0;
    d->nbit = 0;
    d->t_frame = 0;
    d->periodo = 0;
    d->nperiodi = 0;
    d->frame_tot = 0;
    d->wr = 0;
    d->rd = 0;
    d->mv[0] = 0;
    d->mv[1] = 0;
    d->picco[0] = 0;
    d->picco[1] = 0;
    i2sd_reg_reset(d);
}

static int i2sd_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    i2sd_t *d = pt->st;
    if (max < 64)
    {
        return 0;
    }
    memset(buf, 0, 64);
    int64_t ora = rs_ora(pt->rs);
    int attivo = d->t_frame > 0 && ora - d->t_frame < (int64_t)pt->rs->freq / 20;
    int hz = attivo && d->periodo > 0 ? i2s_frequenza(pt->rs->freq / d->periodo) : 0;
    scrivi32(buf, hz);
    scrivi32(buf + 4, attivo ? d->bit_slot : 0);
    scrivi32(buf + 8, (int32_t)d->frame_tot);
    scrivi32(buf + 12, attivo ? d->mv[0] : 0);
    scrivi32(buf + 16, attivo ? d->mv[1] : 0);
    scrivi32(buf + 20, d->picco[0]);
    scrivi32(buf + 24, d->picco[1]);
    int st = (i2sd_spento(pt) ? 1 : 0) | (attivo ? 2 : 0) | (i2sd_formato_lj(pt) ? 4 : 0);
    scrivi32(buf + 28, st);
    scrivi32(buf + 32, d->reg[61]);
    scrivi32(buf + 36, d->reg[62]);
    scrivi32(buf + 40, d->reg[3]);
    scrivi32(buf + 44, d->reg[2]);
    scrivi32(buf + 48, d->reg[40]);
    scrivi32(buf + 52, (int32_t)i2sd_vpicco(pt));
    d->picco[0] = d->picco[0] * 3 / 4;
    d->picco[1] = d->picco[1] * 3 / 4;
    return 64;
}

static int i2sd_audio(rs_parte_t *pt, int16_t *dst, int max)
{
    i2sd_t *d = pt->st;
    int n = 0;
    while (d->rd != d->wr && n < max)
    {
        dst[n * 2] = d->ring[d->rd * 2];
        dst[n * 2 + 1] = d->ring[d->rd * 2 + 1];
        d->rd = (d->rd + 1) % I2S_RING;
        n++;
    }
    return n;
}

static void i2sd_libera(rs_parte_t *pt)
{
    i2sd_t *d = pt->st;
    free(d->ring);
    d->ring = NULL;
}

typedef struct i2sa_t
{
    int modello;
    int lj;
    int lato;
    int fonte[2];
    int fondo;
    int lr_prec;
    int pos;
    int32_t parola;
    int canale;
    double media[2];
    int picco[2];
    int64_t t_frame;
    double periodo;
    int64_t t_scki;
    int bck;
    int lr_lat;
    int64_t t_salita;
    int avviato[2];
} i2sa_t;

static int32_t i2sa_campione(rs_parte_t *pt, int c)
{
    i2sa_t *a = pt->st;
    int mv = 0;
    int ok = a->fonte[c] >= 0 && rs_fonte_mv(pt->rs, a->fonte[c], &mv);
    if (!ok)
    {
        a->media[c] = 0;
        return 0;
    }
    if (!a->avviato[c])
    {
        a->media[c] = mv;
        a->avviato[c] = 1;
    }
    a->media[c] += (mv - a->media[c]) * 0.0005;
    double s = (mv - a->media[c]) / (double)(a->fondo > 0 ? a->fondo : 1000);
    if (s > 1)
    {
        s = 1;
    }
    if (s < -1)
    {
        s = -1;
    }
    int pk = (int)(fabs(s) * 1000);
    if (pk > a->picco[c])
    {
        a->picco[c] = pk;
    }
    return satura24(s * 8388607.0);
}

static int i2sa_clock_ok(rs_parte_t *pt)
{
    i2sa_t *a = pt->st;
    if (a->modello != 0 || pt->pin[3] < 0)
    {
        return 1;
    }
    return a->t_scki > 0 && rs_ora(pt->rs) - a->t_scki < rs_us(pt->rs, 100);
}

static void i2sa_parola(rs_parte_t *pt, int lr)
{
    i2sa_t *a = pt->st;
    int c = a->lj ? (lr ? 0 : 1) : (lr ? 1 : 0);
    a->canale = c;
    if (c == 0)
    {
        int64_t ora = rs_ora(pt->rs);
        if (a->t_frame > 0)
        {
            double p = (double)(ora - a->t_frame);
            a->periodo = a->periodo <= 0 ? p : a->periodo + (p - a->periodo) / 32.0;
        }
        a->t_frame = ora;
    }
    a->parola = i2sa_clock_ok(pt) ? i2sa_campione(pt, a->modello == 1 ? 0 : c) : 0;
    a->pos = 0;
    a->lr_prec = lr;
}

static void i2sa_bit(rs_parte_t *pt)
{
    i2sa_t *a = pt->st;
    int mio = a->modello != 1 || a->canale == a->lato;
    if (!mio)
    {
        rs_guida(pt, 2, -1);
    }
    else if (a->pos >= 0 && a->pos < 24)
    {
        rs_guida(pt, 2, (a->parola >> (23 - a->pos)) & 1);
    }
    else
    {
        rs_guida(pt, 2, a->modello == 1 ? -1 : 0);
    }
    a->pos++;
}

static void i2sa_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    i2sa_t *a = pt->st;
    if (slot == 3)
    {
        a->t_scki = rs_ora(pt->rs);
        return;
    }
    if (slot == 1)
    {
        int lr = lv == 1;
        if (a->lj && lr != a->lr_prec)
        {
            i2sa_parola(pt, lr);
            i2sa_bit(pt);
        }
        else if (!a->lj && a->bck && a->t_salita == rs_ora(pt->rs))
        {
            a->lr_lat = lr;
        }
        return;
    }
    if (slot != 0)
    {
        return;
    }
    int alto = lv == 1;
    if (alto == a->bck)
    {
        return;
    }
    a->bck = alto;
    if (alto)
    {
        a->lr_lat = rs_livello_slot(pt, 1) == 1;
        a->t_salita = rs_ora(pt->rs);
        return;
    }
    if (!a->lj && a->lr_lat != a->lr_prec)
    {
        i2sa_parola(pt, a->lr_lat);
    }
    i2sa_bit(pt);
}

static void i2sa_imposta(rs_parte_t *pt, int k, int v)
{
    i2sa_t *a = pt->st;
    if (k == 0 || k == 1)
    {
        a->fonte[k] = v;
    }
    else if (k == 2)
    {
        a->fondo = v;
    }
}

static void i2sa_azzera(rs_parte_t *pt)
{
    i2sa_t *a = pt->st;
    a->lr_prec = rs_livello_slot(pt, 1) == 1;
    a->lr_lat = a->lr_prec;
    a->bck = rs_livello_slot(pt, 0) == 1;
    a->pos = 99;
    a->t_frame = 0;
    a->periodo = 0;
    a->t_scki = 0;
    a->media[0] = 0;
    a->media[1] = 0;
    a->avviato[0] = 0;
    a->avviato[1] = 0;
    rs_guida(pt, 2, a->modello == 1 ? -1 : 0);
}

static int i2sa_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    i2sa_t *a = pt->st;
    if (max < 32)
    {
        return 0;
    }
    memset(buf, 0, 32);
    int64_t ora = rs_ora(pt->rs);
    int attivo = a->t_frame > 0 && ora - a->t_frame < (int64_t)pt->rs->freq / 20;
    scrivi32(buf, attivo && a->periodo > 0 ? i2s_frequenza(pt->rs->freq / a->periodo) : 0);
    scrivi32(buf + 4, a->picco[0]);
    scrivi32(buf + 8, a->picco[1]);
    scrivi32(buf + 12, (attivo ? 1 : 0) | (i2sa_clock_ok(pt) ? 2 : 0));
    a->picco[0] = a->picco[0] * 3 / 4;
    a->picco[1] = a->picco[1] * 3 / 4;
    return 32;
}

#define OSC_N 8192

typedef struct osc_t
{
    int fonte[2];
    int64_t intervallo;
    int ns;
    int corsa;
    int32_t *buf[2];
    int wr;
    int pieni;
} osc_t;

static int osc_valore(rs_parte_t *pt, int c)
{
    osc_t *o = pt->st;
    int mv;
    if (o->fonte[c] >= 0)
    {
        if (rs_fonte_mv(pt->rs, o->fonte[c], &mv))
        {
            return mv;
        }
        return 0;
    }
    if (pt->pin[c] >= 0)
    {
        return rs_pin_mv(pt->rs, pt->pin[c]);
    }
    return 0;
}

static avr_cycle_count_t osc_cb(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    rs_parte_t *pt = param;
    osc_t *o = pt->st;
    if (!o->corsa)
    {
        return 0;
    }
    for (int c = 0; c < 2; c++)
    {
        o->buf[c][o->wr] = osc_valore(pt, c);
    }
    o->wr = (o->wr + 1) % OSC_N;
    if (o->pieni < OSC_N)
    {
        o->pieni++;
    }
    return when + (avr_cycle_count_t)o->intervallo;
}

static void osc_riparti(rs_parte_t *pt)
{
    osc_t *o = pt->st;
    rs_timer_annulla(pt->rs, osc_cb, pt);
    if (o->corsa)
    {
        rs_timer_registra(pt->rs, o->intervallo, osc_cb, pt);
    }
}

static void osc_imposta(rs_parte_t *pt, int k, int v)
{
    osc_t *o = pt->st;
    if (k == 0 || k == 1)
    {
        o->fonte[k] = v;
    }
    else if (k == 2)
    {
        int64_t n = (int64_t)((double)v * pt->rs->freq / 1e9 + 0.5);
        if (n < 1)
        {
            n = 1;
        }
        o->ns = v;
        if (n != o->intervallo)
        {
            o->intervallo = n;
            o->pieni = 0;
            osc_riparti(pt);
        }
    }
    else if (k == 3)
    {
        o->corsa = v ? 1 : 0;
        osc_riparti(pt);
    }
}

static void osc_azzera(rs_parte_t *pt)
{
    osc_t *o = pt->st;
    o->wr = 0;
    o->pieni = 0;
    osc_riparti(pt);
}

static int osc_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    osc_t *o = pt->st;
    int serve = 16 + OSC_N * 8;
    if (max < serve)
    {
        return 0;
    }
    scrivi32(buf, OSC_N);
    scrivi32(buf + 4, o->pieni);
    scrivi32(buf + 8, (int32_t)((double)o->intervallo * 1e9 / pt->rs->freq + 0.5));
    scrivi32(buf + 12, o->corsa);
    for (int c = 0; c < 2; c++)
    {
        int32_t *d = (int32_t *)(buf + 16 + c * OSC_N * 4);
        int primo = o->wr;
        memcpy(d, o->buf[c] + primo, (size_t)(OSC_N - primo) * 4);
        memcpy(d + (OSC_N - primo), o->buf[c], (size_t)primo * 4);
    }
    return serve;
}

static void osc_libera(rs_parte_t *pt)
{
    osc_t *o = pt->st;
    rs_timer_annulla(pt->rs, osc_cb, pt);
    free(o->buf[0]);
    free(o->buf[1]);
    o->buf[0] = NULL;
    o->buf[1] = NULL;
}

#define MIC_RING (48000 * 4)

typedef struct mic_t
{
    int16_t *ring;
    int64_t scritti;
    int64_t base_pos;
    int64_t base_t;
    int fs;
    int ampiezza;
    int offset;
    int picco;
    int vuoti;
    int ritardo_ms;
} mic_t;

static int mic_mv(rs_parte_t *pt)
{
    mic_t *m = pt->st;
    if (m->scritti <= 0 || m->fs <= 0)
    {
        return m->offset;
    }
    int64_t ora = rs_ora(pt->rs);
    if (m->base_t < 0)
    {
        m->base_t = ora;
        m->base_pos = m->scritti - m->fs / 20;
        if (m->base_pos < 0)
        {
            m->base_pos = 0;
        }
    }
    int64_t pos = m->base_pos + (int64_t)((double)(ora - m->base_t) * m->fs / pt->rs->freq);
    if (pos >= m->scritti)
    {
        pos = m->scritti - 1;
        m->base_pos = pos;
        m->base_t = ora;
        m->vuoti++;
    }
    if (pos < m->scritti - m->fs / 4)
    {
        pos = m->scritti - m->fs / 20;
        m->base_pos = pos;
        m->base_t = ora;
    }
    if (pos < 0)
    {
        pos = 0;
    }
    m->ritardo_ms = (int)((m->scritti - pos) * 1000 / m->fs);
    int s = m->ring[pos % MIC_RING];
    return m->offset + (int)((int64_t)s * m->ampiezza / 32768);
}

static int mic_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p == -1000 || (p >= 0 && p == pt->pin[0]))
    {
        *mv = mic_mv(pt);
        return 1;
    }
    return 0;
}

static void mic_carica(rs_parte_t *pt, const uint8_t *buf, int n)
{
    mic_t *m = pt->st;
    const int16_t *s = (const int16_t *)buf;
    int ns = n / 2;
    for (int k = 0; k < ns; k++)
    {
        m->ring[m->scritti % MIC_RING] = s[k];
        m->scritti++;
        int a = s[k] < 0 ? -s[k] : s[k];
        a = a * 1000 / 32768;
        if (a > m->picco)
        {
            m->picco = a;
        }
    }
}

static void mic_imposta(rs_parte_t *pt, int k, int v)
{
    mic_t *m = pt->st;
    switch (k)
    {
        case 0:
            m->fs = v;
            break;
        case 1:
            m->ampiezza = v;
            break;
        case 2:
            m->offset = v;
            break;
        case 3:
            m->scritti = 0;
            m->base_t = -1;
            break;
    }
}

static void mic_azzera(rs_parte_t *pt)
{
    mic_t *m = pt->st;
    m->base_t = -1;
    m->vuoti = 0;
}

static int mic_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    mic_t *m = pt->st;
    if (max < 24)
    {
        return 0;
    }
    memset(buf, 0, 24);
    scrivi32(buf, (int32_t)(m->scritti & 0x7FFFFFFF));
    scrivi32(buf + 4, m->picco);
    scrivi32(buf + 8, m->vuoti);
    scrivi32(buf + 12, m->ritardo_ms);
    scrivi32(buf + 16, mic_mv(pt));
    m->picco = m->picco * 3 / 4;
    return 24;
}

static void mic_libera(rs_parte_t *pt)
{
    mic_t *m = pt->st;
    free(m->ring);
    m->ring = NULL;
}

typedef int (*rs_audio_fn)(rs_parte_t *pt, int16_t *dst, int max);

int rs_parti_crea_tipo2(rs_parte_t *pt)
{
    switch (pt->tipo)
    {
        case 14:
        {
            nau_t *n = calloc(1, sizeof(nau_t));
            pt->st = n;
            n->fonte[0] = -1;
            n->fonte[1] = -1;
            pt->i2c_cerca = nau_cerca;
            pt->i2c_start = nau_start;
            pt->i2c_scrivi = nau_scrivi;
            pt->i2c_leggi = nau_leggi;
            pt->imposta = nau_imposta;
            pt->dati = nau_dati;
            pt->azzera = nau_azzera;
            pt->libera = nau_libera;
            nau_reset(pt);
            return 1;
        }
        case 15:
        {
            hx_t *h = calloc(1, sizeof(hx_t));
            pt->st = h;
            h->fonte[0] = -1;
            h->fonte[1] = -1;
            h->veloce = pt->opz & 1;
            pt->pin_cambia = hx_pin;
            pt->imposta = hx_imposta;
            pt->dati = hx_dati;
            pt->azzera = hx_azzera;
            pt->libera = hx_libera;
            rs_ascolta(pt, 1);
            hx_azzera(pt);
            return 1;
        }
        case 16:
        {
            mux_t *m = calloc(1, sizeof(mux_t));
            pt->st = m;
            for (int k = 0; k < 16; k++)
            {
                m->fonte[k] = -1;
            }
            pt->analogico = mux_analogico;
            pt->imposta = mux_imposta;
            pt->dati = mux_dati;
            return 1;
        }
        case 17:
            pt->st = calloc(1, 4);
            if (pt->opz == 0)
            {
                pt->opz = 2000;
            }
            if (pt->val == 0)
            {
                pt->val = 5000;
            }
            pt->analogico = dac08_analogico;
            pt->imposta = dac08_imposta;
            pt->dati = dac08_dati;
            return 1;
        case 18:
        {
            mcp_t *m = calloc(1, sizeof(mcp_t));
            pt->st = m;
            m->ind = 0x60 | (pt->opz & 7);
            pt->i2c_cerca = mcp_cerca;
            pt->i2c_start = mcp_start;
            pt->i2c_scrivi = mcp_scrivi;
            pt->i2c_leggi = mcp_leggi;
            pt->pin_cambia = mcp_pin;
            pt->analogico = mcp_analogico;
            pt->imposta = mcp_imposta;
            pt->dati = mcp_dati;
            pt->azzera = mcp_azzera;
            pt->libera = mcp_libera;
            rs_ascolta(pt, 2);
            mcp_azzera(pt);
            return 1;
        }
        case 19:
        {
            ad_t *a = calloc(1, sizeof(ad_t));
            pt->st = a;
            a->ind = pt->opz & 0x7F;
            pt->i2c_cerca = ad_cerca;
            pt->i2c_start = ad_start;
            pt->i2c_scrivi = ad_scrivi;
            pt->i2c_leggi = ad_leggi;
            pt->pin_cambia = ad_pin;
            pt->analogico = ad_analogico;
            pt->dati = ad_dati;
            pt->azzera = ad_azzera;
            rs_ascolta(pt, 3);
            ad_azzera(pt);
            return 1;
        }
        case 20:
        {
            i2sd_t *d = calloc(1, sizeof(i2sd_t));
            pt->st = d;
            d->modello = pt->opz & 0x0F;
            d->lj = (pt->opz >> 4) & 1;
            d->ind = (pt->opz >> 16) & 0x7F;
            d->ring = calloc(I2S_RING * 2, sizeof(int16_t));
            pt->pin_cambia = i2sd_pin;
            pt->analogico = i2sd_analogico;
            pt->imposta = i2sd_imposta;
            pt->dati = i2sd_dati;
            pt->azzera = i2sd_azzera;
            pt->libera = i2sd_libera;
            if (d->modello == 3)
            {
                pt->i2c_cerca = i2sd_cerca;
                pt->i2c_start = i2sd_start;
                pt->i2c_scrivi = i2sd_scrivi;
                pt->i2c_leggi = i2sd_leggi;
            }
            rs_ascolta(pt, 0);
            i2sd_azzera(pt);
            return 1;
        }
        case 21:
        {
            i2sa_t *a = calloc(1, sizeof(i2sa_t));
            pt->st = a;
            a->modello = pt->opz & 0x0F;
            a->lj = (pt->opz >> 4) & 1;
            a->lato = (pt->opz >> 5) & 1;
            a->fonte[0] = -1;
            a->fonte[1] = -1;
            a->fondo = (int)pt->val > 0 ? (int)pt->val : 1000;
            pt->pin_cambia = i2sa_pin;
            pt->imposta = i2sa_imposta;
            pt->dati = i2sa_dati;
            pt->azzera = i2sa_azzera;
            rs_ascolta(pt, 0);
            rs_ascolta(pt, 1);
            if (a->modello == 0)
            {
                rs_ascolta(pt, 3);
            }
            i2sa_azzera(pt);
            return 1;
        }
        case 22:
        {
            osc_t *o = calloc(1, sizeof(osc_t));
            pt->st = o;
            o->fonte[0] = -1;
            o->fonte[1] = -1;
            o->intervallo = 100;
            o->corsa = 1;
            o->buf[0] = calloc(OSC_N, sizeof(int32_t));
            o->buf[1] = calloc(OSC_N, sizeof(int32_t));
            pt->imposta = osc_imposta;
            pt->dati = osc_dati;
            pt->azzera = osc_azzera;
            pt->libera = osc_libera;
            osc_azzera(pt);
            return 1;
        }
        case 23:
        {
            mic_t *m = calloc(1, sizeof(mic_t));
            pt->st = m;
            m->ring = calloc(MIC_RING, sizeof(int16_t));
            m->fs = 44100;
            m->ampiezza = 1000;
            m->offset = pt->rs->vcc / 2;
            m->base_t = -1;
            pt->analogico = mic_analogico;
            pt->carica = mic_carica;
            pt->imposta = mic_imposta;
            pt->dati = mic_dati;
            pt->azzera = mic_azzera;
            pt->libera = mic_libera;
            return 1;
        }
    }
    return 0;
}

RS_API int rs_parte_audio(void *h, int id, int16_t *dst, int max)
{
    rs_parte_t *pt = rs_trova_parte_ext((rs_t *)h, id);
    if (!pt || pt->tipo != 20 || !pt->st)
    {
        return 0;
    }
    return i2sd_audio(pt, dst, max);
}
