#include "rs_int.h"
#include "rs_font.h"

#include <math.h>
void rs_tft_crea(rs_parte_t *pt);
int rs_parti_crea_tipo2(rs_parte_t *pt);
int rs_fonte_mv(rs_t *rs, int codice, int *mv);
void *rs_trova_parte_ext(rs_t *rs, int id);

typedef struct p595_t
{
    uint8_t sr;
    uint8_t out;
    int ck;
    int rck;
} p595_t;

static void p595_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    p595_t *s = pt->st;
    int clr = pt->pin[4] < 0 ? 1 : rs_livello_slot(pt, 4) == 1;
    if (!clr)
    {
        s->sr = 0;
    }
    if (slot == 1)
    {
        if (lv == 1 && s->ck != 1 && clr)
        {
            s->sr = (uint8_t)((s->sr << 1) | (rs_livello_slot(pt, 0) == 1 ? 1 : 0));
        }
        s->ck = lv;
    }
    if (slot == 2)
    {
        if (lv == 1 && s->rck != 1)
        {
            s->out = s->sr;
        }
        s->rck = lv;
    }
}

static int p595_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    p595_t *s = pt->st;
    if (max < 1)
    {
        return 0;
    }
    int oe = pt->pin[3] < 0 ? 0 : rs_livello_slot(pt, 3);
    buf[0] = oe == 1 ? 0 : s->out;
    return 1;
}

static void p595_azzera(rs_parte_t *pt)
{
    p595_t *s = pt->st;
    memset(s, 0, sizeof(*s));
    s->ck = rs_livello_slot(pt, 1);
    s->rck = rs_livello_slot(pt, 2);
}

typedef struct hd_t
{
    int colonne;
    int righe;
    uint8_t ddram[128];
    uint8_t cgram[64];
    int ac;
    int cg;
    int id;
    int sh;
    int on;
    int cursore;
    int lampeggio;
    int otto;
    int due_righe;
    int shift;
    int meta;
    uint8_t nib;
    int luce;
    int e;
    int bus_rs;
    uint8_t pcf;
    int ind;
} hd_t;

static void hd_reset(hd_t *h)
{
    memset(h->ddram, 0x20, sizeof(h->ddram));
    h->ac = 0;
    h->cg = 0;
    h->id = 1;
    h->sh = 0;
    h->on = 0;
    h->cursore = 0;
    h->lampeggio = 0;
    h->otto = 1;
    h->due_righe = 0;
    h->shift = 0;
    h->meta = 0;
}

static void hd_comando(hd_t *h, uint8_t v)
{
    if (v & 0x80)
    {
        h->ac = v & 0x7F;
        h->cg = 0;
    }
    else if (v & 0x40)
    {
        h->ac = v & 0x3F;
        h->cg = 1;
    }
    else if (v & 0x20)
    {
        h->otto = (v >> 4) & 1;
        h->due_righe = (v >> 3) & 1;
        h->meta = 0;
    }
    else if (v & 0x10)
    {
        if (v & 0x08)
        {
            h->shift += (v & 0x04) ? -1 : 1;
        }
        else
        {
            h->ac += (v & 0x04) ? 1 : -1;
        }
    }
    else if (v & 0x08)
    {
        h->on = (v >> 2) & 1;
        h->cursore = (v >> 1) & 1;
        h->lampeggio = v & 1;
    }
    else if (v & 0x04)
    {
        h->id = (v >> 1) & 1;
        h->sh = v & 1;
    }
    else if (v & 0x02)
    {
        h->ac = 0;
        h->cg = 0;
        h->shift = 0;
    }
    else if (v & 0x01)
    {
        memset(h->ddram, 0x20, sizeof(h->ddram));
        h->ac = 0;
        h->cg = 0;
        h->id = 1;
        h->shift = 0;
    }
}

static void hd_dato(hd_t *h, uint8_t v)
{
    if (h->cg)
    {
        h->cgram[h->ac & 63] = v & 0x1F;
        h->ac = (h->ac + (h->id ? 1 : -1)) & 63;
        return;
    }
    h->ddram[h->ac & 0x7F] = v;
    h->ac += h->id ? 1 : -1;
    if (h->ac == 0x28)
    {
        h->ac = 0x40;
    }
    else if (h->ac == 0x68)
    {
        h->ac = 0x00;
    }
    else if (h->ac < 0)
    {
        h->ac = 0x67;
    }
    else if (h->ac == 0x3F)
    {
        h->ac = 0x27;
    }
    if (h->sh)
    {
        h->shift += h->id ? 1 : -1;
    }
}

static void hd_byte(hd_t *h, int rsel, uint8_t v)
{
    if (rsel)
    {
        hd_dato(h, v);
    }
    else
    {
        hd_comando(h, v);
    }
}

static void hd_nibble(hd_t *h, int rsel, uint8_t alto)
{
    if (h->otto)
    {
        hd_byte(h, rsel, (uint8_t)(alto << 4));
        return;
    }
    if (!h->meta)
    {
        h->nib = alto;
        h->meta = 1;
        return;
    }
    h->meta = 0;
    hd_byte(h, rsel, (uint8_t)((h->nib << 4) | alto));
}

static int hd_indirizzo(hd_t *h, int r, int c)
{
    int base = (r & 1) ? 0x40 : 0x00;
    if (r >= 2)
    {
        base += h->colonne;
    }
    int a = c + h->shift;
    a %= 40;
    if (a < 0)
    {
        a += 40;
    }
    return base + a;
}

static int hd_dati(hd_t *h, uint8_t *buf, int max)
{
    int n = 8 + h->colonne * h->righe * 8;
    if (max < n)
    {
        return 0;
    }
    memset(buf, 0, 8);
    buf[0] = 1;
    buf[2] = (uint8_t)h->on;
    buf[3] = (uint8_t)h->cursore;
    buf[4] = (uint8_t)h->lampeggio;
    buf[5] = 255;
    buf[6] = 255;
    buf[7] = (uint8_t)h->luce;
    for (int r = 0; r < h->righe; r++)
    {
        for (int c = 0; c < h->colonne; c++)
        {
            int a = hd_indirizzo(h, r, c);
            uint8_t ch = h->ddram[a & 0x7F];
            uint8_t *d = buf + 8 + (r * h->colonne + c) * 8;
            for (int y = 0; y < 8; y++)
            {
                if (ch < 16)
                {
                    d[y] = h->cgram[((ch & 7) * 8 + y) & 63];
                }
                else
                {
                    d[y] = rs_font_hd44780[ch][y];
                }
            }
            if (!h->cg && a == (h->ac & 0x7F))
            {
                buf[5] = (uint8_t)c;
                buf[6] = (uint8_t)r;
            }
        }
    }
    return n;
}

static void lcdp_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    hd_t *h = pt->st;
    if (slot != 2)
    {
        return;
    }
    int prec = h->e;
    h->e = lv;
    if (!(prec == 1 && lv == 0))
    {
        return;
    }
    if (pt->pin[1] >= 0 && rs_livello_slot(pt, 1) == 1)
    {
        return;
    }
    int rsel = rs_livello_slot(pt, 0) == 1;
    uint8_t v = 0;
    for (int b = 0; b < 8; b++)
    {
        if (pt->pin[3 + b] >= 0 && rs_livello_slot(pt, 3 + b) == 1)
        {
            v |= (uint8_t)(1 << b);
        }
    }
    if (h->otto)
    {
        hd_byte(h, rsel, v);
    }
    else
    {
        hd_nibble(h, rsel, (uint8_t)(v >> 4));
    }
}

static int lcd_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    return hd_dati(pt->st, buf, max);
}

static void lcd_azzera(rs_parte_t *pt)
{
    hd_t *h = pt->st;
    hd_reset(h);
    h->e = rs_livello_slot(pt, 2);
}

static int lcdi_cerca(rs_parte_t *pt, int ind7)
{
    return ind7 == ((hd_t *)pt->st)->ind;
}

static int lcdi_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)pt;
    (void)ind7;
    (void)lett;
    return 1;
}

static int lcdi_scrivi(rs_parte_t *pt, uint8_t v)
{
    hd_t *h = pt->st;
    uint8_t prec = h->pcf;
    h->pcf = v;
    h->luce = (v >> 3) & 1;
    if ((prec & 0x04) && !(v & 0x04) && !(v & 0x02))
    {
        hd_nibble(h, v & 1, (uint8_t)(v >> 4));
    }
    return 1;
}

static uint8_t lcdi_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    return ((hd_t *)pt->st)->pcf;
}

typedef struct oled_t
{
    uint8_t ram[8][128];
    int altezza;
    int on;
    int inverso;
    int tutto;
    int modo;
    int c0;
    int c1;
    int p0;
    int p1;
    int col;
    int pag;
    int remap;
    int comrev;
    int attesa;
    uint8_t cmd;
    uint8_t arg[8];
    int narg;
    int ctrl;
    int co;
    int dc;
    int ind;
    int primo;
    int sck;
    int nbit;
    uint8_t sh;
} oled_t;

static void oled_reset(oled_t *o)
{
    memset(o->ram, 0, sizeof(o->ram));
    o->on = 0;
    o->inverso = 0;
    o->tutto = 0;
    o->modo = 2;
    o->c0 = 0;
    o->c1 = 127;
    o->p0 = 0;
    o->p1 = 7;
    o->col = 0;
    o->pag = 0;
    o->remap = 0;
    o->comrev = 0;
    o->attesa = 0;
}

static int oled_argomenti(uint8_t c)
{
    switch (c)
    {
        case 0x20:
        case 0x81:
        case 0x8D:
        case 0xA8:
        case 0xD3:
        case 0xD5:
        case 0xD9:
        case 0xDA:
        case 0xDB:
            return 1;
        case 0x21:
        case 0x22:
        case 0xA3:
            return 2;
        case 0x29:
        case 0x2A:
            return 5;
        case 0x26:
        case 0x27:
            return 6;
    }
    return 0;
}

static void oled_comando(oled_t *o, uint8_t v)
{
    if (o->attesa > 0)
    {
        o->arg[o->narg++ & 7] = v;
        o->attesa--;
        if (o->attesa > 0)
        {
            return;
        }
        switch (o->cmd)
        {
            case 0x20:
                o->modo = o->arg[0] & 3;
                break;
            case 0x21:
                o->c0 = o->arg[0] & 127;
                o->c1 = o->arg[1] & 127;
                o->col = o->c0;
                break;
            case 0x22:
                o->p0 = o->arg[0] & 7;
                o->p1 = o->arg[1] & 7;
                o->pag = o->p0;
                break;
        }
        return;
    }
    o->cmd = v;
    o->narg = 0;
    o->attesa = oled_argomenti(v);
    if (o->attesa)
    {
        return;
    }
    if (v == 0xAE)
    {
        o->on = 0;
    }
    else if (v == 0xAF)
    {
        o->on = 1;
    }
    else if (v == 0xA6)
    {
        o->inverso = 0;
    }
    else if (v == 0xA7)
    {
        o->inverso = 1;
    }
    else if (v == 0xA4)
    {
        o->tutto = 0;
    }
    else if (v == 0xA5)
    {
        o->tutto = 1;
    }
    else if (v == 0xA0)
    {
        o->remap = 0;
    }
    else if (v == 0xA1)
    {
        o->remap = 1;
    }
    else if (v == 0xC0)
    {
        o->comrev = 0;
    }
    else if (v == 0xC8)
    {
        o->comrev = 1;
    }
    else if (v >= 0xB0 && v <= 0xB7)
    {
        o->pag = v & 7;
    }
    else if (v <= 0x0F)
    {
        o->col = (o->col & 0xF0) | v;
    }
    else if (v >= 0x10 && v <= 0x1F)
    {
        o->col = (o->col & 0x0F) | ((v & 0x0F) << 4);
    }
}

static void oled_dato(oled_t *o, uint8_t v)
{
    o->ram[o->pag & 7][o->col & 127] = v;
    if (o->modo == 0)
    {
        o->col++;
        if (o->col > o->c1)
        {
            o->col = o->c0;
            o->pag++;
            if (o->pag > o->p1)
            {
                o->pag = o->p0;
            }
        }
    }
    else if (o->modo == 1)
    {
        o->pag++;
        if (o->pag > o->p1)
        {
            o->pag = o->p0;
            o->col++;
            if (o->col > o->c1)
            {
                o->col = o->c0;
            }
        }
    }
    else
    {
        o->col = (o->col + 1) & 127;
    }
}

static int oled_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    oled_t *o = pt->st;
    int h = o->altezza;
    int n = 8 + 128 * h;
    if (max < n)
    {
        return 0;
    }
    memset(buf, 0, 8);
    buf[0] = (uint8_t)o->on;
    buf[1] = (uint8_t)o->inverso;
    buf[4] = (uint8_t)o->tutto;
    for (int y = 0; y < h; y++)
    {
        int r = o->comrev ? y : (h - 1 - y);
        for (int x = 0; x < 128; x++)
        {
            int c = o->remap ? x : 127 - x;
            buf[8 + y * 128 + x] = (o->ram[(r >> 3) & 7][c] >> (r & 7)) & 1;
        }
    }
    return n;
}

static int oledi_cerca(rs_parte_t *pt, int ind7)
{
    return ind7 == ((oled_t *)pt->st)->ind;
}

static int oledi_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    (void)lett;
    oled_t *o = pt->st;
    o->primo = 1;
    o->ctrl = 1;
    return 1;
}

static int oledi_scrivi(rs_parte_t *pt, uint8_t v)
{
    oled_t *o = pt->st;
    if (o->ctrl)
    {
        o->co = (v >> 7) & 1;
        o->dc = (v >> 6) & 1;
        o->ctrl = 0;
        return 1;
    }
    if (o->dc)
    {
        oled_dato(o, v);
    }
    else
    {
        oled_comando(o, v);
    }
    if (o->co)
    {
        o->ctrl = 1;
    }
    return 1;
}

static uint8_t oledi_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    return ((oled_t *)pt->st)->on ? 0x00 : 0x40;
}

static int oleds_cs(rs_parte_t *pt)
{
    return pt->pin[1] < 0 || rs_livello_slot(pt, 1) == 0;
}

static int oleds_byte(rs_parte_t *pt, uint8_t v)
{
    oled_t *o = pt->st;
    if (!oleds_cs(pt))
    {
        return -1;
    }
    if (pt->pin[2] >= 0 && rs_livello_slot(pt, 2) == 0)
    {
        return -1;
    }
    if (rs_livello_slot(pt, 0) == 1)
    {
        oled_dato(o, v);
    }
    else
    {
        oled_comando(o, v);
    }
    return -1;
}

static void oleds_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    oled_t *o = pt->st;
    if (slot == 2 && lv == 0)
    {
        oled_reset(o);
        return;
    }
    if (slot == 1 && lv == 1)
    {
        o->nbit = 0;
        return;
    }
    if (slot != 4)
    {
        return;
    }
    int prec = o->sck;
    o->sck = lv;
    if (pt->rs->spi_attiva || !(prec == 0 && lv == 1) || !oleds_cs(pt))
    {
        return;
    }
    o->sh = (uint8_t)((o->sh << 1) | (rs_livello_slot(pt, 3) == 1 ? 1 : 0));
    if (++o->nbit == 8)
    {
        o->nbit = 0;
        oleds_byte(pt, o->sh);
    }
}

static void oled_azzera(rs_parte_t *pt)
{
    oled_t *o = pt->st;
    oled_reset(o);
    o->sck = rs_livello_slot(pt, 4);
}

static int seg_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    if (max < 1)
    {
        return 0;
    }
    int anodo = pt->opz & 1;
    int com = pt->pin[8] < 0 ? (anodo ? 1 : 0) : rs_livello_slot(pt, 8);
    uint8_t m = 0;
    for (int k = 0; k < 8; k++)
    {
        if (pt->pin[k] < 0)
        {
            continue;
        }
        int l = rs_livello_slot(pt, k);
        if (anodo ? (com == 1 && l == 0) : (com == 0 && l == 1))
        {
            m |= (uint8_t)(1 << k);
        }
    }
    buf[0] = m;
    return 1;
}

typedef struct gen_t
{
    double periodo;
    int64_t t0;
    int forma;
    int vpp;
    int offset;
    int duty;
    int livello;
    int attivo;
    int64_t passo;
} gen_t;

static int gen_mv_a(rs_parte_t *pt, int64_t ora)
{
    gen_t *g = pt->st;
    if (!g->attivo || g->periodo <= 0)
    {
        return g->offset - g->vpp / 2;
    }
    double f = fmod((double)(ora - g->t0), g->periodo) / g->periodo;
    if (f < 0)
    {
        f += 1;
    }
    double u;
    switch (g->forma)
    {
        case 1:
            u = sin(2 * 3.14159265358979 * f) / 2;
            break;
        case 2:
            u = f < 0.5 ? f * 2 - 0.5 : 1.5 - f * 2;
            break;
        case 3:
            u = f - 0.5;
            break;
        default:
            u = f < g->duty / 100.0 ? 0.5 : -0.5;
            break;
    }
    return g->offset + (int)(u * g->vpp + (u < 0 ? -0.5 : 0.5));
}

static int gen_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p == -1000 || (p >= 0 && p == pt->pin[0]))
    {
        *mv = gen_mv_a(pt, rs_ora(pt->rs));
        return 1;
    }
    return 0;
}

static avr_cycle_count_t gen_cb(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    rs_parte_t *pt = param;
    gen_t *g = pt->st;
    if (!g->attivo)
    {
        return 0;
    }
    int64_t ora = rs_ora(pt->rs);
    int lv = gen_mv_a(pt, ora) > pt->rs->vcc / 2;
    if (lv != g->livello)
    {
        g->livello = lv;
        rs_guida(pt, 0, lv);
    }
    if (g->forma == 0)
    {
        double f = fmod((double)(ora - g->t0), g->periodo);
        double alto = g->periodo * g->duty / 100.0;
        double resto = f < alto ? alto - f : g->periodo - f;
        int64_t d = (int64_t)(resto + 0.5);
        if (d < 1)
        {
            d = 1;
        }
        return when + (avr_cycle_count_t)d;
    }
    return when + (avr_cycle_count_t)g->passo;
}

static void gen_ricalcola(rs_parte_t *pt, int riparti)
{
    gen_t *g = pt->st;
    double f = pt->opz / 1000.0;
    rs_timer_annulla(pt->rs, gen_cb, pt);
    if (f <= 0)
    {
        g->attivo = 0;
        rs_guida(pt, 0, 0);
        return;
    }
    g->periodo = pt->rs->freq / f;
    if (g->periodo < 2)
    {
        g->periodo = 2;
    }
    g->duty = (int)pt->val;
    if (g->duty <= 0 || g->duty >= 100)
    {
        g->duty = 50;
    }
    g->passo = (int64_t)(g->periodo / 64);
    int64_t minimo = rs_us(pt->rs, 0.5);
    if (minimo < 2)
    {
        minimo = 2;
    }
    if (g->passo < minimo)
    {
        g->passo = minimo;
    }
    if (riparti)
    {
        g->t0 = rs_ora(pt->rs);
    }
    g->attivo = 1;
    g->livello = gen_mv_a(pt, rs_ora(pt->rs)) > pt->rs->vcc / 2;
    rs_guida(pt, 0, g->livello);
    rs_timer_registra(pt->rs, 1, gen_cb, pt);
}

static void gen_azzera(rs_parte_t *pt)
{
    gen_ricalcola(pt, 1);
}

static void gen_imposta(rs_parte_t *pt, int k, int v)
{
    gen_t *g = pt->st;
    switch (k)
    {
        case 0:
            g->forma = v;
            break;
        case 1:
            g->vpp = v;
            break;
        case 2:
            g->offset = v;
            break;
        case 3:
            pt->opz = (uint32_t)v;
            break;
        case 4:
            pt->val = (uint32_t)v;
            break;
    }
    gen_ricalcola(pt, 0);
}

static void gen_libera(rs_parte_t *pt)
{
    gen_t *g = pt->st;
    g->attivo = 0;
    rs_timer_annulla(pt->rs, gen_cb, pt);
}

typedef struct ads_t
{
    int ind;
    uint16_t reg[4];
    int ptr;
    int nb;
    uint8_t buf[3];
    int rd;
    int mv[4];
    int fonte[4];
    int occupato;
    int allerta;
    int conta;
    int dodici;
} ads_t;

static int ads_tensione(rs_parte_t *pt, int k)
{
    ads_t *a = pt->st;
    int mv;
    if (a->fonte[k] >= 0 && rs_fonte_mv(pt->rs, a->fonte[k], &mv))
    {
        return mv;
    }
    return a->mv[k];
}

static void ads_converti(rs_parte_t *pt)
{
    ads_t *a = pt->st;
    uint16_t cfg = a->reg[1];
    int mux = (cfg >> 12) & 7;
    int pga = (cfg >> 9) & 7;
    static const int fs[8] = { 6144, 4096, 2048, 1024, 512, 256, 256, 256 };
    double v;
    switch (mux)
    {
        case 0:
            v = ads_tensione(pt, 0) - ads_tensione(pt, 1);
            break;
        case 1:
            v = ads_tensione(pt, 0) - ads_tensione(pt, 3);
            break;
        case 2:
            v = ads_tensione(pt, 1) - ads_tensione(pt, 3);
            break;
        case 3:
            v = ads_tensione(pt, 2) - ads_tensione(pt, 3);
            break;
        default:
            v = ads_tensione(pt, mux - 4);
            break;
    }
    double r = v / fs[pga] * 32768.0;
    if (r > 32767)
    {
        r = 32767;
    }
    if (r < -32768)
    {
        r = -32768;
    }
    int16_t c = (int16_t)(r < 0 ? r - 0.5 : r + 0.5);
    if (a->dodici)
    {
        c = (int16_t)(c & ~0x000F);
    }
    a->reg[0] = (uint16_t)c;
    int que = cfg & 3;
    int pol = (cfg >> 3) & 1;
    if (que != 3)
    {
        int16_t lo = (int16_t)a->reg[2];
        int16_t hi = (int16_t)a->reg[3];
        if ((hi & 0x8000) && !(lo & 0x8000))
        {
            rs_guida(pt, 2, pol ? 1 : 0);
            a->allerta = 1;
            return;
        }
        int lim = que == 0 ? 1 : (que == 1 ? 2 : 4);
        if (c > hi)
        {
            a->conta++;
        }
        else if (c < lo && !((cfg >> 2) & 1))
        {
            a->conta = 0;
            a->allerta = 0;
        }
        else if (!((cfg >> 2) & 1))
        {
            a->conta = 0;
        }
        if (a->conta >= lim)
        {
            a->allerta = 1;
        }
        rs_guida(pt, 2, a->allerta ? (pol ? 1 : 0) : -1);
    }
}

static int64_t ads_durata(rs_parte_t *pt)
{
    ads_t *a = pt->st;
    static const int sps[8] = { 8, 16, 32, 64, 128, 250, 475, 860 };
    static const int sps12[8] = { 128, 250, 490, 920, 1600, 2400, 3300, 3300 };
    int dr = (a->reg[1] >> 5) & 7;
    return (int64_t)((double)pt->rs->freq / (a->dodici ? sps12[dr] : sps[dr])) + rs_us(pt->rs, 25);
}

static avr_cycle_count_t ads_rilascia(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    (void)when;
    rs_parte_t *pt = param;
    ads_t *a = pt->st;
    uint16_t lo = a->reg[2];
    uint16_t hi = a->reg[3];
    if ((hi & 0x8000) && !(lo & 0x8000))
    {
        rs_guida(pt, 2, -1);
        a->allerta = 0;
    }
    return 0;
}

static avr_cycle_count_t ads_fine(avr_t *avr, avr_cycle_count_t when, void *param)
{
    rs_parte_t *pt = param;
    ads_t *a = pt->st;
    ads_converti(pt);
    if ((a->reg[3] & 0x8000) && !(a->reg[2] & 0x8000) && (a->reg[1] & 3) != 3)
    {
        rs_timer_registra(pt->rs, (avr_cycle_count_t)rs_us(pt->rs, 8), ads_rilascia, pt);
    }
    if (a->reg[1] & 0x0100)
    {
        a->occupato = 0;
        a->reg[1] |= 0x8000;
        return 0;
    }
    return when + (avr_cycle_count_t)ads_durata(pt);
}

static void ads_avvia(rs_parte_t *pt)
{
    ads_t *a = pt->st;
    rs_timer_annulla(pt->rs, ads_fine, pt);
    if (a->reg[1] & 0x0100)
    {
        if (!(a->reg[1] & 0x8000))
        {
            return;
        }
        a->reg[1] &= (uint16_t)~0x8000;
        a->occupato = 1;
    }
    rs_timer_registra(pt->rs, (avr_cycle_count_t)ads_durata(pt), ads_fine, pt);
}

static int ads_cerca(rs_parte_t *pt, int ind7)
{
    return ind7 == ((ads_t *)pt->st)->ind;
}

static int ads_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    ads_t *a = pt->st;
    a->nb = 0;
    a->rd = lett ? 0 : -1;
    return 1;
}

static int ads_scrivi(rs_parte_t *pt, uint8_t v)
{
    ads_t *a = pt->st;
    if (a->nb == 0)
    {
        a->ptr = v & 3;
        a->nb = 1;
        return 1;
    }
    a->buf[a->nb - 1] = v;
    a->nb++;
    if (a->nb == 3)
    {
        uint16_t w = (uint16_t)((a->buf[0] << 8) | a->buf[1]);
        if (a->ptr == 1)
        {
            int avvia = (w & 0x8000) != 0;
            uint16_t os = a->reg[1] & 0x8000;
            a->reg[1] = (uint16_t)((w & 0x7FFF) | os);
            if (!(w & 0x0100))
            {
                a->reg[1] |= 0x8000;
                ads_avvia(pt);
            }
            else if (avvia && !a->occupato)
            {
                a->reg[1] |= 0x8000;
                ads_avvia(pt);
            }
            else if (!a->occupato)
            {
                rs_timer_annulla(pt->rs, ads_fine, pt);
            }
        }
        else if (a->ptr >= 2)
        {
            a->reg[a->ptr] = w;
        }
        a->nb = 1;
    }
    return 1;
}

static uint8_t ads_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    ads_t *a = pt->st;
    uint16_t w = a->reg[a->ptr];
    if (a->ptr == 1 && a->occupato)
    {
        w &= (uint16_t)~0x8000;
    }
    uint8_t v = (a->rd & 1) ? (uint8_t)(w & 0xFF) : (uint8_t)(w >> 8);
    a->rd++;
    return v;
}

static void ads_imposta(rs_parte_t *pt, int k, int v)
{
    ads_t *a = pt->st;
    if (k >= 0 && k < 4)
    {
        a->mv[k] = v;
    }
    else if (k >= 4 && k < 8)
    {
        a->fonte[k - 4] = v;
    }
}

static void ads_azzera(rs_parte_t *pt)
{
    ads_t *a = pt->st;
    rs_timer_annulla(pt->rs, ads_fine, pt);
    a->reg[0] = 0;
    a->reg[1] = 0x8583;
    a->reg[2] = 0x8000;
    a->reg[3] = 0x7FFF;
    a->ptr = 0;
    a->occupato = 0;
    a->allerta = 0;
    a->conta = 0;
    rs_guida(pt, 2, -1);
}

static int ads_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    ads_t *a = pt->st;
    if (max < 32)
    {
        return 0;
    }
    memset(buf, 0, 32);
    for (int k = 0; k < 4; k++)
    {
        buf[k * 2] = (uint8_t)(a->reg[k] & 0xFF);
        buf[k * 2 + 1] = (uint8_t)(a->reg[k] >> 8);
    }
    for (int k = 0; k < 4; k++)
    {
        int32_t mv = ads_tensione(pt, k);
        memcpy(buf + 8 + k * 4, &mv, 4);
    }
    buf[24] = (uint8_t)a->occupato;
    buf[25] = (uint8_t)a->allerta;
    return 32;
}

static void ads_libera(rs_parte_t *pt)
{
    rs_timer_annulla(pt->rs, ads_fine, pt);
    rs_timer_annulla(pt->rs, ads_rilascia, pt);
}

typedef struct dac_t
{
    int ind;
    uint16_t codice;
    uint16_t ee_codice;
    int pd;
    int ee_pd;
    int nb;
    uint8_t buf[3];
    int modo;
    int rd;
    int occupato;
    int64_t fine_ee;
} dac_t;

static int dac_mv(rs_parte_t *pt)
{
    dac_t *d = pt->st;
    if (d->pd)
    {
        return 0;
    }
    return (int)((int64_t)pt->rs->vcc * d->codice / 4096);
}

static int dac_analogico(rs_parte_t *pt, int p, int *mv)
{
    if (p == -1000 || (p >= 0 && p == pt->pin[2]))
    {
        *mv = dac_mv(pt);
        return 1;
    }
    return 0;
}

static int dac_cerca(rs_parte_t *pt, int ind7)
{
    return ind7 == ((dac_t *)pt->st)->ind;
}

static int dac_start(rs_parte_t *pt, int ind7, int lett)
{
    (void)ind7;
    dac_t *d = pt->st;
    d->nb = 0;
    d->rd = lett ? 0 : -1;
    return 1;
}

static int dac_scrivi(rs_parte_t *pt, uint8_t v)
{
    dac_t *d = pt->st;
    if (d->nb == 0)
    {
        if ((v & 0xC0) == 0x00)
        {
            d->modo = 0;
            d->buf[0] = v;
            d->nb = 1;
            return 1;
        }
        d->modo = (v >> 5) & 7;
        d->buf[0] = v;
        d->nb = 1;
        return 1;
    }
    if (d->modo == 0)
    {
        d->codice = (uint16_t)(((d->buf[0] & 0x0F) << 8) | v);
        d->pd = (d->buf[0] >> 4) & 3;
        d->nb = 0;
        return 1;
    }
    d->buf[d->nb++] = v;
    if (d->nb == 3)
    {
        d->codice = (uint16_t)((d->buf[1] << 4) | (d->buf[2] >> 4));
        d->pd = (d->buf[0] >> 1) & 3;
        if (d->modo == 3)
        {
            d->ee_codice = d->codice;
            d->ee_pd = d->pd;
            d->fine_ee = rs_ora(pt->rs) + rs_us(pt->rs, 25000);
        }
        d->nb = 0;
    }
    return 1;
}

static uint8_t dac_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    dac_t *d = pt->st;
    int pronto = rs_ora(pt->rs) >= d->fine_ee;
    uint8_t r[5];
    r[0] = (uint8_t)((pronto ? 0x80 : 0) | 0x40 | (d->pd << 1));
    r[1] = (uint8_t)(d->codice >> 4);
    r[2] = (uint8_t)((d->codice & 0x0F) << 4);
    r[3] = (uint8_t)((d->ee_pd << 5) | (d->ee_codice >> 8));
    r[4] = (uint8_t)(d->ee_codice & 0xFF);
    uint8_t v = r[d->rd % 5];
    d->rd++;
    return v;
}

static void dac_imposta(rs_parte_t *pt, int k, int v)
{
    dac_t *d = pt->st;
    if (k == 0)
    {
        d->ee_codice = (uint16_t)(v & 0x0FFF);
    }
}

static void dac_azzera(rs_parte_t *pt)
{
    dac_t *d = pt->st;
    d->codice = d->ee_codice;
    d->pd = d->ee_pd;
    d->nb = 0;
    d->fine_ee = 0;
}

static int dac_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    dac_t *d = pt->st;
    if (max < 12)
    {
        return 0;
    }
    memset(buf, 0, 12);
    buf[0] = (uint8_t)(d->codice & 0xFF);
    buf[1] = (uint8_t)(d->codice >> 8);
    buf[2] = (uint8_t)(d->ee_codice & 0xFF);
    buf[3] = (uint8_t)(d->ee_codice >> 8);
    buf[4] = (uint8_t)d->pd;
    int32_t mv = dac_mv(pt);
    memcpy(buf + 8, &mv, 4);
    return 12;
}

enum
{
    OW_ATTESA,
    OW_ROM,
    OW_ROM_INVIO,
    OW_MATCH,
    OW_SEARCH,
    OW_FUNZ,
    OW_INVIO,
    OW_RICEVI,
    OW_CONV,
    OW_FUORI
};

typedef struct ds_t
{
    uint8_t rom[8];
    uint8_t sp[9];
    uint8_t ee[3];
    int temp;
    int stato;
    int64_t t_basso;
    int basso_micro;
    int nbit;
    uint8_t acc;
    uint8_t invio[9];
    int ninvio;
    int pos;
    int search_fase;
    int ricevi_n;
    uint8_t ricevi[3];
    int64_t fine_conv;
    int guido;
} ds_t;

static uint8_t ow_crc(const uint8_t *d, int n)
{
    uint8_t crc = 0;
    for (int i = 0; i < n; i++)
    {
        uint8_t b = d[i];
        for (int k = 0; k < 8; k++)
        {
            uint8_t mix = (uint8_t)((crc ^ b) & 1);
            crc >>= 1;
            if (mix)
            {
                crc ^= 0x8C;
            }
            b >>= 1;
        }
    }
    return crc;
}

static void ds_scratch(ds_t *s)
{
    int ris = 9 + ((s->ee[2] >> 5) & 3);
    int16_t raw = (int16_t)((s->temp * 16 + (s->temp >= 0 ? 500 : -500)) / 1000);
    int maschera = (1 << (12 - ris)) - 1;
    raw = (int16_t)(raw & ~maschera);
    s->sp[0] = (uint8_t)(raw & 0xFF);
    s->sp[1] = (uint8_t)((raw >> 8) & 0xFF);
    s->sp[8] = ow_crc(s->sp, 8);
}

static avr_cycle_count_t ds_rilascia(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)avr;
    (void)when;
    rs_parte_t *pt = param;
    ((ds_t *)pt->st)->guido = 0;
    rs_guida(pt, 0, -1);
    return 0;
}

static avr_cycle_count_t ds_presenza(avr_t *avr, avr_cycle_count_t when, void *param)
{
    (void)when;
    rs_parte_t *pt = param;
    ((ds_t *)pt->st)->guido = 1;
    rs_guida(pt, 0, 0);
    rs_timer_registra(pt->rs, (avr_cycle_count_t)rs_us(pt->rs, 120), ds_rilascia, pt);
    return 0;
}

static int ds_bit_da_inviare(ds_t *s, rs_t *rs)
{
    if (s->stato == OW_ROM_INVIO || s->stato == OW_INVIO)
    {
        return (s->invio[s->pos >> 3] >> (s->pos & 7)) & 1;
    }
    if (s->stato == OW_SEARCH)
    {
        int b = (s->rom[s->pos >> 3] >> (s->pos & 7)) & 1;
        if (s->search_fase == 0)
        {
            return b;
        }
        if (s->search_fase == 1)
        {
            return !b;
        }
        return -1;
    }
    if (s->stato == OW_CONV)
    {
        return rs_ora(rs) >= s->fine_conv;
    }
    return -1;
}

static void ds_byte_funzione(rs_parte_t *pt, uint8_t v)
{
    ds_t *s = pt->st;
    switch (v)
    {
        case 0x44:
        {
            static const int ms[4] = { 94, 188, 375, 750 };
            s->fine_conv = rs_ora(pt->rs) + rs_us(pt->rs, ms[(s->ee[2] >> 5) & 3] * 1000.0);
            ds_scratch(s);
            s->stato = OW_CONV;
            break;
        }
        case 0xBE:
            memcpy(s->invio, s->sp, 9);
            s->ninvio = 72;
            s->pos = 0;
            s->stato = OW_INVIO;
            break;
        case 0x4E:
            s->ricevi_n = 0;
            s->stato = OW_RICEVI;
            break;
        case 0x48:
            s->ee[0] = s->sp[2];
            s->ee[1] = s->sp[3];
            s->ee[2] = s->sp[4];
            s->stato = OW_FUORI;
            break;
        case 0xB8:
            s->sp[2] = s->ee[0];
            s->sp[3] = s->ee[1];
            s->sp[4] = s->ee[2];
            s->sp[8] = ow_crc(s->sp, 8);
            s->stato = OW_FUORI;
            break;
        case 0xB4:
            s->invio[0] = 0xFF;
            s->ninvio = 8;
            s->pos = 0;
            s->stato = OW_INVIO;
            break;
        default:
            s->stato = OW_FUORI;
            break;
    }
}

static void ds_bit_ricevuto(rs_parte_t *pt, int b)
{
    ds_t *s = pt->st;
    switch (s->stato)
    {
        case OW_ROM:
        case OW_FUNZ:
        case OW_MATCH:
        case OW_RICEVI:
            s->acc = (uint8_t)(s->acc | (b << (s->nbit & 7)));
            s->nbit++;
            if (s->stato == OW_MATCH)
            {
                int i = s->nbit - 1;
                if (((s->rom[i >> 3] >> (i & 7)) & 1) != b)
                {
                    s->stato = OW_FUORI;
                    return;
                }
                if (s->nbit == 64)
                {
                    s->stato = OW_FUNZ;
                    s->nbit = 0;
                    s->acc = 0;
                }
                return;
            }
            if ((s->nbit & 7) != 0)
            {
                return;
            }
            {
                uint8_t v = s->acc;
                s->acc = 0;
                if (s->stato == OW_ROM)
                {
                    s->nbit = 0;
                    if (v == 0x33)
                    {
                        memcpy(s->invio, s->rom, 8);
                        s->ninvio = 64;
                        s->pos = 0;
                        s->stato = OW_ROM_INVIO;
                    }
                    else if (v == 0x55)
                    {
                        s->stato = OW_MATCH;
                    }
                    else if (v == 0xCC)
                    {
                        s->stato = OW_FUNZ;
                    }
                    else if (v == 0xF0 || v == 0xEC)
                    {
                        if (v == 0xEC)
                        {
                            int16_t t = (int16_t)(s->sp[0] | (s->sp[1] << 8));
                            int th = (int8_t)s->sp[2];
                            int tl = (int8_t)s->sp[3];
                            if (!((t >> 4) >= th || (t >> 4) <= tl))
                            {
                                s->stato = OW_FUORI;
                                return;
                            }
                        }
                        s->pos = 0;
                        s->search_fase = 0;
                        s->stato = OW_SEARCH;
                    }
                    else
                    {
                        s->stato = OW_FUORI;
                    }
                }
                else if (s->stato == OW_FUNZ)
                {
                    s->nbit = 0;
                    ds_byte_funzione(pt, v);
                }
                else if (s->stato == OW_RICEVI)
                {
                    if (s->ricevi_n < 3)
                    {
                        s->sp[2 + s->ricevi_n] = v;
                    }
                    s->ricevi_n++;
                    if (s->ricevi_n >= 3)
                    {
                        s->sp[4] = (uint8_t)((s->sp[4] & 0x60) | 0x1F);
                        s->sp[8] = ow_crc(s->sp, 8);
                        s->stato = OW_FUORI;
                    }
                }
            }
            break;
        case OW_SEARCH:
            if (s->search_fase == 2)
            {
                int mio = (s->rom[s->pos >> 3] >> (s->pos & 7)) & 1;
                if (mio != b)
                {
                    s->stato = OW_FUORI;
                    return;
                }
                s->pos++;
                s->search_fase = 0;
                if (s->pos >= 64)
                {
                    s->stato = OW_FUNZ;
                    s->nbit = 0;
                    s->acc = 0;
                }
            }
            break;
        default:
            break;
    }
}

static void ds_slot_letto(rs_parte_t *pt)
{
    ds_t *s = pt->st;
    if (s->stato == OW_ROM_INVIO || s->stato == OW_INVIO)
    {
        s->pos++;
        if (s->pos >= s->ninvio)
        {
            if (s->stato == OW_ROM_INVIO)
            {
                s->stato = OW_FUNZ;
                s->nbit = 0;
                s->acc = 0;
            }
            else
            {
                s->stato = OW_FUORI;
            }
        }
    }
    else if (s->stato == OW_SEARCH && s->search_fase < 2)
    {
        s->search_fase++;
    }
}

static void ds_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)lv;
    if (slot != 0)
    {
        return;
    }
    ds_t *s = pt->st;
    rs_t *rs = pt->rs;
    int basso = micro == 0;
    if (basso == s->basso_micro)
    {
        return;
    }
    s->basso_micro = basso;
    int64_t ora = rs_ora(rs);
    if (basso)
    {
        s->t_basso = ora;
        int b = ds_bit_da_inviare(s, rs);
        if (b == 0)
        {
            s->guido = 1;
            rs_guida(pt, 0, 0);
            rs_timer_annulla(rs, ds_rilascia, pt);
            rs_timer_registra(rs, (avr_cycle_count_t)rs_us(rs, 30), ds_rilascia, pt);
        }
        return;
    }
    double us = (double)(ora - s->t_basso) * 1000000.0 / rs->freq;
    if (us >= 400)
    {
        rs_timer_annulla(rs, ds_rilascia, pt);
        rs_timer_annulla(rs, ds_presenza, pt);
        rs_guida(pt, 0, -1);
        s->stato = OW_ROM;
        s->nbit = 0;
        s->acc = 0;
        rs_timer_registra(rs, (avr_cycle_count_t)rs_us(rs, 30), ds_presenza, pt);
        return;
    }
    int b = ds_bit_da_inviare(s, rs);
    if (b >= 0)
    {
        ds_slot_letto(pt);
        return;
    }
    ds_bit_ricevuto(pt, us < 15 ? 1 : 0);
}

static void ds_imposta(rs_parte_t *pt, int k, int v)
{
    ds_t *s = pt->st;
    if (k == 0)
    {
        s->temp = v;
    }
}

static void ds_azzera(rs_parte_t *pt)
{
    ds_t *s = pt->st;
    rs_timer_annulla(pt->rs, ds_rilascia, pt);
    rs_timer_annulla(pt->rs, ds_presenza, pt);
    rs_guida(pt, 0, -1);
    s->stato = OW_ATTESA;
    s->basso_micro = 0;
    s->sp[0] = 0x50;
    s->sp[1] = 0x05;
    s->sp[2] = s->ee[0];
    s->sp[3] = s->ee[1];
    s->sp[4] = s->ee[2];
    s->sp[5] = 0xFF;
    s->sp[6] = 0x0C;
    s->sp[7] = 0x10;
    s->sp[8] = ow_crc(s->sp, 8);
}

static int ds_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    ds_t *s = pt->st;
    if (max < 24)
    {
        return 0;
    }
    memset(buf, 0, 24);
    memcpy(buf, s->rom, 8);
    memcpy(buf + 8, s->sp, 9);
    int32_t t = s->temp;
    memcpy(buf + 20, &t, 4);
    return 24;
}

static void ds_libera(rs_parte_t *pt)
{
    rs_timer_annulla(pt->rs, ds_rilascia, pt);
    rs_timer_annulla(pt->rs, ds_presenza, pt);
    rs_pullup(pt->rs, pt->pin[0], 0);
}

typedef struct ee_t
{
    uint8_t *mem;
    int dim;
    int pagina;
    int base;
    int indbyte;
    int blocchi;
    int ind;
    int nb;
    int scritto;
    int64_t occupato_fino;
    int sel;
    int mod;
} ee_t;

static int ee_cerca(rs_parte_t *pt, int ind7)
{
    ee_t *e = pt->st;
    if (e->blocchi > 1)
    {
        return (ind7 & ~(e->blocchi - 1)) == (e->base & ~(e->blocchi - 1));
    }
    return ind7 == e->base;
}

static int ee_start(rs_parte_t *pt, int ind7, int lett)
{
    ee_t *e = pt->st;
    if (rs_ora(pt->rs) < e->occupato_fino)
    {
        return 0;
    }
    e->sel = ind7 & (e->blocchi - 1);
    e->nb = lett ? -1 : 0;
    e->scritto = 0;
    return 1;
}

static int ee_scrivi(rs_parte_t *pt, uint8_t v)
{
    ee_t *e = pt->st;
    if (e->nb < e->indbyte)
    {
        if (e->indbyte == 2)
        {
            if (e->nb == 0)
            {
                e->ind = v << 8;
            }
            else
            {
                e->ind |= v;
            }
        }
        else
        {
            e->ind = (e->sel << 8) | v;
        }
        e->ind &= e->dim - 1;
        e->nb++;
        return 1;
    }
    if (pt->pin[2] >= 0 && rs_livello_slot(pt, 2) == 1)
    {
        return 0;
    }
    int pag = e->ind & ~(e->pagina - 1);
    e->mem[e->ind] = v;
    e->mod = 1;
    e->ind = pag | ((e->ind + 1) & (e->pagina - 1));
    e->scritto = 1;
    return 1;
}

static uint8_t ee_leggi(rs_parte_t *pt, int ack)
{
    (void)ack;
    ee_t *e = pt->st;
    uint8_t v = e->mem[e->ind];
    e->ind = (e->ind + 1) & (e->dim - 1);
    return v;
}

static void ee_stop(rs_parte_t *pt)
{
    ee_t *e = pt->st;
    if (e->scritto)
    {
        e->occupato_fino = rs_ora(pt->rs) + rs_us(pt->rs, 5000);
        e->scritto = 0;
    }
}

static int ee_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    ee_t *e = pt->st;
    if (max < 8)
    {
        return 0;
    }
    memset(buf, 0, 8);
    buf[0] = (uint8_t)e->mod;
    int32_t d = e->dim;
    memcpy(buf + 4, &d, 4);
    int n = e->dim;
    if (n > max - 8)
    {
        n = max - 8;
    }
    memcpy(buf + 8, e->mem, (size_t)n);
    return 8 + n;
}

static void ee_carica(rs_parte_t *pt, const uint8_t *buf, int n)
{
    ee_t *e = pt->st;
    if (n > e->dim)
    {
        n = e->dim;
    }
    memcpy(e->mem, buf, (size_t)n);
    e->mod = 0;
}

static void ee_imposta(rs_parte_t *pt, int k, int v)
{
    ee_t *e = pt->st;
    if (k == 0)
    {
        e->mod = v;
    }
}

static void ee_libera(rs_parte_t *pt)
{
    free(((ee_t *)pt->st)->mem);
}

static void ee_azzera(rs_parte_t *pt)
{
    ee_t *e = pt->st;
    e->occupato_fino = 0;
    e->nb = 0;
}

void rs_parti_crea_tipo(rs_parte_t *pt)
{
    rs_t *rs = pt->rs;
    switch (pt->tipo)
    {
        case 1:
        {
            pt->st = calloc(1, sizeof(p595_t));
            pt->pin_cambia = p595_pin;
            pt->dati = p595_dati;
            pt->azzera = p595_azzera;
            for (int s = 0; s < 5; s++)
            {
                rs_ascolta(pt, s);
            }
            p595_azzera(pt);
            break;
        }
        case 2:
        case 3:
        {
            hd_t *h = calloc(1, sizeof(hd_t));
            pt->st = h;
            h->colonne = pt->opz & 0xFF;
            h->righe = (pt->opz >> 8) & 0xFF;
            if (pt->tipo == 3)
            {
                h->ind = pt->opz & 0x7F;
                h->colonne = (pt->opz >> 8) & 0xFF;
                h->righe = (pt->opz >> 16) & 0xFF;
                pt->i2c_cerca = lcdi_cerca;
                pt->i2c_start = lcdi_start;
                pt->i2c_scrivi = lcdi_scrivi;
                pt->i2c_leggi = lcdi_leggi;
            }
            else
            {
                h->luce = 1;
                pt->pin_cambia = lcdp_pin;
                rs_ascolta(pt, 2);
            }
            if (h->colonne <= 0)
            {
                h->colonne = 16;
            }
            if (h->righe <= 0)
            {
                h->righe = 2;
            }
            pt->dati = lcd_dati;
            pt->azzera = lcd_azzera;
            lcd_azzera(pt);
            break;
        }
        case 4:
        case 5:
        {
            oled_t *o = calloc(1, sizeof(oled_t));
            pt->st = o;
            if (pt->tipo == 4)
            {
                o->ind = pt->opz & 0x7F;
                o->altezza = ((pt->opz >> 8) & 0xFF) == 32 ? 32 : 64;
                pt->i2c_cerca = oledi_cerca;
                pt->i2c_start = oledi_start;
                pt->i2c_scrivi = oledi_scrivi;
                pt->i2c_leggi = oledi_leggi;
            }
            else
            {
                o->altezza = pt->opz == 32 ? 32 : 64;
                pt->spi_byte = oleds_byte;
                pt->pin_cambia = oleds_pin;
                rs_ascolta(pt, 1);
                rs_ascolta(pt, 2);
                rs_ascolta(pt, 4);
            }
            pt->dati = oled_dati;
            pt->azzera = oled_azzera;
            oled_azzera(pt);
            break;
        }
        case 6:
            pt->st = calloc(1, 4);
            pt->dati = seg_dati;
            break;
        case 7:
        {
            gen_t *g = calloc(1, sizeof(gen_t));
            pt->st = g;
            g->vpp = rs->vcc;
            g->offset = rs->vcc / 2;
            pt->analogico = gen_analogico;
            pt->imposta = gen_imposta;
            pt->azzera = gen_azzera;
            pt->libera = gen_libera;
            gen_azzera(pt);
            break;
        }
        case 8:
        case 9:
            rs_tft_crea(pt);
            break;
        case 10:
        {
            ads_t *a = calloc(1, sizeof(ads_t));
            pt->st = a;
            a->ind = pt->opz & 0x7F;
            a->dodici = (pt->opz >> 8) & 1;
            for (int k = 0; k < 4; k++)
            {
                a->fonte[k] = -1;
            }
            pt->i2c_cerca = ads_cerca;
            pt->i2c_start = ads_start;
            pt->i2c_scrivi = ads_scrivi;
            pt->i2c_leggi = ads_leggi;
            pt->imposta = ads_imposta;
            pt->dati = ads_dati;
            pt->azzera = ads_azzera;
            pt->libera = ads_libera;
            ads_azzera(pt);
            break;
        }
        case 11:
        {
            dac_t *d = calloc(1, sizeof(dac_t));
            pt->st = d;
            d->ind = pt->opz & 0x7F;
            d->ee_codice = (uint16_t)(pt->val & 0x0FFF);
            pt->i2c_cerca = dac_cerca;
            pt->i2c_start = dac_start;
            pt->i2c_scrivi = dac_scrivi;
            pt->i2c_leggi = dac_leggi;
            pt->imposta = dac_imposta;
            pt->dati = dac_dati;
            pt->azzera = dac_azzera;
            pt->analogico = dac_analogico;
            dac_azzera(pt);
            break;
        }
        case 12:
        {
            ds_t *s = calloc(1, sizeof(ds_t));
            pt->st = s;
            s->rom[0] = 0x28;
            uint32_t ser = pt->opz ? pt->opz : (uint32_t)(0x1A2B3C + pt->id * 0x10101);
            for (int k = 0; k < 4; k++)
            {
                s->rom[1 + k] = (uint8_t)(ser >> (8 * k));
            }
            s->rom[5] = 0x00;
            s->rom[6] = 0x00;
            s->rom[7] = ow_crc(s->rom, 7);
            s->ee[0] = 0x4B;
            s->ee[1] = 0x46;
            s->ee[2] = 0x7F;
            s->temp = (int)(int32_t)pt->val;
            pt->pin_cambia = ds_pin;
            pt->imposta = ds_imposta;
            pt->dati = ds_dati;
            pt->azzera = ds_azzera;
            pt->libera = ds_libera;
            rs_ascolta(pt, 0);
            rs_pullup(rs, pt->pin[0], 1);
            ds_azzera(pt);
            break;
        }
        case 13:
        {
            ee_t *e = calloc(1, sizeof(ee_t));
            pt->st = e;
            int k = (int)(pt->opz >> 8) & 0x0F;
            static const int dim[10] = { 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768, 65536 };
            static const int pag[10] = { 8, 8, 16, 16, 16, 32, 32, 64, 64, 128 };
            if (k > 9)
            {
                k = 9;
            }
            e->dim = dim[k];
            e->pagina = pag[k];
            e->indbyte = e->dim > 2048 ? 2 : 1;
            e->blocchi = e->dim > 256 && e->dim <= 2048 ? e->dim / 256 : 1;
            e->base = pt->opz & 0x7F;
            e->mem = malloc((size_t)e->dim);
            memset(e->mem, 0xFF, (size_t)e->dim);
            pt->i2c_cerca = ee_cerca;
            pt->i2c_start = ee_start;
            pt->i2c_scrivi = ee_scrivi;
            pt->i2c_leggi = ee_leggi;
            pt->i2c_stop = ee_stop;
            pt->dati = ee_dati;
            pt->carica = ee_carica;
            pt->imposta = ee_imposta;
            pt->libera = ee_libera;
            pt->azzera = ee_azzera;
            break;
        }
        default:
            rs_parti_crea_tipo2(pt);
            break;
    }
}
