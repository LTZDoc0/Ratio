#include "rs_int.h"

typedef struct tft_modello_t
{
    int w0;
    int h0;
    int w;
    int h;
    int offx;
    int offy;
    int flipx;
    int flipy;
    int bgr;
    int inv;
    uint8_t id04[4];
    uint8_t idd3[4];
} tft_modello_t;

static const tft_modello_t tft_modelli[] =
{
    { 240, 320, 240, 320, 0, 0, 1, 0, 1, 0, { 0, 0, 0, 0 }, { 0, 0, 0x93, 0x41 } },
    { 132, 162, 128, 160, 0, 0, 1, 1, 0, 0, { 0, 0x7C, 0x89, 0xF0 }, { 0, 0, 0, 0 } },
    { 132, 162, 128, 160, 2, 1, 1, 1, 1, 0, { 0, 0x7C, 0x89, 0xF0 }, { 0, 0, 0, 0 } },
    { 132, 162, 128, 128, 2, 3, 1, 1, 1, 0, { 0, 0x7C, 0x89, 0xF0 }, { 0, 0, 0, 0 } },
    { 240, 320, 240, 240, 0, 80, 1, 1, 0, 1, { 0, 0x85, 0x85, 0x52 }, { 0, 0, 0, 0 } },
    { 240, 320, 240, 320, 0, 0, 1, 1, 0, 1, { 0, 0x85, 0x85, 0x52 }, { 0, 0, 0, 0 } },
    { 320, 480, 320, 480, 0, 0, 1, 0, 1, 0, { 0, 0, 0, 0 }, { 0, 0, 0x94, 0x86 } },
    { 320, 480, 320, 480, 0, 0, 1, 0, 1, 0, { 0, 0, 0, 0 }, { 0, 0, 0x94, 0x88 } },
};

#define TFT_NMODELLI ((int)(sizeof(tft_modelli) / sizeof(tft_modelli[0])))

typedef struct tft_t
{
    tft_modello_t m;
    uint32_t *ram;
    int scambia_rb;
    int inverti;
    uint8_t cmd;
    int npar;
    uint8_t par[16];
    int xs;
    int xe;
    int ys;
    int ye;
    int cx;
    int cy;
    int madctl;
    int colmod;
    int inv;
    int on;
    int sonno;
    int fase;
    uint8_t pix[3];
    uint8_t leggi[8];
    int nleggi;
    int pleggi;
    int scrittura;
    int lettura_ram;
    int tfa;
    int vsa;
    int vsp;
    uint32_t versione;
    int nbit;
    uint8_t sh;
    int sck;
    int prec[16];
    int touch_map;
    double tx;
    double ty;
    int rt;
    int rx;
    int ry;
    double cal[4];
    int touch_flip;
    int guida_dati;
} tft_t;

static void tft_reset(tft_t *t)
{
    t->xs = 0;
    t->ys = 0;
    t->xe = t->m.w0 - 1;
    t->ye = t->m.h0 - 1;
    t->cx = 0;
    t->cy = 0;
    t->madctl = 0;
    t->colmod = 0x66;
    t->inv = 0;
    t->on = 0;
    t->sonno = 1;
    t->fase = 0;
    t->npar = 0;
    t->cmd = 0;
    t->scrittura = 0;
    t->lettura_ram = 0;
    t->nleggi = 0;
    t->pleggi = 0;
    t->tfa = 0;
    t->vsa = t->m.h0;
    t->vsp = 0;
    t->versione++;
}

static void tft_punto(tft_t *t, uint32_t rgb)
{
    int lx = t->cx;
    int ly = t->cy;
    int x;
    int y;
    if (t->madctl & 0x20)
    {
        x = ly;
        y = lx;
    }
    else
    {
        x = lx;
        y = ly;
    }
    if (t->madctl & 0x40)
    {
        x = t->m.w0 - 1 - x;
    }
    if (t->madctl & 0x80)
    {
        y = t->m.h0 - 1 - y;
    }
    if (x >= 0 && x < t->m.w0 && y >= 0 && y < t->m.h0)
    {
        if (t->madctl & 0x08)
        {
            rgb = ((rgb & 0xFF) << 16) | (rgb & 0xFF00) | ((rgb >> 16) & 0xFF);
        }
        t->ram[y * t->m.w0 + x] = rgb;
    }
    t->cx++;
    if (t->cx > t->xe)
    {
        t->cx = t->xs;
        t->cy++;
        if (t->cy > t->ye)
        {
            t->cy = t->ys;
        }
    }
    t->versione++;
}

static uint32_t tft_leggi_punto(tft_t *t)
{
    int x = t->cx;
    int y = t->cy;
    if (t->madctl & 0x20)
    {
        int s = x;
        x = y;
        y = s;
    }
    if (t->madctl & 0x40)
    {
        x = t->m.w0 - 1 - x;
    }
    if (t->madctl & 0x80)
    {
        y = t->m.h0 - 1 - y;
    }
    uint32_t c = 0;
    if (x >= 0 && x < t->m.w0 && y >= 0 && y < t->m.h0)
    {
        c = t->ram[y * t->m.w0 + x];
        if (t->madctl & 0x08)
        {
            c = ((c & 0xFF) << 16) | (c & 0xFF00) | ((c >> 16) & 0xFF);
        }
    }
    t->cx++;
    if (t->cx > t->xe)
    {
        t->cx = t->xs;
        t->cy++;
        if (t->cy > t->ye)
        {
            t->cy = t->ys;
        }
    }
    return c;
}

static void tft_prepara_lettura(tft_t *t, uint8_t c)
{
    memset(t->leggi, 0, sizeof(t->leggi));
    t->nleggi = 0;
    t->pleggi = 0;
    t->lettura_ram = 0;
    switch (c)
    {
        case 0x04:
            memcpy(t->leggi, t->m.id04, 4);
            t->nleggi = 4;
            break;
        case 0xD3:
            memcpy(t->leggi, t->m.idd3, 4);
            t->nleggi = 4;
            break;
        case 0x09:
            t->leggi[1] = (uint8_t)(t->sonno ? 0x00 : 0x80);
            t->leggi[2] = (uint8_t)((t->colmod & 0x77) << 0);
            t->leggi[3] = (uint8_t)(t->on ? 0x04 : 0x00);
            t->nleggi = 5;
            break;
        case 0x0A:
            t->leggi[1] = (uint8_t)((t->sonno ? 0 : 0x10) | (t->on ? 0x04 : 0) | 0x08);
            t->nleggi = 2;
            break;
        case 0x0B:
            t->leggi[1] = (uint8_t)t->madctl;
            t->nleggi = 2;
            break;
        case 0x0C:
            t->leggi[1] = (uint8_t)t->colmod;
            t->nleggi = 2;
            break;
        case 0x2E:
        case 0x3E:
            t->lettura_ram = 1;
            t->fase = -1;
            if (c == 0x2E)
            {
                t->cx = t->xs;
                t->cy = t->ys;
            }
            break;
        default:
            t->nleggi = 0;
            break;
    }
}

static uint8_t tft_leggi(tft_t *t)
{
    if (t->lettura_ram)
    {
        if (t->fase < 0)
        {
            t->fase = 0;
            return 0;
        }
        if (t->fase == 0)
        {
            uint32_t c = tft_leggi_punto(t);
            t->pix[0] = (uint8_t)((c >> 16) & 0xFC);
            t->pix[1] = (uint8_t)((c >> 8) & 0xFC);
            t->pix[2] = (uint8_t)(c & 0xFC);
        }
        uint8_t v = t->pix[t->fase];
        t->fase = (t->fase + 1) % 3;
        return v;
    }
    uint8_t v = t->pleggi < (int)sizeof(t->leggi) ? t->leggi[t->pleggi] : 0;
    t->pleggi++;
    return v;
}

static void tft_comando(tft_t *t, uint8_t c)
{
    t->cmd = c;
    t->npar = 0;
    t->scrittura = 0;
    t->fase = 0;
    switch (c)
    {
        case 0x01:
            tft_reset(t);
            break;
        case 0x10:
            t->sonno = 1;
            t->versione++;
            break;
        case 0x11:
            t->sonno = 0;
            t->versione++;
            break;
        case 0x20:
            t->inv = 0;
            t->versione++;
            break;
        case 0x21:
            t->inv = 1;
            t->versione++;
            break;
        case 0x28:
            t->on = 0;
            t->versione++;
            break;
        case 0x29:
            t->on = 1;
            t->versione++;
            break;
        case 0x2C:
            t->cx = t->xs;
            t->cy = t->ys;
            t->scrittura = 1;
            break;
        case 0x3C:
            t->scrittura = 1;
            break;
    }
    tft_prepara_lettura(t, c);
}

static void tft_dato(tft_t *t, uint8_t v)
{
    if (t->scrittura)
    {
        int c = t->colmod & 7;
        if (c == 5)
        {
            t->pix[t->fase++] = v;
            if (t->fase == 2)
            {
                t->fase = 0;
                uint16_t p = (uint16_t)((t->pix[0] << 8) | t->pix[1]);
                uint32_t r = (p >> 11) & 0x1F;
                uint32_t g = (p >> 5) & 0x3F;
                uint32_t b = p & 0x1F;
                r = (r << 3) | (r >> 2);
                g = (g << 2) | (g >> 4);
                b = (b << 3) | (b >> 2);
                tft_punto(t, (r << 16) | (g << 8) | b);
            }
        }
        else
        {
            t->pix[t->fase++] = v;
            if (t->fase == 3)
            {
                t->fase = 0;
                uint32_t r = t->pix[0] & 0xFC;
                uint32_t g = t->pix[1] & 0xFC;
                uint32_t b = t->pix[2] & 0xFC;
                r |= r >> 6;
                g |= g >> 6;
                b |= b >> 6;
                tft_punto(t, (r << 16) | (g << 8) | b);
            }
        }
        return;
    }
    if (t->npar < (int)sizeof(t->par))
    {
        t->par[t->npar] = v;
    }
    t->npar++;
    switch (t->cmd)
    {
        case 0x2A:
            if (t->npar == 2)
            {
                t->xs = (t->par[0] << 8) | t->par[1];
            }
            else if (t->npar == 4)
            {
                t->xe = (t->par[2] << 8) | t->par[3];
            }
            break;
        case 0x2B:
            if (t->npar == 2)
            {
                t->ys = (t->par[0] << 8) | t->par[1];
            }
            else if (t->npar == 4)
            {
                t->ye = (t->par[2] << 8) | t->par[3];
            }
            break;
        case 0x36:
            if (t->npar == 1)
            {
                t->madctl = v;
            }
            break;
        case 0x3A:
            if (t->npar == 1)
            {
                t->colmod = v;
            }
            break;
        case 0x33:
            if (t->npar == 6)
            {
                t->tfa = (t->par[0] << 8) | t->par[1];
                t->vsa = (t->par[2] << 8) | t->par[3];
                t->versione++;
            }
            break;
        case 0x37:
            if (t->npar == 2)
            {
                t->vsp = (t->par[0] << 8) | t->par[1];
                t->versione++;
            }
            break;
    }
}

static int tft_pixel(rs_parte_t *pt, uint32_t *dst, int max)
{
    tft_t *t = pt->st;
    int w = t->m.w;
    int h = t->m.h;
    if (max < w * h)
    {
        return (w | (h << 16));
    }
    int acceso = t->on && !t->sonno;
    int inv = t->inv ^ t->m.inv ^ t->inverti;
    int rb = t->m.bgr ^ t->scambia_rb;
    for (int py = 0; py < h; py++)
    {
        int ry = py + t->m.offy;
        if (t->m.flipy)
        {
            ry = t->m.h0 - 1 - ry;
        }
        if (t->vsa > 0 && ry >= t->tfa && ry < t->tfa + t->vsa && t->vsp >= t->tfa && t->vsp < t->tfa + t->vsa)
        {
            ry = t->tfa + ((ry - t->tfa) + (t->vsp - t->tfa)) % t->vsa;
        }
        for (int px = 0; px < w; px++)
        {
            int rx = px + t->m.offx;
            if (t->m.flipx)
            {
                rx = t->m.w0 - 1 - rx;
            }
            uint32_t c = 0;
            if (acceso && rx >= 0 && rx < t->m.w0 && ry >= 0 && ry < t->m.h0)
            {
                c = t->ram[ry * t->m.w0 + rx];
                if (rb)
                {
                    c = ((c & 0xFF) << 16) | (c & 0xFF00) | ((c >> 16) & 0xFF);
                }
                if (inv)
                {
                    c ^= 0xFFFFFF;
                }
            }
            dst[py * w + px] = c;
        }
    }
    return (w | (h << 16));
}

static int tft_dati(rs_parte_t *pt, uint8_t *buf, int max)
{
    tft_t *t = pt->st;
    if (max < 16)
    {
        return 0;
    }
    memset(buf, 0, 16);
    buf[0] = (uint8_t)(t->on && !t->sonno);
    buf[1] = (uint8_t)t->madctl;
    buf[2] = (uint8_t)t->colmod;
    buf[3] = (uint8_t)t->inv;
    buf[4] = (uint8_t)(t->m.w & 0xFF);
    buf[5] = (uint8_t)(t->m.w >> 8);
    buf[6] = (uint8_t)(t->m.h & 0xFF);
    buf[7] = (uint8_t)(t->m.h >> 8);
    memcpy(buf + 8, &t->versione, 4);
    return 16;
}

static int tfts_cs(rs_parte_t *pt)
{
    return pt->pin[0] < 0 || rs_livello_slot(pt, 0) == 0;
}

static void tfts_gestisci(rs_parte_t *pt, uint8_t v)
{
    tft_t *t = pt->st;
    if (rs_livello_slot(pt, 1) == 1)
    {
        tft_dato(t, v);
    }
    else
    {
        tft_comando(t, v);
    }
}

static int tfts_byte(rs_parte_t *pt, uint8_t v)
{
    tft_t *t = pt->st;
    if (!tfts_cs(pt))
    {
        return -1;
    }
    int r = -1;
    if (rs_livello_slot(pt, 1) == 1 && (t->nleggi > 0 || t->lettura_ram))
    {
        r = tft_leggi(t);
        return r;
    }
    tfts_gestisci(pt, v);
    if (pt->pin[5] >= 0 && rs_livello_slot(pt, 1) == 0 && (t->nleggi > 0 || t->lettura_ram))
    {
        if (t->lettura_ram)
        {
            t->fase = -1;
        }
        else
        {
            t->pleggi = 1;
        }
    }
    return r;
}

static void tfts_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    tft_t *t = pt->st;
    if (slot == 2)
    {
        if (lv == 0)
        {
            tft_reset(t);
        }
        return;
    }
    if (slot == 0)
    {
        if (lv == 1)
        {
            t->nbit = 0;
        }
        return;
    }
    if (slot != 4)
    {
        return;
    }
    int prec = t->sck;
    t->sck = lv;
    if (pt->rs->spi_attiva || !(prec == 0 && lv == 1) || !tfts_cs(pt))
    {
        return;
    }
    t->sh = (uint8_t)((t->sh << 1) | (rs_livello_slot(pt, 3) == 1 ? 1 : 0));
    if (++t->nbit == 8)
    {
        t->nbit = 0;
        tfts_gestisci(pt, t->sh);
    }
}

static int tftp_cs(rs_parte_t *pt)
{
    return pt->pin[3] < 0 || rs_livello_slot(pt, 3) == 0;
}

static void tftp_rilascia(rs_parte_t *pt)
{
    tft_t *t = pt->st;
    if (!t->guida_dati)
    {
        return;
    }
    t->guida_dati = 0;
    for (int b = 0; b < 8; b++)
    {
        rs_guida(pt, 5 + b, -1);
    }
}

static void tftp_pin(rs_parte_t *pt, int slot, int lv, int micro)
{
    (void)micro;
    tft_t *t = pt->st;
    int prec = t->prec[slot];
    t->prec[slot] = lv;
    if (slot == 4)
    {
        if (lv == 0 && prec != 0)
        {
            tftp_rilascia(pt);
            tft_reset(t);
        }
        return;
    }
    if (slot == 3)
    {
        if (lv != 0)
        {
            tftp_rilascia(pt);
        }
        return;
    }
    if (slot == 1)
    {
        if (prec == 0 && lv == 1 && tftp_cs(pt))
        {
            uint8_t v = 0;
            for (int b = 0; b < 8; b++)
            {
                if (rs_livello_slot(pt, 5 + b) == 1)
                {
                    v |= (uint8_t)(1 << b);
                }
            }
            if (rs_livello_slot(pt, 2) == 1)
            {
                tft_dato(t, v);
            }
            else
            {
                tft_comando(t, v);
            }
        }
        return;
    }
    if (slot == 0)
    {
        if (prec == 1 && lv == 0 && tftp_cs(pt))
        {
            uint8_t v = tft_leggi(t);
            t->guida_dati = 1;
            for (int b = 0; b < 8; b++)
            {
                rs_guida(pt, 5 + b, (v >> b) & 1);
            }
        }
        else if (lv == 1 && prec == 0)
        {
            tftp_rilascia(pt);
        }
    }
}

static const int tft_mappe[5][4] =
{
    { -1, -1, -1, -1 },
    { 5, 2, 3, 6 },
    { 11, 2, 1, 12 },
    { 12, 1, 2, 11 },
    { 6, 3, 2, 5 },
};

static int tft_risolvi(double g[6][7], double *v)
{
    for (int c = 0; c < 6; c++)
    {
        int piv = c;
        for (int r = c + 1; r < 6; r++)
        {
            if ((g[r][c] < 0 ? -g[r][c] : g[r][c]) > (g[piv][c] < 0 ? -g[piv][c] : g[piv][c]))
            {
                piv = r;
            }
        }
        if (g[piv][c] == 0)
        {
            return 0;
        }
        if (piv != c)
        {
            for (int k = 0; k < 7; k++)
            {
                double s = g[c][k];
                g[c][k] = g[piv][k];
                g[piv][k] = s;
            }
        }
        for (int r = 0; r < 6; r++)
        {
            if (r == c)
            {
                continue;
            }
            double f = g[r][c] / g[c][c];
            for (int k = c; k < 7; k++)
            {
                g[r][k] -= f * g[c][k];
            }
        }
    }
    for (int c = 0; c < 6; c++)
    {
        v[c] = g[c][6] / g[c][c];
    }
    return 1;
}

static int tft_analogico(rs_parte_t *pt, int p, int *mv)
{
    tft_t *t = pt->st;
    if (pt->tipo != 9 || t->touch_map <= 0 || t->touch_map > 4 || p < 0)
    {
        return 0;
    }
    const int *mp = tft_mappe[t->touch_map];
    int nodo = -1;
    for (int k = 0; k < 4; k++)
    {
        if (pt->pin[mp[k]] == p)
        {
            nodo = k;
        }
    }
    if (nodo < 0)
    {
        return 0;
    }
    rs_t *rs = pt->rs;
    double vcc = rs->vcc;
    double ux = t->tx;
    double uy = t->ty;
    if (t->touch_flip & 1)
    {
        ux = 1 - ux;
    }
    if (t->touch_flip & 2)
    {
        uy = 1 - uy;
    }
    if (t->touch_flip & 4)
    {
        double s = ux;
        ux = uy;
        uy = s;
    }
    double fx = t->cal[0] + ux * (t->cal[1] - t->cal[0]);
    double fy = t->cal[2] + uy * (t->cal[3] - t->cal[2]);
    fx = 1 - fx;
    fy = 1 - fy;
    if (fx < 0.001)
    {
        fx = 0.001;
    }
    if (fx > 0.999)
    {
        fx = 0.999;
    }
    if (fy < 0.001)
    {
        fy = 0.001;
    }
    if (fy > 0.999)
    {
        fy = 0.999;
    }
    double gx1 = 1.0 / (t->rx * (1 - fx));
    double gx2 = 1.0 / (t->rx * fx);
    double gy1 = 1.0 / (t->ry * (1 - fy));
    double gy2 = 1.0 / (t->ry * fy);
    double gt = t->rt > 0 ? 1.0 / t->rt : 0;
    double g[6][7];
    memset(g, 0, sizeof(g));
    int fisso[4];
    double vf[4];
    for (int k = 0; k < 4; k++)
    {
        int pk = pt->pin[mp[k]];
        int micro = pk >= 0 ? rs->pin[pk].micro : -1;
        fisso[k] = micro >= 0;
        vf[k] = micro == 1 ? vcc : 0;
    }
    struct
    {
        int a;
        int b;
        double g;
    } rr[5] =
    {
        { 0, 4, gx1 },
        { 4, 1, gx2 },
        { 2, 5, gy1 },
        { 5, 3, gy2 },
        { 4, 5, gt },
    };
    for (int k = 0; k < 5; k++)
    {
        int a = rr[k].a;
        int b = rr[k].b;
        double gg = rr[k].g;
        g[a][a] += gg;
        g[b][b] += gg;
        g[a][b] -= gg;
        g[b][a] -= gg;
    }
    for (int k = 0; k < 6; k++)
    {
        g[k][k] += 1e-9;
    }
    for (int k = 0; k < 4; k++)
    {
        int pk = pt->pin[mp[k]];
        if (!fisso[k] && pk >= 0)
        {
            int n = pk >> 3;
            int b = pk & 7;
            if ((rs->c_port[n] >> b) & 1)
            {
                g[k][k] += 1.0 / 35000.0;
                g[k][6] += vcc / 35000.0;
            }
        }
    }
    for (int k = 0; k < 4; k++)
    {
        if (fisso[k])
        {
            for (int c = 0; c < 7; c++)
            {
                g[k][c] = 0;
            }
            g[k][k] = 1;
            g[k][6] = vf[k];
        }
    }
    double v[6];
    if (!tft_risolvi(g, v))
    {
        return 0;
    }
    double r = v[nodo];
    if (r < 0)
    {
        r = 0;
    }
    if (r > vcc)
    {
        r = vcc;
    }
    *mv = (int)(r + 0.5);
    return 1;
}

static void tft_imposta(rs_parte_t *pt, int k, int v)
{
    tft_t *t = pt->st;
    switch (k)
    {
        case 0:
            t->tx = v / 65535.0;
            break;
        case 1:
            t->ty = v / 65535.0;
            break;
        case 2:
            t->rt = v;
            break;
        case 3:
            t->rx = v > 0 ? v : 300;
            break;
        case 4:
            t->ry = v > 0 ? v : 300;
            break;
        case 5:
        case 6:
        case 7:
        case 8:
            t->cal[k - 5] = v / 1023.0;
            break;
        case 9:
            t->touch_flip = v;
            break;
        case 10:
            t->scambia_rb = v & 1;
            t->inverti = (v >> 1) & 1;
            t->versione++;
            break;
    }
}

static void tft_azzera(rs_parte_t *pt)
{
    tft_t *t = pt->st;
    if (pt->tipo == 9)
    {
        tftp_rilascia(pt);
        for (int s = 0; s < 16; s++)
        {
            t->prec[s] = rs_livello_slot(pt, s);
        }
    }
    else
    {
        t->sck = rs_livello_slot(pt, 4);
        t->nbit = 0;
    }
    memset(t->ram, 0, (size_t)t->m.w0 * t->m.h0 * sizeof(uint32_t));
    tft_reset(t);
}

static void tft_libera(rs_parte_t *pt)
{
    tft_t *t = pt->st;
    free(t->ram);
}

void rs_tft_crea(rs_parte_t *pt)
{
    tft_t *t = calloc(1, sizeof(tft_t));
    pt->st = t;
    int mod = (int)(pt->opz & 0xFF);
    if (mod < 0 || mod >= TFT_NMODELLI)
    {
        mod = 0;
    }
    t->m = tft_modelli[mod];
    t->ram = calloc((size_t)t->m.w0 * t->m.h0, sizeof(uint32_t));
    t->scambia_rb = (pt->opz >> 12) & 1;
    t->inverti = (pt->opz >> 13) & 1;
    t->touch_map = (int)((pt->opz >> 8) & 0x0F);
    t->rt = 0;
    t->rx = 300;
    t->ry = 300;
    t->cal[0] = 0.10;
    t->cal[1] = 0.90;
    t->cal[2] = 0.10;
    t->cal[3] = 0.90;
    t->tx = 0.5;
    t->ty = 0.5;
    pt->pixel = tft_pixel;
    pt->dati = tft_dati;
    pt->imposta = tft_imposta;
    pt->azzera = tft_azzera;
    pt->libera = tft_libera;
    if (pt->tipo == 8)
    {
        pt->spi_byte = tfts_byte;
        pt->pin_cambia = tfts_pin;
        rs_ascolta(pt, 0);
        rs_ascolta(pt, 2);
        rs_ascolta(pt, 4);
    }
    else
    {
        pt->pin_cambia = tftp_pin;
        pt->analogico = tft_analogico;
        rs_ascolta(pt, 0);
        rs_ascolta(pt, 1);
        rs_ascolta(pt, 3);
        rs_ascolta(pt, 4);
    }
    tft_azzera(pt);
}
