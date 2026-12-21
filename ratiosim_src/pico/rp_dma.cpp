#include "rp_perif.h"
#include "rp2040.h"

static uint32_t ctrlDa2350(uint32_t v)
{
    uint32_t r = v & 0xe000001fu;
    r |= ((v >> 6) & 1) << 5;
    r |= ((v >> 8) & 0xf) << 6;
    r |= ((v >> 12) & 1) << 10;
    r |= ((v >> 13) & 0xf) << 11;
    r |= ((v >> 17) & 0x3f) << 15;
    r |= ((v >> 23) & 1) << 21;
    r |= ((v >> 24) & 1) << 22;
    r |= ((v >> 25) & 1) << 23;
    r |= ((v >> 26) & 1) << 24;
    return r;
}

static uint32_t ctrlA2350(uint32_t v)
{
    uint32_t r = v & 0xe000001fu;
    r |= ((v >> 5) & 1) << 6;
    r |= ((v >> 6) & 0xf) << 8;
    r |= ((v >> 10) & 1) << 12;
    r |= ((v >> 11) & 0xf) << 13;
    r |= ((v >> 15) & 0x3f) << 17;
    r |= ((v >> 21) & 1) << 23;
    r |= ((v >> 22) & 1) << 24;
    r |= ((v >> 23) & 1) << 25;
    r |= ((v >> 24) & 1) << 26;
    return r;
}

Dma::Dma(Rp2040 *c) : chip(c)
{
    nuovo = c->modello == 2350;
    nCanali = nuovo ? 16 : 12;
    reset();
}

void Dma::reset()
{
    for (int c = 0; c < 16; c++)
    {
        ch[c] = Canale();
        ch[c].ctrl = (uint32_t)c << 11;
    }
    intr = 0;
    for (int k = 0; k < 4; k++)
    {
        inte[k] = 0;
        intf[k] = 0;
    }
    for (int k = 0; k < 4; k++)
    {
        timer[k] = 0;
        accTimer[k] = 0;
        creditiTimer[k] = 0;
    }
    sniffCtrl = 0;
    sniffDati = 0;
    prossimoCanale = 0;
}

void Dma::aggiornaIrq()
{
    static const int linee[4] = {IRQ_DMA0, IRQ_DMA1, IRQ_DMA2, IRQ_DMA3};
    for (int k = 0; k < (nuovo ? 4 : 2); k++)
    {
        chip->impostaIrq(linee[k], ((intr & inte[k]) | intf[k]) != 0);
    }
}

bool Dma::usaPwm(int s) const
{
    for (int c = 0; c < nCanali; c++)
    {
        if (ch[c].occupato && (int)((ch[c].ctrl >> 15) & 0x3f) == (nuovo ? 32 : 24) + s)
        {
            return true;
        }
    }
    return false;
}

void Dma::avvia(int c)
{
    Canale &k = ch[c];
    if (!(k.ctrl & 1))
    {
        return;
    }
    k.rimasti = k.conteggio;
    if (k.rimasti == 0)
    {
        k.occupato = false;
        return;
    }
    k.occupato = true;
}

void Dma::completa(int c)
{
    Canale &k = ch[c];
    k.occupato = false;
    if (nuovo && k.modo == 1)
    {
        avvia(c);
    }
    if (!(k.ctrl & (1u << 21)))
    {
        intr |= 1u << c;
        aggiornaIrq();
    }
    int catena = (int)((k.ctrl >> 11) & 0xf);
    if (catena != c && catena < nCanali)
    {
        avvia(catena);
    }
}

bool Dma::dreq(int treq, bool consuma)
{
    if (treq == 0x3f)
    {
        return true;
    }
    if (treq >= 0x3b && treq <= 0x3e)
    {
        int k = treq - 0x3b;
        if (creditiTimer[k] > 0)
        {
            if (consuma)
            {
                creditiTimer[k]--;
            }
            return true;
        }
        return false;
    }
    return chip->dreqAttivo(treq, consuma);
}

bool Dma::pronto() const
{
    for (int c = 0; c < nCanali; c++)
    {
        if (ch[c].occupato && (ch[c].ctrl & 1))
        {
            int treq = (int)((ch[c].ctrl >> 15) & 0x3f);
            if (treq == 0x3f)
            {
                return true;
            }
            if (treq >= 0x3b && treq <= 0x3e)
            {
                return true;
            }
            if (const_cast<Dma *>(this)->dreq(treq, false))
            {
                return true;
            }
        }
    }
    return false;
}

void Dma::sniff(uint32_t v, int dim)
{
    int calc = (int)((sniffCtrl >> 5) & 0xf);
    if (sniffCtrl & (1u << 9))
    {
        if (dim == 4)
        {
            v = __builtin_bswap32(v);
        }
        else if (dim == 2)
        {
            v = (uint32_t)__builtin_bswap16((uint16_t)v);
        }
    }
    int nbyte = dim;
    for (int b = 0; b < nbyte; b++)
    {
        uint8_t byte = (uint8_t)(v >> (8 * b));
        switch (calc)
        {
            case 0x0:
            {
                sniffDati ^= (uint32_t)byte << 24;
                for (int i = 0; i < 8; i++)
                {
                    sniffDati = (sniffDati & 0x80000000u) ? (sniffDati << 1) ^ 0x04c11db7u : (sniffDati << 1);
                }
                break;
            }
            case 0x1:
            {
                sniffDati ^= byte;
                for (int i = 0; i < 8; i++)
                {
                    sniffDati = (sniffDati & 1) ? (sniffDati >> 1) ^ 0xedb88320u : (sniffDati >> 1);
                }
                break;
            }
            case 0x2:
            {
                uint32_t crc = sniffDati & 0xffff;
                crc ^= (uint32_t)byte << 8;
                for (int i = 0; i < 8; i++)
                {
                    crc = (crc & 0x8000) ? ((crc << 1) ^ 0x1021) : (crc << 1);
                }
                sniffDati = (sniffDati & 0xffff0000u) | (crc & 0xffff);
                break;
            }
            case 0x3:
            {
                uint32_t crc = sniffDati & 0xffff;
                crc ^= byte;
                for (int i = 0; i < 8; i++)
                {
                    crc = (crc & 1) ? ((crc >> 1) ^ 0x8408) : (crc >> 1);
                }
                sniffDati = (sniffDati & 0xffff0000u) | (crc & 0xffff);
                break;
            }
            case 0xe:
                sniffDati ^= byte;
                break;
            case 0xf:
                sniffDati += byte;
                break;
        }
    }
}

int Dma::esegui(int cicli)
{
    for (int k = 0; k < 4; k++)
    {
        uint32_t x = timer[k] >> 16;
        uint32_t y = timer[k] & 0xffff;
        if (x && y)
        {
            accTimer[k] += (uint64_t)cicli * x;
            uint64_t n = accTimer[k] / y;
            accTimer[k] -= n * y;
            uint64_t tot = creditiTimer[k] + n;
            creditiTimer[k] = tot > 1000000 ? 1000000 : (uint32_t)tot;
        }
    }
    int fatti = 0;
    int vuoti = 0;
    while (fatti < cicli && vuoti < nCanali)
    {
        int c = prossimoCanale;
        prossimoCanale = (prossimoCanale + 1) % nCanali;
        Canale &k = ch[c];
        if (!k.occupato || !(k.ctrl & 1))
        {
            vuoti++;
            continue;
        }
        int treq = (int)((k.ctrl >> 15) & 0x3f);
        if (!dreq(treq, true))
        {
            vuoti++;
            continue;
        }
        vuoti = 0;
        int dim = 1 << ((k.ctrl >> 2) & 3);
        uint32_t v;
        if (dim == 4)
        {
            v = chip->leggi32(0, k.lettura);
        }
        else if (dim == 2)
        {
            v = chip->leggi16(0, k.lettura);
        }
        else
        {
            v = chip->leggi8(0, k.lettura);
        }
        if (k.ctrl & (1u << 22))
        {
            if (dim == 4)
            {
                v = __builtin_bswap32(v);
            }
            else if (dim == 2)
            {
                v = (uint32_t)__builtin_bswap16((uint16_t)v);
            }
        }
        if ((k.ctrl & (1u << 23)) && (sniffCtrl & 1) && (int)((sniffCtrl >> 1) & 0xf) == c)
        {
            sniff(v, dim);
        }
        if (dim == 4)
        {
            chip->scrivi32(0, k.scrittura, v);
        }
        else if (dim == 2)
        {
            chip->scrivi16(0, k.scrittura, (uint16_t)v);
        }
        else
        {
            chip->scrivi8(0, k.scrittura, (uint8_t)v);
        }
        uint32_t anello = (k.ctrl >> 6) & 0xf;
        uint32_t maschera = anello ? ((1u << anello) - 1) : 0;
        bool anelloScrittura = (k.ctrl & (1u << 10)) != 0;
        if (k.ctrl & (1u << 4))
        {
            uint32_t n = k.lettura + (uint32_t)dim;
            k.lettura = (maschera && !anelloScrittura) ? ((k.lettura & ~maschera) | (n & maschera)) : n;
        }
        if (k.ctrl & (1u << 5))
        {
            uint32_t n = k.scrittura + (uint32_t)dim;
            k.scrittura = (maschera && anelloScrittura) ? ((k.scrittura & ~maschera) | (n & maschera)) : n;
        }
        if (!(nuovo && k.modo == 0xf))
        {
            k.rimasti--;
        }
        fatti++;
        if (k.rimasti == 0)
        {
            completa(c);
        }
    }
    return fatti;
}

uint32_t Dma::leggiCanale(int c, uint32_t r)
{
    Canale &k = ch[c];
    switch (r)
    {
        case 0x00:
        case 0x14:
        case 0x28:
        case 0x3c:
            return k.lettura;
        case 0x04:
        case 0x18:
        case 0x2c:
        case 0x34:
            return k.scrittura;
        case 0x08:
        case 0x1c:
        case 0x24:
        case 0x38:
            return k.occupato ? k.rimasti : k.conteggio;
        default:
        {
            uint32_t v = (k.ctrl & ~(1u << 24)) | (k.occupato ? (1u << 24) : 0);
            return nuovo ? ctrlA2350(v) : v;
        }
    }
}

void Dma::scriviCanale(int c, uint32_t r, uint32_t v)
{
    Canale &k = ch[c];
    bool trig = false;
    bool conteggio = r == 0x08 || r == 0x1c || r == 0x24 || r == 0x38;
    bool controllo = !conteggio && r != 0x00 && r != 0x14 && r != 0x28 && r != 0x3c && r != 0x04 && r != 0x18 && r != 0x34 && r != 0x2c;
    if (nuovo && conteggio)
    {
        k.modo = v >> 28;
        v &= 0x0fffffffu;
        if (k.modo == 0xf)
        {
            v = v ? v : 1;
        }
    }
    else if (nuovo && controllo)
    {
        v = ctrlDa2350(v);
    }
    switch (r)
    {
        case 0x00:
        case 0x14:
        case 0x28:
            k.lettura = v;
            break;
        case 0x3c:
            k.lettura = v;
            trig = v != 0;
            break;
        case 0x04:
        case 0x18:
        case 0x34:
            k.scrittura = v;
            break;
        case 0x2c:
            k.scrittura = v;
            trig = v != 0;
            break;
        case 0x08:
        case 0x24:
        case 0x38:
            k.conteggio = v;
            break;
        case 0x1c:
            k.conteggio = v;
            trig = v != 0;
            break;
        case 0x0c:
            k.ctrl = (v & 0x00ffffffu) | (k.ctrl & 0xe0000000u & ~(v & 0x60000000u));
            trig = v != 0;
            break;
        default:
            k.ctrl = (v & 0x00ffffffu) | (k.ctrl & 0xe0000000u & ~(v & 0x60000000u));
            break;
    }
    if (trig)
    {
        avvia(c);
    }
}

uint32_t Dma::leggi(uint32_t off)
{
    if (nuovo)
    {
        return leggi2350(off);
    }
    if (off < 0x300)
    {
        return leggiCanale((int)(off / 0x40), off % 0x40);
    }
    if (off >= 0x800 && off < 0xb00)
    {
        int c = (int)((off - 0x800) / 0x40);
        uint32_t r = (off - 0x800) % 0x40;
        if (r == 4)
        {
            return ch[c].conteggio;
        }
        return 0;
    }
    switch (off)
    {
        case 0x400:
            return intr;
        case 0x404:
            return inte[0];
        case 0x408:
            return intf[0];
        case 0x40c:
            return (intr & inte[0]) | intf[0];
        case 0x414:
            return inte[1];
        case 0x418:
            return intf[1];
        case 0x41c:
            return (intr & inte[1]) | intf[1];
        case 0x420:
        case 0x424:
        case 0x428:
        case 0x42c:
            return timer[(off - 0x420) / 4];
        case 0x434:
            return sniffCtrl;
        case 0x438:
            return sniffDati;
        case 0x440:
            return 0;
        case 0x444:
            return 0;
        case 0x448:
            return 12;
    }
    return 0;
}

void Dma::scrivi(uint32_t off, uint32_t v, uint32_t grezzo)
{
    if (nuovo)
    {
        scrivi2350(off, v, grezzo);
        return;
    }
    if (off < 0x300)
    {
        scriviCanale((int)(off / 0x40), off % 0x40, v);
        return;
    }
    switch (off)
    {
        case 0x400:
        case 0x40c:
        case 0x41c:
            intr &= ~grezzo;
            break;
        case 0x404:
            inte[0] = v & 0xfff;
            break;
        case 0x408:
            intf[0] = v & 0xfff;
            break;
        case 0x414:
            inte[1] = v & 0xfff;
            break;
        case 0x418:
            intf[1] = v & 0xfff;
            break;
        case 0x420:
        case 0x424:
        case 0x428:
        case 0x42c:
            timer[(off - 0x420) / 4] = v;
            break;
        case 0x430:
            for (int c = 0; c < nCanali; c++)
            {
                if ((v >> c) & 1)
                {
                    avvia(c);
                }
            }
            break;
        case 0x434:
            sniffCtrl = v & 0xfff;
            break;
        case 0x438:
            sniffDati = v;
            break;
        case 0x444:
            for (int c = 0; c < nCanali; c++)
            {
                if ((v >> c) & 1)
                {
                    ch[c].occupato = false;
                }
            }
            break;
    }
    aggiornaIrq();
}

uint32_t Dma::leggi2350(uint32_t off)
{
    if (off < 0x400)
    {
        return leggiCanale((int)(off / 0x40), off % 0x40);
    }
    if (off >= 0x800 && off < 0xc00)
    {
        int c = (int)((off - 0x800) / 0x40);
        uint32_t r = (off - 0x800) % 0x40;
        if (r == 4)
        {
            return ch[c].conteggio;
        }
        return 0;
    }
    if (off >= 0x400 && off < 0x440)
    {
        int k = (int)((off - 0x400) / 0x10);
        switch (off & 0xc)
        {
            case 0x0:
                return intr;
            case 0x4:
                return inte[k];
            case 0x8:
                return intf[k];
            default:
                return (intr & inte[k]) | intf[k];
        }
    }
    switch (off)
    {
        case 0x440:
        case 0x444:
        case 0x448:
        case 0x44c:
            return timer[(off - 0x440) / 4];
        case 0x454:
            return sniffCtrl;
        case 0x458:
            return sniffDati;
        case 0x468:
            return 16;
    }
    return 0;
}

void Dma::scrivi2350(uint32_t off, uint32_t v, uint32_t grezzo)
{
    if (off < 0x400)
    {
        scriviCanale((int)(off / 0x40), off % 0x40, v);
        return;
    }
    if (off >= 0x400 && off < 0x440)
    {
        int k = (int)((off - 0x400) / 0x10);
        switch (off & 0xc)
        {
            case 0x4:
                inte[k] = v & 0xffff;
                break;
            case 0x8:
                intf[k] = v & 0xffff;
                break;
            default:
                intr &= ~grezzo;
                break;
        }
        aggiornaIrq();
        return;
    }
    switch (off)
    {
        case 0x440:
        case 0x444:
        case 0x448:
        case 0x44c:
            timer[(off - 0x440) / 4] = v;
            break;
        case 0x450:
            for (int c = 0; c < 16; c++)
            {
                if ((v >> c) & 1)
                {
                    avvia(c);
                }
            }
            break;
        case 0x454:
            sniffCtrl = v & 0xfff;
            break;
        case 0x458:
            sniffDati = v;
            break;
        case 0x464:
            for (int c = 0; c < 16; c++)
            {
                if ((v >> c) & 1)
                {
                    ch[c].occupato = false;
                }
            }
            break;
    }
    aggiornaIrq();
}
