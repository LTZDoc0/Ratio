#include "rp_m33.h"

static inline uint32_t estendi(uint32_t v, int bit)
{
    uint32_t m = 1u << (bit - 1);
    v &= (bit == 32) ? 0xffffffffu : ((1u << bit) - 1);
    return (v ^ m) - m;
}

static inline uint32_t ruota(uint32_t v, int n)
{
    n &= 31;
    return n ? ((v >> n) | (v << (32 - n))) : v;
}

static int32_t saturaS(int64_t v, int n, bool &sat)
{
    int64_t max = (1ll << (n - 1)) - 1;
    int64_t min = -(1ll << (n - 1));
    if (v > max)
    {
        sat = true;
        return (int32_t)max;
    }
    if (v < min)
    {
        sat = true;
        return (int32_t)min;
    }
    return (int32_t)v;
}

static uint32_t saturaU(int64_t v, int n, bool &sat)
{
    int64_t max = (n >= 32) ? 0xffffffffll : ((1ll << n) - 1);
    if (v > max)
    {
        sat = true;
        return (uint32_t)max;
    }
    if (v < 0)
    {
        sat = true;
        return 0;
    }
    return (uint32_t)v;
}

bool CortexM33::esegui16(uint32_t h)
{
    bool fl = !inIt();
    uint32_t top = h >> 11;
    if (top < 3)
    {
        int imm5 = (int)((h >> 6) & 31);
        int rm = (int)((h >> 3) & 7);
        int rd = (int)(h & 7);
        bool c = fC;
        uint32_t v = r[rm];
        uint32_t ris;
        if (top == 0)
        {
            ris = scorri(v, 0, imm5, c);
        }
        else
        {
            ris = scorri(v, (int)top, imm5 ? imm5 : 32, c);
        }
        r[rd] = ris;
        if (fl)
        {
            flagsNZ(ris);
            fC = c;
        }
        return true;
    }
    if (top == 3)
    {
        int rd = (int)(h & 7);
        int rn = (int)((h >> 3) & 7);
        uint32_t b = (h & 0x400) ? ((h >> 6) & 7) : r[(h >> 6) & 7];
        if (h & 0x200)
        {
            r[rd] = somma(r[rn], ~b, 1, fl);
        }
        else
        {
            r[rd] = somma(r[rn], b, 0, fl);
        }
        return true;
    }
    if ((h >> 13) == 1)
    {
        int rd = (int)((h >> 8) & 7);
        uint32_t imm = h & 0xff;
        switch ((h >> 11) & 3)
        {
            case 0:
                r[rd] = imm;
                if (fl)
                {
                    flagsNZ(imm);
                }
                break;
            case 1:
                somma(r[rd], ~imm, 1, true);
                break;
            case 2:
                r[rd] = somma(r[rd], imm, 0, fl);
                break;
            case 3:
                r[rd] = somma(r[rd], ~imm, 1, fl);
                break;
        }
        return true;
    }
    if ((h >> 10) == 0x10)
    {
        int op = (int)((h >> 6) & 0xf);
        int rm = (int)((h >> 3) & 7);
        int rd = (int)(h & 7);
        uint32_t a = r[rd];
        uint32_t b = r[rm];
        uint32_t ris = 0;
        bool c = fC;
        switch (op)
        {
            case 0:
                ris = a & b;
                break;
            case 1:
                ris = a ^ b;
                break;
            case 2:
                ris = scorri(a, 0, (int)(b & 0xff), c);
                break;
            case 3:
                ris = scorri(a, 1, (int)(b & 0xff), c);
                break;
            case 4:
                ris = scorri(a, 2, (int)(b & 0xff), c);
                break;
            case 5:
                r[rd] = somma(a, b, fC ? 1 : 0, fl);
                return true;
            case 6:
                r[rd] = somma(a, ~b, fC ? 1 : 0, fl);
                return true;
            case 7:
                ris = (b & 0xff) ? scorri(a, 3, (int)(b & 0xff), c) : a;
                break;
            case 8:
                flagsNZ(a & b);
                return true;
            case 9:
                r[rd] = somma(~b, 0, 1, fl);
                return true;
            case 10:
                somma(a, ~b, 1, true);
                return true;
            case 11:
                somma(a, b, 0, true);
                return true;
            case 12:
                ris = a | b;
                break;
            case 13:
                ris = a * b;
                r[rd] = ris;
                if (fl)
                {
                    flagsNZ(ris);
                }
                return true;
            case 14:
                ris = a & ~b;
                break;
            case 15:
                ris = ~b;
                break;
        }
        r[rd] = ris;
        if (fl)
        {
            flagsNZ(ris);
            fC = c;
        }
        return true;
    }
    if ((h >> 10) == 0x11)
    {
        int op = (int)((h >> 8) & 3);
        int rm = (int)((h >> 3) & 0xf);
        int rd = (int)((h & 7) | ((h >> 4) & 8));
        switch (op)
        {
            case 0:
            {
                uint32_t v = leggiR(rd) + leggiR(rm);
                if (rd == 15)
                {
                    scriviPcAlu(v);
                    costo = 2;
                }
                else
                {
                    r[rd] = v;
                }
                return true;
            }
            case 1:
                somma(leggiR(rd), ~leggiR(rm), 1, true);
                return true;
            case 2:
            {
                uint32_t v = leggiR(rm);
                if (rd == 15)
                {
                    scriviPcAlu(v);
                    costo = 2;
                }
                else
                {
                    r[rd] = v;
                }
                return true;
            }
            case 3:
            {
                uint32_t v = leggiR(rm);
                if (h & 0x80)
                {
                    r[14] = (pcAtt + 2) | 1;
                }
                scriviPcBx(v);
                costo = 2;
                return true;
            }
        }
    }
    if ((h >> 11) == 9)
    {
        int rt = (int)((h >> 8) & 7);
        r[rt] = rd32(((pcAtt + 4) & ~3u) + ((h & 0xff) << 2));
        costo = 2;
        return true;
    }
    if ((h >> 12) == 5)
    {
        int rm = (int)((h >> 6) & 7);
        int rn = (int)((h >> 3) & 7);
        int rt = (int)(h & 7);
        uint32_t a = r[rn] + r[rm];
        costo = 2;
        switch ((h >> 9) & 7)
        {
            case 0:
                wr32(a, r[rt]);
                break;
            case 1:
                wr16(a, r[rt]);
                break;
            case 2:
                wr8(a, r[rt]);
                break;
            case 3:
                r[rt] = estendi(rd8(a), 8);
                break;
            case 4:
                r[rt] = rd32(a);
                break;
            case 5:
                r[rt] = rd16(a);
                break;
            case 6:
                r[rt] = rd8(a);
                break;
            case 7:
                r[rt] = estendi(rd16(a), 16);
                break;
        }
        return true;
    }
    if ((h >> 13) == 3)
    {
        bool b = (h >> 12) & 1;
        bool l = (h >> 11) & 1;
        uint32_t imm5 = (h >> 6) & 31;
        int rn = (int)((h >> 3) & 7);
        int rt = (int)(h & 7);
        uint32_t a = r[rn] + (b ? imm5 : imm5 * 4);
        costo = 2;
        if (l)
        {
            r[rt] = b ? rd8(a) : rd32(a);
        }
        else if (b)
        {
            wr8(a, r[rt]);
        }
        else
        {
            wr32(a, r[rt]);
        }
        return true;
    }
    if ((h >> 12) == 8)
    {
        uint32_t a = r[(h >> 3) & 7] + ((h >> 6) & 31) * 2;
        int rt = (int)(h & 7);
        costo = 2;
        if (h & 0x800)
        {
            r[rt] = rd16(a);
        }
        else
        {
            wr16(a, r[rt]);
        }
        return true;
    }
    if ((h >> 12) == 9)
    {
        int rt = (int)((h >> 8) & 7);
        uint32_t a = r[13] + ((h & 0xff) << 2);
        costo = 2;
        if (h & 0x800)
        {
            r[rt] = rd32(a);
        }
        else
        {
            wr32(a, r[rt]);
        }
        return true;
    }
    if ((h >> 11) == 0x14)
    {
        r[(h >> 8) & 7] = ((pcAtt + 4) & ~3u) + ((h & 0xff) << 2);
        return true;
    }
    if ((h >> 11) == 0x15)
    {
        r[(h >> 8) & 7] = r[13] + ((h & 0xff) << 2);
        return true;
    }
    if ((h >> 12) == 0xb)
    {
        if ((h & 0xff00) == 0xb000)
        {
            uint32_t imm = (h & 0x7f) << 2;
            if (h & 0x80)
            {
                r[13] -= imm;
            }
            else
            {
                r[13] += imm;
            }
            return true;
        }
        if ((h & 0xf500) == 0xb100)
        {
            int rn = (int)(h & 7);
            uint32_t imm = (((h >> 9) & 1) << 6) | (((h >> 3) & 31) << 1);
            bool nz = (h & 0x800) != 0;
            if ((r[rn] != 0) == nz)
            {
                prossimo = pcAtt + 4 + imm;
                costo = 2;
            }
            return true;
        }
        if ((h & 0xff00) == 0xb200)
        {
            int rm = (int)((h >> 3) & 7);
            int rd = (int)(h & 7);
            switch ((h >> 6) & 3)
            {
                case 0:
                    r[rd] = estendi(r[rm], 16);
                    break;
                case 1:
                    r[rd] = estendi(r[rm], 8);
                    break;
                case 2:
                    r[rd] = r[rm] & 0xffff;
                    break;
                case 3:
                    r[rd] = r[rm] & 0xff;
                    break;
            }
            return true;
        }
        if ((h & 0xfe00) == 0xb400)
        {
            uint32_t lista = (h & 0xff) | ((h & 0x100) ? 0x4000u : 0u);
            int n = __builtin_popcount(lista);
            uint32_t a = r[13] - 4u * (uint32_t)n;
            r[13] = a;
            for (int i = 0; i < 15; i++)
            {
                if ((lista >> i) & 1)
                {
                    wr32(a, r[i]);
                    a += 4;
                }
            }
            costo = 1 + n;
            return true;
        }
        if ((h & 0xffe8) == 0xb660)
        {
            bool dis = (h & 0x10) != 0;
            if (h & 2)
            {
                primask = dis;
            }
            if (h & 1)
            {
                faultmask = dis;
            }
            daControllare = true;
            return true;
        }
        if ((h & 0xff00) == 0xba00)
        {
            int rm = (int)((h >> 3) & 7);
            int rd = (int)(h & 7);
            uint32_t v = r[rm];
            switch ((h >> 6) & 3)
            {
                case 0:
                    r[rd] = __builtin_bswap32(v);
                    return true;
                case 1:
                    r[rd] = ((v & 0x00ff00ffu) << 8) | ((v >> 8) & 0x00ff00ffu);
                    return true;
                case 3:
                    r[rd] = estendi(((v & 0xff) << 8) | ((v >> 8) & 0xff), 16);
                    return true;
            }
            return false;
        }
        if ((h & 0xfe00) == 0xbc00)
        {
            uint32_t lista = (h & 0xff) | ((h & 0x100) ? 0x8000u : 0u);
            int n = __builtin_popcount(lista);
            uint32_t a = r[13];
            r[13] = a + 4u * (uint32_t)n;
            uint32_t nuovoPc = 0;
            for (int i = 0; i < 16; i++)
            {
                if ((lista >> i) & 1)
                {
                    uint32_t v = rd32(a);
                    a += 4;
                    if (i == 15)
                    {
                        nuovoPc = v;
                    }
                    else
                    {
                        r[i] = v;
                    }
                }
            }
            costo = 1 + n;
            if (lista & 0x8000)
            {
                scriviPcBx(nuovoPc);
                costo += 2;
            }
            return true;
        }
        if ((h & 0xff00) == 0xbe00)
        {
            errore("BKPT", h & 0xff);
            return true;
        }
        if ((h & 0xff00) == 0xbf00)
        {
            if (h & 0xf)
            {
                itStato = h & 0xff;
                return true;
            }
            switch ((h >> 4) & 0xf)
            {
                case 2:
                    if (registroEvento)
                    {
                        registroEvento = false;
                    }
                    else
                    {
                        attesa = true;
                    }
                    return true;
                case 3:
                    attesa = true;
                    daControllare = true;
                    return true;
                case 4:
                    bus->segnalaEvento(indice);
                    return true;
            }
            return true;
        }
        return false;
    }
    if ((h >> 12) == 0xc)
    {
        int rn = (int)((h >> 8) & 7);
        uint32_t lista = h & 0xff;
        int n = __builtin_popcount(lista);
        uint32_t a = r[rn];
        costo = 1 + n;
        if (h & 0x800)
        {
            for (int i = 0; i < 8; i++)
            {
                if ((lista >> i) & 1)
                {
                    r[i] = rd32(a);
                    a += 4;
                }
            }
            if (!((lista >> rn) & 1))
            {
                r[rn] = a;
            }
        }
        else
        {
            for (int i = 0; i < 8; i++)
            {
                if ((lista >> i) & 1)
                {
                    wr32(a, r[i]);
                    a += 4;
                }
            }
            r[rn] = a;
        }
        return true;
    }
    if ((h >> 12) == 0xd)
    {
        int cond = (int)((h >> 8) & 0xf);
        if (cond == 0xe)
        {
            errore("UDF", h & 0xff);
            return true;
        }
        if (cond == 0xf)
        {
            prossimo = pcAtt + 2;
            r[15] = prossimo;
            pendente[11] = true;
            daControllare = true;
            return true;
        }
        if (condizione(cond))
        {
            prossimo = pcAtt + 4 + estendi((h & 0xff) << 1, 9);
            costo = 2;
        }
        return true;
    }
    if ((h >> 11) == 0x1c)
    {
        prossimo = pcAtt + 4 + estendi((h & 0x7ff) << 1, 12);
        costo = 2;
        return true;
    }
    return false;
}

bool CortexM33::aluOp(int op, int rd, int rn, uint32_t a, uint32_t b, bool sf, bool carry)
{
    uint32_t ris = 0;
    bool logico = true;
    bool scrivi = true;
    switch (op)
    {
        case 0:
            ris = a & b;
            if (rd == 15 && sf)
            {
                scrivi = false;
            }
            break;
        case 1:
            ris = a & ~b;
            break;
        case 2:
            ris = (rn == 15) ? b : (a | b);
            break;
        case 3:
            ris = (rn == 15) ? ~b : (a | ~b);
            break;
        case 4:
            ris = a ^ b;
            if (rd == 15 && sf)
            {
                scrivi = false;
            }
            break;
        case 8:
            logico = false;
            ris = somma(a, b, 0, sf);
            if (rd == 15 && sf)
            {
                scrivi = false;
            }
            break;
        case 10:
            logico = false;
            ris = somma(a, b, fC ? 1 : 0, sf);
            break;
        case 11:
            logico = false;
            ris = somma(a, ~b, fC ? 1 : 0, sf);
            break;
        case 13:
            logico = false;
            ris = somma(a, ~b, 1, sf);
            if (rd == 15 && sf)
            {
                scrivi = false;
            }
            break;
        case 14:
            logico = false;
            ris = somma(~a, b, 1, sf);
            break;
        default:
            return false;
    }
    if (logico && sf)
    {
        flagsNZ(ris);
        fC = carry;
    }
    if (scrivi)
    {
        scriviR(rd, ris);
    }
    return true;
}

bool CortexM33::esegui32(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h1 >> 11) & 3;
    uint32_t op2 = (h1 >> 4) & 0x7f;
    if (op1 == 1)
    {
        if ((op2 & 0x64) == 0)
        {
            return caricaSalvaMultiplo(h1, h2);
        }
        if ((op2 & 0x64) == 4)
        {
            return caricaSalvaDoppio(h1, h2);
        }
        if ((op2 & 0x60) == 0x20)
        {
            return dpRegistroScorrimento(h1, h2);
        }
        return coprocessore(h1, h2);
    }
    if (op1 == 2)
    {
        if (h2 & 0x8000)
        {
            return saltiMisc(h1, h2);
        }
        if (op2 & 0x20)
        {
            return dpImmPiano(h1, h2);
        }
        return dpImmModificato(h1, h2);
    }
    if ((op2 & 0x71) == 0x00 || (op2 & 0x67) == 0x01 || (op2 & 0x67) == 0x03 || (op2 & 0x67) == 0x05)
    {
        return caricaSalvaSingolo(h1, h2);
    }
    if ((op2 & 0x70) == 0x20)
    {
        return dpRegistro(h1, h2);
    }
    if ((op2 & 0x78) == 0x30)
    {
        return moltiplica(h1, h2);
    }
    if ((op2 & 0x78) == 0x38)
    {
        return moltiplicaLungo(h1, h2);
    }
    if (op2 & 0x40)
    {
        return coprocessore(h1, h2);
    }
    return false;
}

bool CortexM33::dpImmModificato(uint32_t h1, uint32_t h2)
{
    int op = (int)((h1 >> 5) & 0xf);
    bool sf = (h1 >> 4) & 1;
    int rn = (int)(h1 & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    uint32_t imm12 = (((h1 >> 10) & 1) << 11) | (((h2 >> 12) & 7) << 8) | (h2 & 0xff);
    bool carry = fC;
    uint32_t imm = espandiImm(imm12, carry);
    return aluOp(op, rd, rn, leggiR(rn), imm, sf, carry);
}

bool CortexM33::dpImmPiano(uint32_t h1, uint32_t h2)
{
    int op = (int)((h1 >> 4) & 0x1f);
    int rn = (int)(h1 & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    uint32_t imm3 = (h2 >> 12) & 7;
    uint32_t imm8 = h2 & 0xff;
    uint32_t i = (h1 >> 10) & 1;
    uint32_t imm12 = (i << 11) | (imm3 << 8) | imm8;
    uint32_t sh = (imm3 << 2) | ((h2 >> 6) & 3);
    int bit5 = (int)(h2 & 0x1f);
    switch (op)
    {
        case 0x00:
            if (rn == 15)
            {
                r[rd] = ((pcAtt + 4) & ~3u) + imm12;
            }
            else
            {
                scriviR(rd, leggiR(rn) + imm12);
            }
            return true;
        case 0x04:
            r[rd] = ((h1 & 0xf) << 12) | (i << 11) | (imm3 << 8) | imm8;
            return true;
        case 0x0a:
            if (rn == 15)
            {
                r[rd] = ((pcAtt + 4) & ~3u) - imm12;
            }
            else
            {
                scriviR(rd, leggiR(rn) - imm12);
            }
            return true;
        case 0x0c:
            r[rd] = (r[rd] & 0xffff) | ((((h1 & 0xf) << 12) | (i << 11) | (imm3 << 8) | imm8) << 16);
            return true;
        case 0x10:
        case 0x12:
        {
            bool sat = false;
            int n = bit5 + 1;
            if (op == 0x12 && sh == 0)
            {
                uint32_t v = r[rn];
                int32_t lo = saturaS((int16_t)(v & 0xffff), n, sat);
                int32_t hi = saturaS((int16_t)(v >> 16), n, sat);
                r[rd] = ((uint32_t)lo & 0xffff) | ((uint32_t)hi << 16);
            }
            else
            {
                int64_t v = (op == 0x12) ? (int64_t)((int32_t)r[rn] >> (sh ? sh : 0)) : (int64_t)(int32_t)(r[rn] << sh);
                r[rd] = (uint32_t)saturaS(v, n, sat);
            }
            if (sat)
            {
                fQ = true;
            }
            return true;
        }
        case 0x18:
        case 0x1a:
        {
            bool sat = false;
            int n = bit5;
            if (op == 0x1a && sh == 0)
            {
                uint32_t v = r[rn];
                uint32_t lo = saturaU((int16_t)(v & 0xffff), n, sat);
                uint32_t hi = saturaU((int16_t)(v >> 16), n, sat);
                r[rd] = (lo & 0xffff) | (hi << 16);
            }
            else
            {
                int64_t v = (op == 0x1a) ? (int64_t)((int32_t)r[rn] >> sh) : (int64_t)(int32_t)(r[rn] << sh);
                r[rd] = saturaU(v, n, sat);
            }
            if (sat)
            {
                fQ = true;
            }
            return true;
        }
        case 0x14:
        case 0x1c:
        {
            int lsb = (int)sh;
            int w = bit5 + 1;
            uint32_t v = (r[rn] >> lsb);
            if (w < 32)
            {
                v &= (1u << w) - 1;
            }
            r[rd] = (op == 0x14) ? estendi(v, w) : v;
            return true;
        }
        case 0x16:
        {
            int lsb = (int)sh;
            int msb = bit5;
            if (msb < lsb)
            {
                return true;
            }
            int w = msb - lsb + 1;
            uint32_t m = (w >= 32) ? 0xffffffffu : (((1u << w) - 1) << lsb);
            uint32_t sorg = (rn == 15) ? 0 : (r[rn] << lsb);
            r[rd] = (r[rd] & ~m) | (sorg & m);
            return true;
        }
    }
    return false;
}

bool CortexM33::saltiMisc(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h2 >> 12) & 5;
    uint32_t sbit = (h1 >> 10) & 1;
    if (op1 == 0)
    {
        uint32_t op = (h1 >> 4) & 0x7f;
        if ((op & 0x38) != 0x38)
        {
            uint32_t cond = (h1 >> 6) & 0xf;
            uint32_t imm = (sbit << 20) | (((h2 >> 11) & 1) << 19) | (((h2 >> 13) & 1) << 18) | ((h1 & 0x3f) << 12) | ((h2 & 0x7ff) << 1);
            if (condizione((int)cond))
            {
                prossimo = pcAtt + 4 + estendi(imm, 21);
                costo = 2;
            }
            return true;
        }
        if ((op & 0x7e) == 0x38)
        {
            int rn = (int)(h1 & 0xf);
            uint32_t mask = (h2 >> 10) & 3;
            scriviSpeciale((int)(h2 & 0xff), mask ? mask : 2, r[rn]);
            return true;
        }
        if (op == 0x3a)
        {
            switch (h2 & 0xff)
            {
                case 2:
                    if (registroEvento)
                    {
                        registroEvento = false;
                    }
                    else
                    {
                        attesa = true;
                    }
                    break;
                case 3:
                    attesa = true;
                    daControllare = true;
                    break;
                case 4:
                    bus->segnalaEvento(indice);
                    break;
            }
            return true;
        }
        if (op == 0x3b)
        {
            if (((h2 >> 4) & 0xf) == 2)
            {
                riservaAttiva = false;
            }
            return true;
        }
        if ((op & 0x7e) == 0x3e)
        {
            r[(h2 >> 8) & 0xf] = leggiSpeciale((int)(h2 & 0xff));
            return true;
        }
        if (op == 0x7f && (h2 & 0x7000) == 0x2000)
        {
            errore("UDF", h2 & 0xfff);
            return true;
        }
        return false;
    }
    uint32_t j1 = (h2 >> 13) & 1;
    uint32_t j2 = (h2 >> 11) & 1;
    uint32_t i1 = (~(j1 ^ sbit)) & 1;
    uint32_t i2 = (~(j2 ^ sbit)) & 1;
    uint32_t imm = (sbit << 24) | (i1 << 23) | (i2 << 22) | ((h1 & 0x3ff) << 12) | ((h2 & 0x7ff) << 1);
    uint32_t dest = pcAtt + 4 + estendi(imm, 25);
    if (op1 == 1)
    {
        prossimo = dest;
        costo = 2;
        return true;
    }
    if (op1 == 5)
    {
        r[14] = (pcAtt + 4) | 1;
        prossimo = dest;
        costo = 2;
        return true;
    }
    return false;
}

bool CortexM33::caricaSalvaMultiplo(uint32_t h1, uint32_t h2)
{
    uint32_t op = (h1 >> 7) & 3;
    bool l = (h1 >> 4) & 1;
    bool w = (h1 >> 5) & 1;
    int rn = (int)(h1 & 0xf);
    uint32_t lista = h2 & 0xffff;
    int n = __builtin_popcount(lista);
    uint32_t a;
    uint32_t base = r[rn];
    if (op == 1)
    {
        a = base;
    }
    else if (op == 2)
    {
        a = base - 4u * (uint32_t)n;
    }
    else
    {
        return false;
    }
    uint32_t fine = (op == 1) ? base + 4u * (uint32_t)n : base - 4u * (uint32_t)n;
    costo = 1 + n;
    if (l)
    {
        uint32_t nuovoPc = 0;
        for (int i = 0; i < 16; i++)
        {
            if ((lista >> i) & 1)
            {
                uint32_t v = rd32(a);
                a += 4;
                if (i == 15)
                {
                    nuovoPc = v;
                }
                else
                {
                    r[i] = v;
                }
            }
        }
        if (w && !((lista >> rn) & 1))
        {
            r[rn] = fine;
        }
        if (lista & 0x8000)
        {
            scriviPcBx(nuovoPc);
            costo += 2;
        }
    }
    else
    {
        for (int i = 0; i < 15; i++)
        {
            if ((lista >> i) & 1)
            {
                wr32(a, r[i]);
                a += 4;
            }
        }
        if (w)
        {
            r[rn] = fine;
        }
    }
    return true;
}

bool CortexM33::caricaSalvaDoppio(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h1 >> 7) & 3;
    uint32_t op2 = (h1 >> 4) & 3;
    uint32_t op3 = (h2 >> 4) & 0xf;
    int rn = (int)(h1 & 0xf);
    int rt = (int)((h2 >> 12) & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    costo = 2;
    if (op1 == 0 && op2 == 0)
    {
        if (rt == 15 && (h2 & 0x3f) == 0)
        {
            r[rd] = 0x00400000u | ((h2 & 0x80) ? 0 : 0);
            return true;
        }
        uint32_t a = r[rn] + ((h2 & 0xff) << 2);
        if (riservaAttiva && riservaIndirizzo == a)
        {
            wr32(a, r[rt]);
            r[rd] = 0;
        }
        else
        {
            r[rd] = 1;
        }
        riservaAttiva = false;
        return true;
    }
    if (op1 == 0 && op2 == 1)
    {
        uint32_t a = r[rn] + ((h2 & 0xff) << 2);
        r[rt] = rd32(a);
        riservaAttiva = true;
        riservaIndirizzo = a;
        return true;
    }
    if ((op1 & 2) || (op2 & 2))
    {
        bool p = (h1 >> 8) & 1;
        bool u = (h1 >> 7) & 1;
        bool w = (h1 >> 5) & 1;
        bool l = (h1 >> 4) & 1;
        int rt2 = rd;
        uint32_t imm = (h2 & 0xff) << 2;
        uint32_t base = (rn == 15) ? ((pcAtt + 4) & ~3u) : r[rn];
        uint32_t off = u ? base + imm : base - imm;
        uint32_t a = p ? off : base;
        if (l)
        {
            uint32_t v1 = rd32(a);
            uint32_t v2 = rd32(a + 4);
            r[rt] = v1;
            r[rt2] = v2;
        }
        else
        {
            wr32(a, r[rt]);
            wr32(a + 4, r[rt2]);
        }
        if (w)
        {
            r[rn] = off;
        }
        costo = 3;
        return true;
    }
    if (op1 == 1 && op2 == 0)
    {
        uint32_t a = r[rn];
        int rdS = (int)(h2 & 0xf);
        switch (op3)
        {
            case 4:
            case 5:
            case 0xc:
            case 0xd:
            case 0xe:
                if (riservaAttiva && riservaIndirizzo == a)
                {
                    if (op3 == 4 || op3 == 0xc)
                    {
                        wr8(a, r[rt]);
                    }
                    else if (op3 == 5 || op3 == 0xd)
                    {
                        wr16(a, r[rt]);
                    }
                    else
                    {
                        wr32(a, r[rt]);
                    }
                    r[rdS] = 0;
                }
                else
                {
                    r[rdS] = 1;
                }
                riservaAttiva = false;
                return true;
            case 8:
                wr8(a, r[rt]);
                return true;
            case 9:
                wr16(a, r[rt]);
                return true;
            case 0xa:
                wr32(a, r[rt]);
                return true;
        }
        return false;
    }
    if (op1 == 1 && op2 == 1)
    {
        int rm = (int)(h2 & 0xf);
        uint32_t a = leggiR(rn);
        switch (op3)
        {
            case 0:
            {
                uint32_t k = rd8(a + r[rm]);
                prossimo = pcAtt + 4 + 2 * k;
                costo = 3;
                return true;
            }
            case 1:
            {
                uint32_t k = rd16(a + (r[rm] << 1));
                prossimo = pcAtt + 4 + 2 * k;
                costo = 3;
                return true;
            }
            case 4:
            case 0xc:
                r[rt] = rd8(a);
                if (op3 == 0xc || op3 == 4)
                {
                    riservaAttiva = true;
                    riservaIndirizzo = a;
                }
                return true;
            case 5:
            case 0xd:
                r[rt] = rd16(a);
                riservaAttiva = true;
                riservaIndirizzo = a;
                return true;
            case 0xe:
                r[rt] = rd32(a);
                riservaAttiva = true;
                riservaIndirizzo = a;
                return true;
            case 8:
                r[rt] = rd8(a);
                return true;
            case 9:
                r[rt] = rd16(a);
                return true;
            case 0xa:
                r[rt] = rd32(a);
                return true;
        }
        return false;
    }
    return false;
}

bool CortexM33::dpRegistroScorrimento(uint32_t h1, uint32_t h2)
{
    int op = (int)((h1 >> 5) & 0xf);
    bool sf = (h1 >> 4) & 1;
    int rn = (int)(h1 & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    int rm = (int)(h2 & 0xf);
    int tipo = (int)((h2 >> 4) & 3);
    int imm = (int)((((h2 >> 12) & 7) << 2) | ((h2 >> 6) & 3));
    if (op == 6)
    {
        uint32_t a = r[rn];
        bool c = fC;
        if (tipo == 0)
        {
            uint32_t b = scorri(r[rm], 0, imm, c);
            r[rd] = (a & 0xffff) | (b & 0xffff0000u);
        }
        else
        {
            uint32_t b = scorri(r[rm], 2, imm ? imm : 32, c);
            r[rd] = (a & 0xffff0000u) | (b & 0xffff);
        }
        return true;
    }
    bool c = fC;
    uint32_t b;
    if (tipo == 0)
    {
        b = scorri(leggiR(rm), 0, imm, c);
    }
    else if (tipo == 3 && imm == 0)
    {
        b = scorri(leggiR(rm), 4, 1, c);
    }
    else
    {
        b = scorri(leggiR(rm), tipo, (imm == 0 && tipo != 3) ? 32 : imm, c);
    }
    return aluOp(op, rd, rn, leggiR(rn), b, sf, c);
}

bool CortexM33::caricaSalvaSingolo(uint32_t h1, uint32_t h2)
{
    bool l = (h1 >> 4) & 1;
    int dim = (int)((h1 >> 5) & 3);
    bool segno = (h1 >> 8) & 1;
    int rn = (int)(h1 & 0xf);
    int rt = (int)((h2 >> 12) & 0xf);
    uint32_t a;
    uint32_t nuovaBase = 0;
    bool scriviBase = false;
    if (rn == 15)
    {
        if (!l)
        {
            return false;
        }
        uint32_t base = (pcAtt + 4) & ~3u;
        uint32_t imm = h2 & 0xfff;
        a = ((h1 >> 7) & 1) ? base + imm : base - imm;
    }
    else if ((h1 >> 7) & 1)
    {
        a = r[rn] + (h2 & 0xfff);
    }
    else if (h2 & 0x800)
    {
        bool p = (h2 >> 10) & 1;
        bool u = (h2 >> 9) & 1;
        bool w = (h2 >> 8) & 1;
        uint32_t imm = h2 & 0xff;
        uint32_t off = u ? r[rn] + imm : r[rn] - imm;
        a = p ? off : r[rn];
        if (w)
        {
            scriviBase = true;
            nuovaBase = off;
        }
    }
    else if ((h2 & 0xfc0) == 0)
    {
        a = r[rn] + (r[h2 & 0xf] << ((h2 >> 4) & 3));
    }
    else
    {
        return false;
    }
    costo = 2;
    if (l)
    {
        if (rt == 15 && dim != 2)
        {
            if (scriviBase)
            {
                r[rn] = nuovaBase;
            }
            return true;
        }
        uint32_t v;
        if (dim == 0)
        {
            v = rd8(a);
            if (segno)
            {
                v = estendi(v, 8);
            }
        }
        else if (dim == 1)
        {
            v = rd16(a);
            if (segno)
            {
                v = estendi(v, 16);
            }
        }
        else
        {
            v = rd32(a);
        }
        if (scriviBase)
        {
            r[rn] = nuovaBase;
        }
        if (rt == 15)
        {
            scriviPcBx(v);
            costo = 4;
        }
        else
        {
            r[rt] = v;
        }
    }
    else
    {
        uint32_t v = leggiR(rt);
        if (dim == 0)
        {
            wr8(a, v);
        }
        else if (dim == 1)
        {
            wr16(a, v);
        }
        else
        {
            wr32(a, v);
        }
        if (scriviBase)
        {
            r[rn] = nuovaBase;
        }
    }
    return true;
}

bool CortexM33::dpRegistro(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h1 >> 4) & 0xf;
    uint32_t op2 = (h2 >> 4) & 0xf;
    int rn = (int)(h1 & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    int rm = (int)(h2 & 0xf);
    if ((op1 & 0x8) == 0 && op2 == 0)
    {
        int tipo = (int)((op1 >> 1) & 3);
        bool sf = op1 & 1;
        bool c = fC;
        int n = (int)(r[rm] & 0xff);
        uint32_t ris = (tipo == 3) ? (n ? scorri(r[rn], 3, n, c) : r[rn]) : scorri(r[rn], tipo, n, c);
        r[rd] = ris;
        if (sf)
        {
            flagsNZ(ris);
            fC = c;
        }
        return true;
    }
    if ((op1 & 0x8) == 0 && (op2 & 0x8))
    {
        uint32_t v = ruota(r[rm], (int)((h2 >> 4) & 3) * 8);
        uint32_t add = (rn == 15) ? 0 : r[rn];
        switch (op1)
        {
            case 0:
                r[rd] = add + estendi(v, 16);
                return true;
            case 1:
                r[rd] = add + (v & 0xffff);
                return true;
            case 2:
            {
                uint32_t lo = (rn == 15 ? 0 : (add & 0xffff)) + estendi(v & 0xff, 8);
                uint32_t hi = (rn == 15 ? 0 : (add >> 16)) + estendi((v >> 16) & 0xff, 8);
                r[rd] = (lo & 0xffff) | (hi << 16);
                return true;
            }
            case 3:
            {
                uint32_t lo = (rn == 15 ? 0 : (add & 0xffff)) + (v & 0xff);
                uint32_t hi = (rn == 15 ? 0 : (add >> 16)) + ((v >> 16) & 0xff);
                r[rd] = (lo & 0xffff) | (hi << 16);
                return true;
            }
            case 4:
                r[rd] = add + estendi(v, 8);
                return true;
            case 5:
                r[rd] = add + (v & 0xff);
                return true;
        }
        return false;
    }
    if ((op1 & 0x8) && (op2 & 0x8) == 0)
    {
        uint32_t a = r[rn];
        uint32_t b = r[rm];
        int op = (int)(op1 & 7);
        int tipo = (int)(op2 & 3);
        bool u = (op2 & 4) != 0;
        int64_t ris[4];
        int corsie;
        bool otto = (op == 0 || op == 4);
        corsie = otto ? 4 : 2;
        int larg = otto ? 8 : 16;
        uint32_t gePos = 0;
        for (int k = 0; k < corsie; k++)
        {
            int64_t x;
            int64_t y;
            int64_t xa;
            int64_t ya;
            uint32_t m = (1u << larg) - 1;
            uint32_t ax = (a >> (k * larg)) & m;
            uint32_t by = (b >> (k * larg)) & m;
            if (u)
            {
                x = ax;
                y = by;
            }
            else
            {
                x = (int64_t)(int32_t)estendi(ax, larg);
                y = (int64_t)(int32_t)estendi(by, larg);
            }
            bool somma1 = true;
            if (op == 0 || op == 1)
            {
                somma1 = true;
            }
            else if (op == 4 || op == 5)
            {
                somma1 = false;
            }
            else if (op == 2)
            {
                uint32_t altro = (b >> ((1 - k) * 16)) & 0xffff;
                y = u ? (int64_t)altro : (int64_t)(int32_t)estendi(altro, 16);
                somma1 = (k == 1);
            }
            else if (op == 6)
            {
                uint32_t altro = (b >> ((1 - k) * 16)) & 0xffff;
                y = u ? (int64_t)altro : (int64_t)(int32_t)estendi(altro, 16);
                somma1 = (k == 0);
            }
            else
            {
                return false;
            }
            xa = x;
            ya = y;
            int64_t v = somma1 ? xa + ya : xa - ya;
            if (tipo == 0)
            {
                bool g = u ? (somma1 ? (v >= (1ll << larg)) : (v >= 0)) : (v >= 0);
                if (g)
                {
                    gePos |= (otto ? 1u : 3u) << (k * (otto ? 1 : 2));
                }
                ris[k] = v;
            }
            else if (tipo == 1)
            {
                bool sat = false;
                ris[k] = u ? (int64_t)saturaU(v, larg, sat) : (int64_t)saturaS(v, larg, sat);
            }
            else if (tipo == 2)
            {
                ris[k] = v >> 1;
            }
            else
            {
                return false;
            }
        }
        uint32_t out = 0;
        for (int k = 0; k < corsie; k++)
        {
            out |= ((uint32_t)ris[k] & ((1u << larg) - 1)) << (k * larg);
        }
        r[rd] = out;
        if (tipo == 0)
        {
            ge = gePos;
        }
        return true;
    }
    if ((op1 & 0xc) == 0x8 && (op2 & 0xc) == 0x8)
    {
        uint32_t o1 = op1 & 3;
        uint32_t o2 = op2 & 3;
        if (o1 == 0)
        {
            int64_t a = (int32_t)r[rm];
            int64_t b = (int32_t)r[rn];
            bool sat = false;
            if (o2 & 1)
            {
                b = saturaS(2 * b, 32, sat);
            }
            int64_t v = (o2 & 2) ? a - b : a + b;
            r[rd] = (uint32_t)saturaS(v, 32, sat);
            if (sat)
            {
                fQ = true;
            }
            return true;
        }
        if (o1 == 1)
        {
            uint32_t v = r[rm];
            switch (o2)
            {
                case 0:
                    r[rd] = __builtin_bswap32(v);
                    return true;
                case 1:
                    r[rd] = ((v & 0x00ff00ffu) << 8) | ((v >> 8) & 0x00ff00ffu);
                    return true;
                case 2:
                {
                    uint32_t x = 0;
                    for (int i = 0; i < 32; i++)
                    {
                        x |= ((v >> i) & 1) << (31 - i);
                    }
                    r[rd] = x;
                    return true;
                }
                case 3:
                    r[rd] = estendi(((v & 0xff) << 8) | ((v >> 8) & 0xff), 16);
                    return true;
            }
        }
        if (o1 == 2 && o2 == 0)
        {
            uint32_t x = 0;
            for (int k = 0; k < 4; k++)
            {
                uint32_t m = 0xffu << (8 * k);
                x |= ((ge >> k) & 1) ? (r[rn] & m) : (r[rm] & m);
            }
            r[rd] = x;
            return true;
        }
        if (o1 == 3 && o2 == 0)
        {
            r[rd] = r[rm] ? (uint32_t)__builtin_clz(r[rm]) : 32u;
            return true;
        }
    }
    return false;
}

bool CortexM33::moltiplica(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h1 >> 4) & 7;
    uint32_t op2 = (h2 >> 4) & 3;
    int rn = (int)(h1 & 0xf);
    int ra = (int)((h2 >> 12) & 0xf);
    int rd = (int)((h2 >> 8) & 0xf);
    int rm = (int)(h2 & 0xf);
    uint32_t a = r[rn];
    uint32_t b = r[rm];
    uint32_t acc = (ra == 15) ? 0 : r[ra];
    switch (op1)
    {
        case 0:
            if (op2 == 0)
            {
                r[rd] = a * b + acc;
            }
            else if (op2 == 1)
            {
                r[rd] = r[ra] - a * b;
            }
            else
            {
                return false;
            }
            return true;
        case 1:
        {
            int32_t x = (op2 & 2) ? (int32_t)a >> 16 : (int32_t)(int16_t)a;
            int32_t y = (op2 & 1) ? (int32_t)b >> 16 : (int32_t)(int16_t)b;
            int64_t v = (int64_t)x * y;
            if (ra != 15)
            {
                v += (int32_t)acc;
                if (v != (int32_t)v)
                {
                    fQ = true;
                }
            }
            r[rd] = (uint32_t)v;
            return true;
        }
        case 2:
        case 4:
        {
            if (op2 & 2)
            {
                return false;
            }
            uint32_t bb = (op2 & 1) ? ruota(b, 16) : b;
            int64_t p1 = (int64_t)(int16_t)a * (int16_t)bb;
            int64_t p2 = (int64_t)((int32_t)a >> 16) * ((int32_t)bb >> 16);
            int64_t v = (op1 == 2) ? p1 + p2 : p1 - p2;
            if (ra != 15)
            {
                v += (int32_t)acc;
            }
            if (v != (int32_t)v)
            {
                fQ = true;
            }
            r[rd] = (uint32_t)v;
            return true;
        }
        case 3:
        {
            if (op2 & 2)
            {
                return false;
            }
            int64_t y = (op2 & 1) ? ((int32_t)b >> 16) : (int16_t)b;
            int64_t v = ((int64_t)(int32_t)a * y) >> 16;
            if (ra != 15)
            {
                v += (int32_t)acc;
                if (v != (int32_t)v)
                {
                    fQ = true;
                }
            }
            r[rd] = (uint32_t)v;
            return true;
        }
        case 5:
        case 6:
        {
            if (op2 & 2)
            {
                return false;
            }
            int64_t p = (int64_t)(int32_t)a * (int32_t)b;
            int64_t v;
            if (op1 == 5)
            {
                v = (ra == 15 ? 0 : ((int64_t)(int32_t)acc << 32)) + p;
            }
            else
            {
                v = ((int64_t)(int32_t)acc << 32) - p;
            }
            if (op2 & 1)
            {
                v += 0x80000000ll;
            }
            r[rd] = (uint32_t)(v >> 32);
            return true;
        }
        case 7:
        {
            if (op2 != 0)
            {
                return false;
            }
            uint32_t sum = 0;
            for (int k = 0; k < 4; k++)
            {
                int x = (int)((a >> (8 * k)) & 0xff);
                int y = (int)((b >> (8 * k)) & 0xff);
                sum += (uint32_t)(x > y ? x - y : y - x);
            }
            r[rd] = sum + acc;
            return true;
        }
    }
    return false;
}

bool CortexM33::moltiplicaLungo(uint32_t h1, uint32_t h2)
{
    uint32_t op1 = (h1 >> 4) & 7;
    uint32_t op2 = (h2 >> 4) & 0xf;
    int rn = (int)(h1 & 0xf);
    int rlo = (int)((h2 >> 12) & 0xf);
    int rhi = (int)((h2 >> 8) & 0xf);
    int rm = (int)(h2 & 0xf);
    uint32_t a = r[rn];
    uint32_t b = r[rm];
    uint64_t acc = ((uint64_t)r[rhi] << 32) | r[rlo];
    uint64_t v;
    costo = 2;
    switch (op1)
    {
        case 0:
            if (op2 != 0)
            {
                return false;
            }
            v = (uint64_t)((int64_t)(int32_t)a * (int32_t)b);
            break;
        case 1:
            if (op2 != 0xf)
            {
                return false;
            }
            if (b == 0)
            {
                r[rhi] = 0;
            }
            else if (a == 0x80000000u && b == 0xffffffffu)
            {
                r[rhi] = 0x80000000u;
            }
            else
            {
                r[rhi] = (uint32_t)((int32_t)a / (int32_t)b);
            }
            costo = 6;
            return true;
        case 2:
            if (op2 != 0)
            {
                return false;
            }
            v = (uint64_t)a * b;
            break;
        case 3:
            if (op2 != 0xf)
            {
                return false;
            }
            r[rhi] = b ? a / b : 0;
            costo = 6;
            return true;
        case 4:
            if (op2 == 0)
            {
                v = acc + (uint64_t)((int64_t)(int32_t)a * (int32_t)b);
            }
            else if ((op2 & 0xc) == 0x8)
            {
                int32_t x = (op2 & 2) ? (int32_t)a >> 16 : (int32_t)(int16_t)a;
                int32_t y = (op2 & 1) ? (int32_t)b >> 16 : (int32_t)(int16_t)b;
                v = acc + (uint64_t)((int64_t)x * y);
            }
            else if ((op2 & 0xe) == 0xc)
            {
                uint32_t bb = (op2 & 1) ? ruota(b, 16) : b;
                int64_t p1 = (int64_t)(int16_t)a * (int16_t)bb;
                int64_t p2 = (int64_t)((int32_t)a >> 16) * ((int32_t)bb >> 16);
                v = acc + (uint64_t)(p1 + p2);
            }
            else
            {
                return false;
            }
            break;
        case 5:
            if ((op2 & 0xe) == 0xc)
            {
                uint32_t bb = (op2 & 1) ? ruota(b, 16) : b;
                int64_t p1 = (int64_t)(int16_t)a * (int16_t)bb;
                int64_t p2 = (int64_t)((int32_t)a >> 16) * ((int32_t)bb >> 16);
                v = acc + (uint64_t)(p1 - p2);
            }
            else
            {
                return false;
            }
            break;
        case 6:
            if (op2 == 0)
            {
                v = acc + (uint64_t)a * b;
            }
            else if (op2 == 6)
            {
                v = (uint64_t)a * b + r[rlo] + r[rhi];
            }
            else
            {
                return false;
            }
            break;
        default:
            return false;
    }
    r[rlo] = (uint32_t)v;
    r[rhi] = (uint32_t)(v >> 32);
    return true;
}
