#include "rp_m33.h"

#include <cmath>
#include <cstring>

static inline float aFloat(uint32_t v)
{
    float f;
    std::memcpy(&f, &v, 4);
    return f;
}

static inline uint32_t daFloat(float f)
{
    uint32_t v;
    std::memcpy(&v, &f, 4);
    return v;
}

static inline double aDouble(uint32_t lo, uint32_t hi)
{
    uint64_t v = ((uint64_t)hi << 32) | lo;
    double d;
    std::memcpy(&d, &v, 8);
    return d;
}

static inline uint64_t daDouble(double d)
{
    uint64_t v;
    std::memcpy(&v, &d, 8);
    return v;
}

static int32_t aInt32(double x, bool arrotonda)
{
    if (std::isnan(x))
    {
        return 0;
    }
    double t = arrotonda ? std::nearbyint(x) : std::trunc(x);
    if (t >= 2147483647.0)
    {
        return 2147483647;
    }
    if (t <= -2147483648.0)
    {
        return (int32_t)0x80000000u;
    }
    return (int32_t)t;
}

static uint32_t aUint32(double x, bool arrotonda)
{
    if (std::isnan(x))
    {
        return 0;
    }
    double t = arrotonda ? std::nearbyint(x) : std::trunc(x);
    if (t >= 4294967295.0)
    {
        return 0xffffffffu;
    }
    if (t <= 0)
    {
        return 0;
    }
    return (uint32_t)t;
}

static uint32_t confronto(double a, double b)
{
    if (std::isnan(a) || std::isnan(b))
    {
        return 0x30000000u;
    }
    if (a == b)
    {
        return 0x60000000u;
    }
    if (a < b)
    {
        return 0x80000000u;
    }
    return 0x20000000u;
}

float CortexM33::sf(int n) const
{
    return aFloat(s[n & 31]);
}

void CortexM33::ssf(int n, float v)
{
    uint32_t b = daFloat(v);
    if ((fpscr & (1u << 25)) && std::isnan(v))
    {
        b = 0x7fc00000u;
    }
    s[n & 31] = b;
}

void CortexM33::fpFlag(uint32_t nzcv)
{
    fpscr = (fpscr & 0x0fffffffu) | (nzcv & 0xf0000000u);
}

void CortexM33::usaFp()
{
    if (fpccr & 0x80000000u)
    {
        fpca = true;
    }
}

bool CortexM33::gpioc(bool lettura, bool doppio, int opc1, int crm, int rt, int rt2)
{
    static const uint32_t scritture[2][4] = {{0x010, 0x028, 0x018, 0x020}, {0x030, 0x048, 0x038, 0x040}};
    if (lettura)
    {
        uint32_t lo;
        uint32_t hi;
        int gruppo = crm & 0xc;
        if (gruppo == 0)
        {
            lo = bus->leggi32(indice, 0xd0000010);
            hi = bus->leggi32(indice, 0xd0000014);
        }
        else if (gruppo == 4)
        {
            lo = bus->leggi32(indice, 0xd0000030);
            hi = bus->leggi32(indice, 0xd0000034);
        }
        else
        {
            lo = bus->leggi32(indice, 0xd0000004);
            hi = bus->leggi32(indice, 0xd0000008);
        }
        if (doppio)
        {
            r[rt] = lo;
            r[rt2] = hi;
        }
        else
        {
            uint32_t v = (crm & 1) ? hi : lo;
            if (rt == 15)
            {
                impostaApsr(v, false);
            }
            else
            {
                r[rt] = v;
            }
        }
        return true;
    }
    int oe = (crm & 4) ? 1 : 0;
    if (!doppio)
    {
        if (opc1 < 4)
        {
            uint32_t ind = scritture[oe][opc1] + ((crm & 1) ? 4u : 0u);
            bus->scrivi32(indice, 0xd0000000u + ind, r[rt]);
            return true;
        }
        uint32_t pin = r[rt];
        uint32_t m = 1u << (pin & 31);
        uint32_t alto = (pin >= 32) ? 4u : 0u;
        static const int mappa[8] = {0, 0, 0, 0, 0, 1, 2, 3};
        bus->scrivi32(indice, 0xd0000000u + scritture[oe][mappa[opc1]] + alto, m);
        return true;
    }
    if (opc1 < 4)
    {
        bus->scrivi32(indice, 0xd0000000u + scritture[oe][opc1], r[rt]);
        bus->scrivi32(indice, 0xd0000000u + scritture[oe][opc1] + 4, r[rt2]);
        return true;
    }
    if (opc1 < 8)
    {
        uint32_t pin = r[rt];
        bool val = r[rt2] != 0;
        uint32_t m = 1u << (pin & 31);
        uint32_t alto = (pin >= 32) ? 4u : 0u;
        if (opc1 == 4)
        {
            bus->scrivi32(indice, 0xd0000000u + scritture[oe][val ? 2 : 3] + alto, m);
        }
        else if (val)
        {
            static const int mappa[8] = {0, 0, 0, 0, 0, 1, 2, 3};
            bus->scrivi32(indice, 0xd0000000u + scritture[oe][mappa[opc1]] + alto, m);
        }
        return true;
    }
    if (opc1 < 12)
    {
        uint32_t val = r[rt];
        uint32_t idx = r[rt2] & 1;
        bus->scrivi32(indice, 0xd0000000u + scritture[oe][opc1 - 8] + 4 * idx, val);
        return true;
    }
    return false;
}

bool CortexM33::dcp(int tipo, int opc1, int opc2, int crn, int crm, int rt, int rt2)
{
    (void)crn;
    if (tipo == 4)
    {
        if (crm == 0 && opc2 == 1)
        {
            if (rt == 15)
            {
                impostaApsr(0, false);
            }
            else
            {
                r[rt] = 0;
            }
            return true;
        }
        tipo = 3;
    }
    switch (tipo)
    {
        case 0:
            if (opc1 == 8)
            {
                if (opc2 == 3)
                {
                    dcpArrotonda = true;
                }
                else if (opc2 == 2)
                {
                    dcpArrotonda = false;
                }
            }
            return true;
        case 1:
        {
            uint32_t lo = r[rt];
            uint32_t hi = r[rt2];
            switch (opc1)
            {
                case 1:
                    if (crm == 0)
                    {
                        dcpX = aDouble(lo, hi);
                        dcpSoloX = false;
                    }
                    else if (crm == 1)
                    {
                        dcpY = aDouble(lo, hi);
                    }
                    else if (crm == 2)
                    {
                        dcpX = aFloat(lo);
                        dcpY = aFloat(hi);
                        dcpSoloX = false;
                    }
                    break;
                case 6:
                    dcpX = (double)lo;
                    dcpSoloX = true;
                    break;
                case 7:
                    dcpX = (double)(int32_t)lo;
                    dcpSoloX = true;
                    break;
                case 8:
                    dcpX = aDouble(lo, hi);
                    dcpSoloX = true;
                    dcpArrotonda = false;
                    break;
                case 9:
                    dcpX = aFloat(lo);
                    dcpSoloX = true;
                    dcpArrotonda = false;
                    break;
            }
            return true;
        }
        case 2:
        {
            double v = 0;
            bool risultato = crm == 0;
            if (risultato)
            {
                switch (opc1 | 1)
                {
                    case 1:
                        v = dcpX + dcpY;
                        break;
                    case 3:
                        v = dcpSoloX ? dcpX : dcpX - dcpY;
                        break;
                    case 5:
                        v = dcpX * dcpY;
                        break;
                    case 7:
                        v = dcpX / dcpY;
                        break;
                    case 9:
                        v = std::sqrt(dcpX);
                        break;
                    case 11:
                        v = dcpX;
                        break;
                }
            }
            uint64_t b = daDouble(v);
            if (std::isnan(v))
            {
                b = 0x7ff8000000000000ull;
            }
            r[rt] = (uint32_t)b;
            r[rt2] = (uint32_t)(b >> 32);
            costo = 3;
            return true;
        }
        case 3:
        {
            uint32_t v = 0;
            if (crm == 0)
            {
                if (opc2 == 1)
                {
                    v = confronto(dcpX, dcpY);
                }
                else
                {
                    v = 0;
                }
            }
            else if (crm == 2)
            {
                float x = (float)dcpX;
                float y = (float)dcpY;
                float f = 0;
                switch (opc2)
                {
                    case 0:
                        f = x + y;
                        break;
                    case 1:
                        f = dcpSoloX ? (float)dcpX : x - y;
                        break;
                    case 2:
                        f = x * y;
                        break;
                    case 3:
                        f = x / y;
                        break;
                    case 4:
                        f = std::sqrt(x);
                        break;
                    case 5:
                        f = (float)dcpX;
                        break;
                }
                v = std::isnan(f) ? 0x7fc00000u : daFloat(f);
            }
            else if (crm == 3)
            {
                v = (opc2 == 0) ? (uint32_t)aInt32(dcpX, dcpArrotonda) : aUint32(dcpX, dcpArrotonda);
            }
            if (rt == 15)
            {
                impostaApsr(v, false);
            }
            else
            {
                r[rt] = v;
            }
            return true;
        }
    }
    return false;
}

bool CortexM33::coprocessore(uint32_t h1, uint32_t h2)
{
    int cp = (int)((h2 >> 8) & 0xf);
    bool due = (h1 >> 12) & 1;
    uint32_t forma = (h1 >> 8) & 0xf;
    if (cp == 10 || cp == 11)
    {
        if (due)
        {
            return fpDati(h1, h2);
        }
        if (forma == 0xe)
        {
            return (h2 & 0x10) ? fpTrasferimento(h1, h2) : fpDati(h1, h2);
        }
        if ((h1 & 0x0fe0) == 0x0c40)
        {
            return fpTrasferimento(h1, h2);
        }
        if ((forma & 0xe) == 0xc)
        {
            return fpCaricaSalva(h1, h2);
        }
        return false;
    }
    int rt = (int)((h2 >> 12) & 0xf);
    if (forma == 0xe)
    {
        int opc2 = (int)((h2 >> 5) & 7);
        int crm = (int)(h2 & 0xf);
        int crn = (int)(h1 & 0xf);
        if (!(h2 & 0x10))
        {
            int opc1 = (int)((h1 >> 4) & 0xf);
            if (cp == 4 || cp == 5)
            {
                return dcp(0, opc1, opc2, crn, crm, 0, 0);
            }
            return cp == 7;
        }
        bool lettura = (h1 >> 4) & 1;
        int opc1 = (int)((h1 >> 5) & 7);
        if (cp == 0)
        {
            return gpioc(lettura, false, opc1, crm, rt, 0);
        }
        if (cp == 4 || cp == 5)
        {
            if (!lettura)
            {
                return true;
            }
            return dcp(due ? 4 : 3, opc1, opc2, crn, crm, rt, 0);
        }
        if (cp == 7)
        {
            if (lettura)
            {
                if (rt == 15)
                {
                    impostaApsr(0, false);
                }
                else
                {
                    r[rt] = 0;
                }
            }
            return true;
        }
        return false;
    }
    if ((h1 & 0x0fe0) == 0x0c40)
    {
        bool lettura = (h1 >> 4) & 1;
        int rt2 = (int)(h1 & 0xf);
        int opc1 = (int)((h2 >> 4) & 0xf);
        int crm = (int)(h2 & 0xf);
        if (cp == 0)
        {
            return gpioc(lettura, true, opc1, crm, rt, rt2);
        }
        if (cp == 4 || cp == 5)
        {
            return dcp(lettura ? 2 : 1, opc1, 0, 0, crm, rt, rt2);
        }
        if (cp == 7)
        {
            if (lettura)
            {
                r[rt] = 0;
                r[rt2] = 0;
            }
            return true;
        }
        return false;
    }
    return false;
}

bool CortexM33::fpTrasferimento(uint32_t h1, uint32_t h2)
{
    usaFp();
    int rt = (int)((h2 >> 12) & 0xf);
    if ((h1 & 0x0fe0) == 0x0c40)
    {
        bool aCore = (h1 >> 4) & 1;
        int rt2 = (int)(h1 & 0xf);
        int vm = (int)(h2 & 0xf);
        int m = (int)((h2 >> 5) & 1);
        int sm = ((h2 >> 8) & 1) ? 2 * (vm | (m << 4)) : ((vm << 1) | m);
        if (aCore)
        {
            r[rt] = s[sm & 31];
            r[rt2] = s[(sm + 1) & 31];
        }
        else
        {
            s[sm & 31] = r[rt];
            s[(sm + 1) & 31] = r[rt2];
        }
        return true;
    }
    int opc1 = (int)((h1 >> 5) & 7);
    bool aCore = (h1 >> 4) & 1;
    if (opc1 == 0 && !((h2 >> 8) & 1))
    {
        int sn = (int)(((h1 & 0xf) << 1) | ((h2 >> 7) & 1));
        if (aCore)
        {
            r[rt] = s[sn];
        }
        else
        {
            s[sn] = r[rt];
        }
        return true;
    }
    if (opc1 == 7 && (h1 & 0xf) == 1)
    {
        if (aCore)
        {
            if (rt == 15)
            {
                fN = (fpscr >> 31) & 1;
                fZ = (fpscr >> 30) & 1;
                fC = (fpscr >> 29) & 1;
                fV = (fpscr >> 28) & 1;
            }
            else
            {
                r[rt] = fpscr;
            }
        }
        else
        {
            fpscr = r[rt] & 0xf7c0009fu;
        }
        return true;
    }
    if ((opc1 & 4) == 0 && ((h2 >> 8) & 1))
    {
        int d = (int)((h1 & 0xf) | (((h2 >> 7) & 1) << 4));
        int idx = (int)((h1 >> 5) & 1);
        int sn = 2 * d + idx;
        if (aCore)
        {
            r[rt] = s[sn & 31];
        }
        else
        {
            s[sn & 31] = r[rt];
        }
        return true;
    }
    return false;
}

bool CortexM33::fpCaricaSalva(uint32_t h1, uint32_t h2)
{
    usaFp();
    bool p = (h1 >> 8) & 1;
    bool u = (h1 >> 7) & 1;
    int dbit = (int)((h1 >> 6) & 1);
    bool w = (h1 >> 5) & 1;
    bool l = (h1 >> 4) & 1;
    int rn = (int)(h1 & 0xf);
    int vd = (int)((h2 >> 12) & 0xf);
    bool doppio = (h2 >> 8) & 1;
    uint32_t imm8 = h2 & 0xff;
    int primo = doppio ? 2 * (vd | (dbit << 4)) : ((vd << 1) | dbit);
    if (p && !w)
    {
        uint32_t base = (rn == 15) ? ((pcAtt + 4) & ~3u) : r[rn];
        uint32_t a = u ? base + imm8 * 4 : base - imm8 * 4;
        int n = doppio ? 2 : 1;
        for (int k = 0; k < n; k++)
        {
            if (l)
            {
                s[(primo + k) & 31] = rd32(a + 4u * (uint32_t)k);
            }
            else
            {
                wr32(a + 4u * (uint32_t)k, s[(primo + k) & 31]);
            }
        }
        costo = 2;
        return true;
    }
    int parole = (int)imm8;
    if (doppio)
    {
        parole &= ~1;
    }
    uint32_t base = r[rn];
    uint32_t a;
    if (!p && u)
    {
        a = base;
        if (w)
        {
            r[rn] = base + 4u * (uint32_t)parole;
        }
    }
    else if (p && !u && w)
    {
        a = base - 4u * (uint32_t)parole;
        r[rn] = a;
    }
    else
    {
        return false;
    }
    for (int k = 0; k < parole; k++)
    {
        if (l)
        {
            s[(primo + k) & 31] = rd32(a + 4u * (uint32_t)k);
        }
        else
        {
            wr32(a + 4u * (uint32_t)k, s[(primo + k) & 31]);
        }
    }
    costo = 1 + parole;
    return true;
}

bool CortexM33::fpDati(uint32_t h1, uint32_t h2)
{
    usaFp();
    bool doppio = (h2 >> 8) & 1;
    int dbit = (int)((h1 >> 6) & 1);
    int nbit = (int)((h2 >> 7) & 1);
    int mbit = (int)((h2 >> 5) & 1);
    int vd = (int)((h2 >> 12) & 0xf);
    int vn = (int)(h1 & 0xf);
    int vm = (int)(h2 & 0xf);
    int sd = (vd << 1) | dbit;
    int sn = (vn << 1) | nbit;
    int sm = (vm << 1) | mbit;
    if (doppio)
    {
        return false;
    }
    if ((h1 >> 12) & 1)
    {
        if ((h1 & 0x0f80) == 0x0e00)
        {
            int cc = (int)((h1 >> 4) & 3);
            bool c;
            switch (cc)
            {
                case 0:
                    c = fZ;
                    break;
                case 1:
                    c = fV;
                    break;
                case 2:
                    c = fN == fV;
                    break;
                default:
                    c = !fZ && fN == fV;
                    break;
            }
            s[sd] = c ? s[sn] : s[sm];
            return true;
        }
        if ((h1 & 0x0fb0) == 0x0e80 && !(h2 & 0x10))
        {
            float a = sf(sn);
            float b = sf(sm);
            ssf(sd, (h2 & 0x40) ? std::fmin(a, b) : std::fmax(a, b));
            return true;
        }
        if ((h1 & 0x0fbc) == 0x0ebc && (h2 & 0x50) == 0x40)
        {
            int rm = (int)(h1 & 3);
            float x = sf(sm);
            float t;
            switch (rm)
            {
                case 0:
                    t = std::round(x);
                    break;
                case 1:
                    t = std::nearbyint(x);
                    break;
                case 2:
                    t = std::ceil(x);
                    break;
                default:
                    t = std::floor(x);
                    break;
            }
            bool segno = (h2 >> 7) & 1;
            s[sd] = segno ? (uint32_t)aInt32(t, false) : aUint32(t, false);
            return true;
        }
        if ((h1 & 0x0fbc) == 0x0eb8 && (h2 & 0xd0) == 0x40)
        {
            int rm = (int)(h1 & 3);
            float x = sf(sm);
            float t;
            switch (rm)
            {
                case 0:
                    t = std::round(x);
                    break;
                case 1:
                    t = std::nearbyint(x);
                    break;
                case 2:
                    t = std::ceil(x);
                    break;
                default:
                    t = std::floor(x);
                    break;
            }
            ssf(sd, t);
            return true;
        }
        return false;
    }
    int opc1 = (int)((h1 >> 4) & 0xb);
    bool op = (h2 >> 6) & 1;
    float n = sf(sn);
    float m = sf(sm);
    float d = sf(sd);
    switch (opc1)
    {
        case 0x0:
        {
            float p = n * m;
            ssf(sd, op ? d - p : d + p);
            costo = 3;
            return true;
        }
        case 0x1:
        {
            float p = n * m;
            ssf(sd, op ? -d - p : -d + p);
            costo = 3;
            return true;
        }
        case 0x2:
            ssf(sd, op ? -(n * m) : n * m);
            return true;
        case 0x3:
            ssf(sd, op ? n - m : n + m);
            return true;
        case 0x8:
            if (op)
            {
                return false;
            }
            ssf(sd, n / m);
            costo = 14;
            return true;
        case 0x9:
            ssf(sd, op ? std::fma(-n, m, -d) : std::fma(n, m, -d));
            costo = 3;
            return true;
        case 0xa:
            ssf(sd, op ? std::fma(-n, m, d) : std::fma(n, m, d));
            costo = 3;
            return true;
        case 0xb:
            break;
        default:
            return false;
    }
    int opc2 = vn;
    int opc3 = (int)((h2 >> 6) & 3);
    if (!(opc3 & 1))
    {
        uint32_t imm8 = ((h1 & 0xf) << 4) | (h2 & 0xf);
        uint32_t b6 = (imm8 >> 6) & 1;
        uint32_t v = ((imm8 >> 7) << 31) | ((b6 ^ 1) << 30) | (b6 ? 0x3e000000u : 0u) | (((imm8 >> 4) & 3) << 23) | ((imm8 & 0xf) << 19);
        s[sd] = v;
        return true;
    }
    switch (opc2)
    {
        case 0:
            if (opc3 == 1)
            {
                s[sd] = s[sm];
            }
            else
            {
                s[sd] = s[sm] & 0x7fffffffu;
            }
            return true;
        case 1:
            if (opc3 == 1)
            {
                s[sd] = s[sm] ^ 0x80000000u;
            }
            else
            {
                ssf(sd, std::sqrt(m));
                costo = 14;
            }
            return true;
        case 4:
        case 5:
        {
            float b = (opc2 == 5) ? 0.0f : m;
            float a = d;
            uint32_t f;
            if (std::isnan(a) || std::isnan(b))
            {
                f = 0x30000000u;
            }
            else if (a == b)
            {
                f = 0x60000000u;
            }
            else if (a < b)
            {
                f = 0x80000000u;
            }
            else
            {
                f = 0x20000000u;
            }
            fpFlag(f);
            return true;
        }
        case 6:
        case 7:
        {
            float t;
            if (opc2 == 6 && opc3 == 3)
            {
                t = std::trunc(m);
            }
            else
            {
                t = std::nearbyint(m);
            }
            ssf(sd, t);
            return true;
        }
        case 8:
        {
            bool segno = (h2 >> 7) & 1;
            ssf(sd, segno ? (float)(int32_t)s[sm] : (float)s[sm]);
            return true;
        }
        case 0xc:
        case 0xd:
        {
            bool segno = opc2 & 1;
            bool zero = (h2 >> 7) & 1;
            bool arrot = !zero;
            uint32_t rmode = (fpscr >> 22) & 3;
            double x = (double)m;
            if (arrot && rmode != 0)
            {
                x = rmode == 1 ? std::ceil(x) : (rmode == 2 ? std::floor(x) : std::trunc(x));
                arrot = false;
            }
            s[sd] = segno ? (uint32_t)aInt32(x, arrot) : aUint32(x, arrot);
            return true;
        }
        case 0xa:
        case 0xb:
        case 0xe:
        case 0xf:
        {
            bool aFisso = (opc2 & 4) != 0;
            bool nonSegno = opc2 & 1;
            bool sx = (h2 >> 7) & 1;
            int dimBit = sx ? 32 : 16;
            int imm = (int)(((h2 & 0xf) << 1) | ((h2 >> 5) & 1));
            int frac = dimBit - imm;
            if (aFisso)
            {
                double x = std::trunc((double)d * std::ldexp(1.0, frac));
                uint32_t v;
                if (nonSegno)
                {
                    v = aUint32(x, false);
                    if (dimBit == 16 && v > 0xffff)
                    {
                        v = 0xffff;
                    }
                }
                else
                {
                    int32_t k = aInt32(x, false);
                    if (dimBit == 16)
                    {
                        k = k > 32767 ? 32767 : (k < -32768 ? -32768 : k);
                        v = (uint32_t)k & 0xffff;
                    }
                    else
                    {
                        v = (uint32_t)k;
                    }
                }
                s[sd] = v;
            }
            else
            {
                uint32_t raw = s[sd];
                double x;
                if (dimBit == 16)
                {
                    x = nonSegno ? (double)(raw & 0xffff) : (double)(int16_t)(raw & 0xffff);
                }
                else
                {
                    x = nonSegno ? (double)raw : (double)(int32_t)raw;
                }
                ssf(sd, (float)(x * std::ldexp(1.0, -frac)));
            }
            return true;
        }
    }
    return false;
}
