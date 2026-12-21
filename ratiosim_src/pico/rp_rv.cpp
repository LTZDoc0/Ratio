#include "rp_rv.h"

#include <cstdio>

static inline int32_t sx(uint32_t v, int bit)
{
    int s = 32 - bit;
    return (int32_t)(v << s) >> s;
}

static inline uint32_t rol32(uint32_t v, uint32_t n)
{
    n &= 31;
    return n ? (v << n) | (v >> (32 - n)) : v;
}

static inline uint32_t ror32(uint32_t v, uint32_t n)
{
    n &= 31;
    return n ? (v >> n) | (v << (32 - n)) : v;
}

static const int REG_S[8] = {8, 9, 18, 19, 20, 21, 22, 23};

Hazard3::Hazard3(Bus *b, int n) : Processore(b, n)
{
    reset(0);
}

void Hazard3::reset(uint32_t vtor)
{
    for (int i = 0; i < 32; i++)
    {
        x[i] = 0;
    }
    pcr = vtor;
    mstatus = 0x1800;
    mie = 0;
    mtvec = 0;
    mscratch = 0;
    mepc = 0;
    mcause = 0;
    mtval = 0;
    mcountinhibit = 0;
    meicontext = 0x8000;
    msleep = 0;
    for (int i = 0; i < 4; i++)
    {
        pmpcfg[i] = 0;
    }
    for (int i = 0; i < 16; i++)
    {
        pmpaddr[i] = 0;
    }
    tdata[0] = tdata[1] = tdata[2] = 0;
    mcycle = 0;
    minstret = 0;
    irqAbilitati = 0;
    irqForzati = 0;
    for (int i = 0; i < 64; i++)
    {
        prio[i] = 0;
    }
    attesa = false;
    bloccoH3 = false;
    eventoH3 = false;
    riservaAttiva = false;
    cicli = 0;
    ultimoErrore.clear();
}

void Hazard3::avvia(uint32_t pc, uint32_t sp, uint32_t vtor)
{
    reset(pc);
    x[2] = sp;
    if (vtor)
    {
        mtvec = vtor;
    }
}

uint32_t Hazard3::registro(int n) const
{
    if (n >= 0 && n < 32)
    {
        return x[n];
    }
    if (n == 32)
    {
        return pcr;
    }
    if (n == 33)
    {
        return mstatus;
    }
    if (n == 34)
    {
        return mcause;
    }
    if (n == 35)
    {
        return mepc;
    }
    return 0;
}

void Hazard3::impostaRegistro(int n, uint32_t v)
{
    if (n > 0 && n < 32)
    {
        x[n] = v;
    }
    else if (n == 32)
    {
        pcr = v;
    }
}

void Hazard3::impostaIrq(int n, bool livello)
{
    if (n < 0 || n >= 64)
    {
        return;
    }
    uint64_t b = 1ull << n;
    if (livello)
    {
        irqLinee |= b;
    }
    else
    {
        irqLinee &= ~b;
    }
    if (livello && attesa)
    {
        attesa = false;
    }
}

void Hazard3::impostaIrqLocale(int tipo, bool livello)
{
    if (tipo == 7)
    {
        mtip = livello;
    }
    else if (tipo == 3)
    {
        msip = livello;
    }
    if (livello && attesa)
    {
        attesa = false;
    }
}

void Hazard3::evento()
{
    eventoH3 = true;
    if (attesa && bloccoH3)
    {
        attesa = false;
        bloccoH3 = false;
        eventoH3 = false;
    }
}

void Hazard3::sveglia()
{
    attesa = false;
}

int Hazard3::irqMigliore(int soglia) const
{
    uint64_t att = (irqLinee | irqForzati) & irqAbilitati;
    int meglio = -1;
    int pm = -1;
    for (int i = 0; i < 64 && att; i++)
    {
        if ((att >> i) & 1)
        {
            int p = prio[i];
            if (p >= soglia && p > pm)
            {
                pm = p;
                meglio = i;
            }
        }
    }
    return meglio;
}

uint32_t Hazard3::mip() const
{
    uint32_t v = 0;
    if (msip)
    {
        v |= 1u << 3;
    }
    if (mtip)
    {
        v |= 1u << 7;
    }
    int preempt = (int)((meicontext >> 16) & 0x1f);
    if (irqMigliore(preempt) >= 0)
    {
        v |= 1u << 11;
    }
    return v;
}

void Hazard3::trappola(uint32_t causa, uint32_t tval)
{
    mepc = pcr;
    mcause = causa;
    mtval = tval;
    uint32_t mieBit = (mstatus >> 3) & 1;
    mstatus = (mstatus & ~0x88u) | (mieBit << 7) | 0x1800u;
    bool interrupt = (causa & 0x80000000u) != 0;
    uint32_t base = mtvec & ~3u;
    if (interrupt && (mtvec & 1))
    {
        pcr = base + 4 * (causa & 0x1f);
    }
    else
    {
        pcr = base;
    }
    if (interrupt && (causa & 0x1f) == 11)
    {
        uint32_t ctx = meicontext;
        uint32_t preempt = (ctx >> 16) & 0x1f;
        uint32_t ppreempt = (ctx >> 24) & 0xf;
        int irq = irqMigliore((int)preempt);
        uint32_t nuovo = irq >= 0 ? (uint32_t)prio[irq] + 1 : 16;
        ctx = (ctx & ~0xff1f0001u) | ((ppreempt & 0xf) << 28) | ((preempt & 0xf) << 24) | ((nuovo & 0x1f) << 16) | 1u;
        meicontext = ctx;
    }
    else
    {
        meicontext &= ~1u;
    }
    attesa = false;
}

bool Hazard3::controllaInterrupt()
{
    if (!(mstatus & 8))
    {
        return false;
    }
    uint32_t p = mip() & mie;
    if (!p)
    {
        return false;
    }
    uint32_t causa;
    if (p & (1u << 11))
    {
        causa = 11;
    }
    else if (p & (1u << 3))
    {
        causa = 3;
    }
    else
    {
        causa = 7;
    }
    trappola(0x80000000u | causa, 0);
    return true;
}

void Hazard3::accessoArray(uint32_t csr, uint32_t op, uint32_t v, uint32_t rd)
{
    uint32_t idx = v & 0x1f;
    uint32_t finestra = 0;
    if (csr == 0xbe3)
    {
        idx &= 0xf;
        for (int k = 0; k < 4; k++)
        {
            finestra |= (uint32_t)(prio[4 * idx + k] & 0xf) << (4 * k);
        }
    }
    else
    {
        idx &= 3;
        uint64_t sorgente = csr == 0xbe0 ? irqAbilitati : (csr == 0xbe1 ? (irqLinee | irqForzati) : irqForzati);
        finestra = (uint32_t)(sorgente >> (16 * idx)) & 0xffff;
    }
    uint32_t dati = v >> 16;
    uint32_t nuova = finestra;
    if (op == 1)
    {
        nuova = dati;
    }
    else if (op == 2)
    {
        nuova = finestra | dati;
    }
    else if (op == 3)
    {
        nuova = finestra & ~dati;
    }
    if (nuova != finestra && csr != 0xbe1)
    {
        if (csr == 0xbe3)
        {
            for (int k = 0; k < 4; k++)
            {
                prio[4 * idx + k] = (uint8_t)((nuova >> (4 * k)) & 0xf);
            }
        }
        else
        {
            uint64_t m = 0xffffull << (16 * idx);
            uint64_t n = (uint64_t)nuova << (16 * idx);
            if (csr == 0xbe0)
            {
                irqAbilitati = (irqAbilitati & ~m) | n;
            }
            else
            {
                irqForzati = (irqForzati & ~m) | n;
            }
        }
    }
    if (rd)
    {
        x[rd] = finestra << 16;
    }
}

uint32_t Hazard3::leggiCsr(uint32_t n, bool &ok)
{
    ok = true;
    switch (n)
    {
        case 0x300:
            return mstatus;
        case 0x301:
            return 0x40901105u;
        case 0x302:
        case 0x303:
            return 0;
        case 0x304:
            return mie;
        case 0x305:
            return mtvec;
        case 0x306:
            return 0;
        case 0x30a:
        case 0x31a:
        case 0x310:
            return 0;
        case 0x320:
            return mcountinhibit;
        case 0x340:
            return mscratch;
        case 0x341:
            return mepc;
        case 0x342:
            return mcause;
        case 0x343:
            return mtval;
        case 0x344:
            return mip();
        case 0xb00:
        case 0xc00:
            return (uint32_t)mcycle;
        case 0xb80:
        case 0xc80:
            return (uint32_t)(mcycle >> 32);
        case 0xb02:
        case 0xc02:
            return (uint32_t)minstret;
        case 0xb82:
        case 0xc82:
            return (uint32_t)(minstret >> 32);
        case 0xf11:
            return 0;
        case 0xf12:
            return 0x1b;
        case 0xf13:
            return 0x86fc4e3fu;
        case 0xf14:
            return (uint32_t)indice;
        case 0xf15:
            return 0;
        case 0x7a0:
            return 0;
        case 0x7a1:
        case 0x7a2:
        case 0x7a3:
            return tdata[n - 0x7a1];
        case 0x7b0:
            return 0x40000003u;
        case 0x7b1:
            return mepc;
        case 0xbe0:
            return 0;
        case 0xbe1:
            return 0;
        case 0xbe2:
            return 0;
        case 0xbe3:
            return 0;
        case 0xbe4:
        {
            int ppreempt = (int)((meicontext >> 24) & 0xf);
            int irq = irqMigliore(ppreempt);
            if (irq < 0)
            {
                return 0x80000000u;
            }
            return (uint32_t)irq << 2;
        }
        case 0xbe5:
            return meicontext;
        case 0xbf0:
            return msleep;
        case 0xbff:
            return 0;
    }
    if (n >= 0x3a0 && n <= 0x3a3)
    {
        return pmpcfg[n - 0x3a0];
    }
    if (n >= 0x3b0 && n <= 0x3bf)
    {
        return pmpaddr[n - 0x3b0];
    }
    if ((n >= 0xb03 && n <= 0xb1f) || (n >= 0xb83 && n <= 0xb9f) || (n >= 0x323 && n <= 0x33f))
    {
        return 0;
    }
    ok = false;
    return 0;
}

void Hazard3::scriviCsr(uint32_t n, uint32_t v, bool &ok)
{
    ok = true;
    switch (n)
    {
        case 0x300:
            mstatus = (v & 0x88u) | 0x1800u;
            return;
        case 0x304:
            mie = v & 0x888u;
            return;
        case 0x305:
            mtvec = v & ~2u;
            return;
        case 0x320:
            mcountinhibit = v & 5;
            return;
        case 0x340:
            mscratch = v;
            return;
        case 0x341:
            mepc = v & ~1u;
            return;
        case 0x342:
            mcause = v & 0x8000001fu;
            return;
        case 0x343:
            mtval = v;
            return;
        case 0xb00:
            mcycle = (mcycle & 0xffffffff00000000ull) | v;
            return;
        case 0xb80:
            mcycle = (mcycle & 0xffffffffull) | ((uint64_t)v << 32);
            return;
        case 0xb02:
            minstret = (minstret & 0xffffffff00000000ull) | v;
            return;
        case 0xb82:
            minstret = (minstret & 0xffffffffull) | ((uint64_t)v << 32);
            return;
        case 0x7a1:
        case 0x7a2:
        case 0x7a3:
            tdata[n - 0x7a1] = v;
            return;
        case 0xbf0:
            msleep = v & 7;
            return;
        case 0xbe5:
        {
            uint32_t salvaMt = (mie >> 7) & 1;
            uint32_t salvaMs = (mie >> 3) & 1;
            if (v & 8)
            {
                mie |= 0x80u;
            }
            if (v & 4)
            {
                mie |= 0x8u;
            }
            meicontext = v & 0xff1f9ff1u & ~0xcu;
            if (v & 2)
            {
                mie &= ~0x88u;
                meicontext |= (salvaMt << 3) | (salvaMs << 2);
            }
            return;
        }
        case 0xbe4:
            if (v & 1)
            {
                int ppreempt = (int)((meicontext >> 24) & 0xf);
                int irq = irqMigliore(ppreempt);
                if (irq >= 0)
                {
                    irqForzati &= ~(1ull << irq);
                    meicontext = (meicontext & ~0x001f9ff0u) | ((uint32_t)irq << 4) | (((uint32_t)prio[irq] + 1) << 16);
                }
                else
                {
                    meicontext = (meicontext & ~0x001f9ff0u) | 0x8000u | (16u << 16);
                }
            }
            return;
        case 0x300 + 0x0a:
        case 0x31a:
        case 0x310:
        case 0x302:
        case 0x303:
        case 0x306:
        case 0x7a0:
        case 0x7b0:
        case 0x7b1:
        case 0xbff:
            return;
    }
    if (n >= 0x3a0 && n <= 0x3a3)
    {
        pmpcfg[n - 0x3a0] = v;
        return;
    }
    if (n >= 0x3b0 && n <= 0x3bf)
    {
        pmpaddr[n - 0x3b0] = v;
        return;
    }
    if ((n >= 0xb03 && n <= 0xb1f) || (n >= 0xb83 && n <= 0xb9f) || (n >= 0x323 && n <= 0x33f))
    {
        return;
    }
    ok = false;
}

uint32_t Hazard3::carica(uint32_t a, int dim, bool segno, bool &ok)
{
    ok = true;
    if (a & (uint32_t)(dim - 1))
    {
        ok = false;
        trappola(4, a);
        return 0;
    }
    uint32_t v;
    if (dim == 4)
    {
        v = bus->leggi32(indice, a);
    }
    else if (dim == 2)
    {
        v = bus->leggi16(indice, a);
        if (segno)
        {
            v = (uint32_t)(int32_t)(int16_t)v;
        }
    }
    else
    {
        v = bus->leggi8(indice, a);
        if (segno)
        {
            v = (uint32_t)(int32_t)(int8_t)v;
        }
    }
    cicliIstr += bus->attesaAccesso(a);
    return v;
}

bool Hazard3::salva(uint32_t a, int dim, uint32_t v)
{
    if (a & (uint32_t)(dim - 1))
    {
        trappola(6, a);
        return false;
    }
    if (riservaAttiva && (a & ~3u) == riservaIndirizzo)
    {
        riservaAttiva = false;
    }
    if (dim == 4)
    {
        bus->scrivi32(indice, a, v);
    }
    else if (dim == 2)
    {
        bus->scrivi16(indice, a, (uint16_t)v);
    }
    else
    {
        bus->scrivi8(indice, a, (uint8_t)v);
    }
    cicliIstr += bus->attesaAccesso(a);
    return true;
}

void Hazard3::illegale(uint32_t ins)
{
    trappola(2, ins);
}

int Hazard3::passo()
{
    if (fermo)
    {
        return 1;
    }
    if (controllaInterrupt())
    {
        cicli += 3;
        mcycle += 3;
        return 3;
    }
    if (attesa)
    {
        if (bloccoH3 && eventoH3)
        {
            attesa = false;
            bloccoH3 = false;
            eventoH3 = false;
        }
        else if (!bloccoH3 && (mip() & mie))
        {
            attesa = false;
        }
        else
        {
            cicli += 1;
            mcycle += 1;
            return 1;
        }
    }
    uint32_t pcRom = pcr;
    if (pcr < 0x8000 && bus->chiamataRom(indice, pcr))
    {
        if (pcr == pcRom)
        {
            pcr = x[1] & ~1u;
        }
        cicli += 4;
        mcycle += 4;
        return 4;
    }
    cicliIstr = 1;
    uint32_t pcPrima = pcr;
    uint16_t basso = bus->leggi16(indice, pcr);
    bool ok;
    if ((basso & 3) == 3)
    {
        uint32_t ins = (uint32_t)basso | ((uint32_t)bus->leggi16(indice, pcr + 2) << 16);
        ok = esegui32(ins);
    }
    else
    {
        ok = esegui16(basso);
    }
    (void)ok;
    x[0] = 0;
    if (!(mcountinhibit & 4))
    {
        minstret++;
    }
    if (pcr == pcPrima && !attesa && ultimoErrore.empty())
    {
    }
    cicli += (uint64_t)cicliIstr;
    if (!(mcountinhibit & 1))
    {
        mcycle += (uint64_t)cicliIstr;
    }
    return cicliIstr;
}

bool Hazard3::esegui32(uint32_t ins)
{
    uint32_t op = ins & 0x7f;
    uint32_t rd = (ins >> 7) & 31;
    uint32_t f3 = (ins >> 12) & 7;
    uint32_t rs1 = (ins >> 15) & 31;
    uint32_t rs2 = (ins >> 20) & 31;
    uint32_t f7 = ins >> 25;
    uint32_t a = x[rs1];
    uint32_t b = x[rs2];
    uint32_t prossimo = pcr + 4;
    switch (op)
    {
        case 0x37:
            x[rd] = ins & 0xfffff000u;
            break;
        case 0x17:
            x[rd] = pcr + (ins & 0xfffff000u);
            break;
        case 0x6f:
        {
            int32_t imm = (int32_t)(((ins >> 31) & 1) << 20 | ((ins >> 12) & 0xff) << 12 | ((ins >> 20) & 1) << 11 | ((ins >> 21) & 0x3ff) << 1);
            imm = sx((uint32_t)imm, 21);
            x[rd] = prossimo;
            prossimo = pcr + (uint32_t)imm;
            cicliIstr += 1;
            break;
        }
        case 0x67:
        {
            int32_t imm = (int32_t)ins >> 20;
            uint32_t dest = (a + (uint32_t)imm) & ~1u;
            x[rd] = prossimo;
            prossimo = dest;
            cicliIstr += 1;
            break;
        }
        case 0x63:
        {
            int32_t imm = (int32_t)(((ins >> 31) & 1) << 12 | ((ins >> 7) & 1) << 11 | ((ins >> 25) & 0x3f) << 5 | ((ins >> 8) & 0xf) << 1);
            imm = sx((uint32_t)imm, 13);
            bool c;
            switch (f3)
            {
                case 0:
                    c = a == b;
                    break;
                case 1:
                    c = a != b;
                    break;
                case 4:
                    c = (int32_t)a < (int32_t)b;
                    break;
                case 5:
                    c = (int32_t)a >= (int32_t)b;
                    break;
                case 6:
                    c = a < b;
                    break;
                case 7:
                    c = a >= b;
                    break;
                default:
                    illegale(ins);
                    return false;
            }
            if (c)
            {
                prossimo = pcr + (uint32_t)imm;
                cicliIstr += 1;
            }
            break;
        }
        case 0x03:
        {
            uint32_t ind = a + (uint32_t)((int32_t)ins >> 20);
            bool ok;
            uint32_t v;
            switch (f3)
            {
                case 0:
                    v = carica(ind, 1, true, ok);
                    break;
                case 1:
                    v = carica(ind, 2, true, ok);
                    break;
                case 2:
                    v = carica(ind, 4, false, ok);
                    break;
                case 4:
                    v = carica(ind, 1, false, ok);
                    break;
                case 5:
                    v = carica(ind, 2, false, ok);
                    break;
                default:
                    illegale(ins);
                    return false;
            }
            if (!ok)
            {
                return false;
            }
            x[rd] = v;
            break;
        }
        case 0x23:
        {
            int32_t imm = (int32_t)((ins >> 25) << 5 | ((ins >> 7) & 31));
            imm = sx((uint32_t)imm, 12);
            uint32_t ind = a + (uint32_t)imm;
            int dim = f3 == 0 ? 1 : (f3 == 1 ? 2 : (f3 == 2 ? 4 : 0));
            if (!dim)
            {
                illegale(ins);
                return false;
            }
            if (!salva(ind, dim, b))
            {
                return false;
            }
            break;
        }
        case 0x13:
        {
            int32_t imm = (int32_t)ins >> 20;
            uint32_t sh = rs2;
            uint32_t r;
            switch (f3)
            {
                case 0:
                    r = a + (uint32_t)imm;
                    break;
                case 2:
                    r = (int32_t)a < imm ? 1 : 0;
                    break;
                case 3:
                    r = a < (uint32_t)imm ? 1 : 0;
                    break;
                case 4:
                    r = a ^ (uint32_t)imm;
                    break;
                case 6:
                    r = a | (uint32_t)imm;
                    break;
                case 7:
                    r = a & (uint32_t)imm;
                    break;
                case 1:
                    if (f7 == 0x00)
                    {
                        r = a << sh;
                    }
                    else if (f7 == 0x14)
                    {
                        r = a | (1u << sh);
                    }
                    else if (f7 == 0x24)
                    {
                        r = a & ~(1u << sh);
                    }
                    else if (f7 == 0x34)
                    {
                        r = a ^ (1u << sh);
                    }
                    else if (f7 == 0x30)
                    {
                        switch (rs2)
                        {
                            case 0:
                                r = a ? (uint32_t)__builtin_clz(a) : 32;
                                break;
                            case 1:
                                r = a ? (uint32_t)__builtin_ctz(a) : 32;
                                break;
                            case 2:
                                r = (uint32_t)__builtin_popcount(a);
                                break;
                            case 4:
                                r = (uint32_t)(int32_t)(int8_t)a;
                                break;
                            case 5:
                                r = (uint32_t)(int32_t)(int16_t)a;
                                break;
                            default:
                                illegale(ins);
                                return false;
                        }
                    }
                    else if (f7 == 0x04 && rs2 == 0x0f)
                    {
                        uint32_t v = 0;
                        for (int i = 0; i < 16; i++)
                        {
                            v |= ((a >> i) & 1) << (2 * i);
                            v |= ((a >> (i + 16)) & 1) << (2 * i + 1);
                        }
                        r = v;
                    }
                    else
                    {
                        illegale(ins);
                        return false;
                    }
                    break;
                case 5:
                    if (f7 == 0x00)
                    {
                        r = a >> sh;
                    }
                    else if (f7 == 0x20)
                    {
                        r = (uint32_t)((int32_t)a >> sh);
                    }
                    else if (f7 == 0x30)
                    {
                        r = ror32(a, sh);
                    }
                    else if (f7 == 0x24)
                    {
                        r = (a >> sh) & 1;
                    }
                    else if (f7 == 0x14 && rs2 == 0x07)
                    {
                        uint32_t v = 0;
                        for (int i = 0; i < 4; i++)
                        {
                            if ((a >> (8 * i)) & 0xff)
                            {
                                v |= 0xffu << (8 * i);
                            }
                        }
                        r = v;
                    }
                    else if (f7 == 0x34 && rs2 == 0x18)
                    {
                        r = __builtin_bswap32(a);
                    }
                    else if (f7 == 0x34 && rs2 == 0x07)
                    {
                        uint32_t v = 0;
                        for (int k = 0; k < 4; k++)
                        {
                            uint8_t byte = (uint8_t)(a >> (8 * k));
                            uint8_t rv = 0;
                            for (int i = 0; i < 8; i++)
                            {
                                rv |= ((byte >> i) & 1) << (7 - i);
                            }
                            v |= (uint32_t)rv << (8 * k);
                        }
                        r = v;
                    }
                    else if (f7 == 0x04 && rs2 == 0x0f)
                    {
                        uint32_t v = 0;
                        for (int i = 0; i < 16; i++)
                        {
                            v |= ((a >> (2 * i)) & 1) << i;
                            v |= ((a >> (2 * i + 1)) & 1) << (i + 16);
                        }
                        r = v;
                    }
                    else
                    {
                        illegale(ins);
                        return false;
                    }
                    break;
                default:
                    r = 0;
                    break;
            }
            x[rd] = r;
            break;
        }
        case 0x33:
        {
            uint32_t r = 0;
            if (f7 == 0x01)
            {
                switch (f3)
                {
                    case 0:
                        r = a * b;
                        break;
                    case 1:
                        r = (uint32_t)(((int64_t)(int32_t)a * (int64_t)(int32_t)b) >> 32);
                        break;
                    case 2:
                        r = (uint32_t)(((int64_t)(int32_t)a * (int64_t)(uint64_t)b) >> 32);
                        break;
                    case 3:
                        r = (uint32_t)(((uint64_t)a * (uint64_t)b) >> 32);
                        break;
                    case 4:
                        if (b == 0)
                        {
                            r = 0xffffffffu;
                        }
                        else if (a == 0x80000000u && b == 0xffffffffu)
                        {
                            r = a;
                        }
                        else
                        {
                            r = (uint32_t)((int32_t)a / (int32_t)b);
                        }
                        cicliIstr += 17;
                        break;
                    case 5:
                        r = b ? a / b : 0xffffffffu;
                        cicliIstr += 17;
                        break;
                    case 6:
                        if (b == 0)
                        {
                            r = a;
                        }
                        else if (a == 0x80000000u && b == 0xffffffffu)
                        {
                            r = 0;
                        }
                        else
                        {
                            r = (uint32_t)((int32_t)a % (int32_t)b);
                        }
                        cicliIstr += 17;
                        break;
                    case 7:
                        r = b ? a % b : a;
                        cicliIstr += 17;
                        break;
                }
                x[rd] = r;
                break;
            }
            switch ((f7 << 3) | f3)
            {
                case (0x00 << 3) | 0:
                    r = a + b;
                    break;
                case (0x20 << 3) | 0:
                    r = a - b;
                    break;
                case (0x00 << 3) | 1:
                    r = a << (b & 31);
                    break;
                case (0x00 << 3) | 2:
                    if (rd == 0 && rs1 == 0 && rs2 == 0)
                    {
                        if (eventoH3)
                        {
                            eventoH3 = false;
                        }
                        else
                        {
                            bloccoH3 = true;
                            attesa = true;
                        }
                    }
                    else if (rd == 0 && rs1 == 0 && rs2 == 1)
                    {
                        bus->segnalaEvento(indice);
                    }
                    r = (int32_t)a < (int32_t)b ? 1 : 0;
                    break;
                case (0x00 << 3) | 3:
                    r = a < b ? 1 : 0;
                    break;
                case (0x00 << 3) | 4:
                    r = a ^ b;
                    break;
                case (0x00 << 3) | 5:
                    r = a >> (b & 31);
                    break;
                case (0x20 << 3) | 5:
                    r = (uint32_t)((int32_t)a >> (b & 31));
                    break;
                case (0x00 << 3) | 6:
                    r = a | b;
                    break;
                case (0x00 << 3) | 7:
                    r = a & b;
                    break;
                case (0x10 << 3) | 2:
                    r = (a << 1) + b;
                    break;
                case (0x10 << 3) | 4:
                    r = (a << 2) + b;
                    break;
                case (0x10 << 3) | 6:
                    r = (a << 3) + b;
                    break;
                case (0x20 << 3) | 7:
                    r = a & ~b;
                    break;
                case (0x20 << 3) | 6:
                    r = a | ~b;
                    break;
                case (0x20 << 3) | 4:
                    r = ~(a ^ b);
                    break;
                case (0x05 << 3) | 4:
                    r = (int32_t)a < (int32_t)b ? a : b;
                    break;
                case (0x05 << 3) | 5:
                    r = a < b ? a : b;
                    break;
                case (0x05 << 3) | 6:
                    r = (int32_t)a > (int32_t)b ? a : b;
                    break;
                case (0x05 << 3) | 7:
                    r = a > b ? a : b;
                    break;
                case (0x30 << 3) | 1:
                    r = rol32(a, b);
                    break;
                case (0x30 << 3) | 5:
                    r = ror32(a, b);
                    break;
                case (0x24 << 3) | 1:
                    r = a & ~(1u << (b & 31));
                    break;
                case (0x24 << 3) | 5:
                    r = (a >> (b & 31)) & 1;
                    break;
                case (0x34 << 3) | 1:
                    r = a ^ (1u << (b & 31));
                    break;
                case (0x14 << 3) | 1:
                    r = a | (1u << (b & 31));
                    break;
                case (0x04 << 3) | 4:
                    r = (a & 0xffffu) | (b << 16);
                    break;
                case (0x04 << 3) | 7:
                    r = (a & 0xffu) | ((b & 0xffu) << 8);
                    break;
                case (0x05 << 3) | 1:
                {
                    uint64_t acc = 0;
                    for (int i = 0; i < 32; i++)
                    {
                        if ((b >> i) & 1)
                        {
                            acc ^= (uint64_t)a << i;
                        }
                    }
                    r = (uint32_t)acc;
                    break;
                }
                case (0x05 << 3) | 3:
                {
                    uint64_t acc = 0;
                    for (int i = 0; i < 32; i++)
                    {
                        if ((b >> i) & 1)
                        {
                            acc ^= (uint64_t)a << i;
                        }
                    }
                    r = (uint32_t)(acc >> 32);
                    break;
                }
                default:
                    illegale(ins);
                    return false;
            }
            x[rd] = r;
            break;
        }
        case 0x0b:
        {
            uint32_t n = ((ins >> 26) & 7) + 1;
            uint32_t sh = f3 == 4 ? rs2 : (b & 31);
            if (f3 != 0 && f3 != 4)
            {
                illegale(ins);
                return false;
            }
            x[rd] = (a >> sh) & ((1u << n) - 1);
            break;
        }
        case 0x0f:
            break;
        case 0x2f:
        {
            uint32_t f5 = ins >> 27;
            if (f3 != 2)
            {
                illegale(ins);
                return false;
            }
            if (a & 3)
            {
                trappola(f5 == 2 ? 4 : 6, a);
                return false;
            }
            if (f5 == 2)
            {
                x[rd] = bus->leggi32(indice, a);
                riservaIndirizzo = a;
                riservaAttiva = true;
                break;
            }
            if (f5 == 3)
            {
                if (riservaAttiva && riservaIndirizzo == a)
                {
                    bus->scrivi32(indice, a, b);
                    x[rd] = 0;
                }
                else
                {
                    x[rd] = 1;
                }
                riservaAttiva = false;
                break;
            }
            uint32_t vecchio = bus->leggi32(indice, a);
            uint32_t nuovo;
            switch (f5)
            {
                case 0x01:
                    nuovo = b;
                    break;
                case 0x00:
                    nuovo = vecchio + b;
                    break;
                case 0x04:
                    nuovo = vecchio ^ b;
                    break;
                case 0x0c:
                    nuovo = vecchio & b;
                    break;
                case 0x08:
                    nuovo = vecchio | b;
                    break;
                case 0x10:
                    nuovo = (int32_t)vecchio < (int32_t)b ? vecchio : b;
                    break;
                case 0x14:
                    nuovo = (int32_t)vecchio > (int32_t)b ? vecchio : b;
                    break;
                case 0x18:
                    nuovo = vecchio < b ? vecchio : b;
                    break;
                case 0x1c:
                    nuovo = vecchio > b ? vecchio : b;
                    break;
                default:
                    illegale(ins);
                    return false;
            }
            bus->scrivi32(indice, a, nuovo);
            riservaAttiva = false;
            x[rd] = vecchio;
            cicliIstr += 2;
            break;
        }
        case 0x73:
        {
            if (f3 == 0)
            {
                uint32_t f12 = ins >> 20;
                if (f12 == 0)
                {
                    trappola(11, 0);
                    return false;
                }
                if (f12 == 1)
                {
                    trappola(3, 0);
                    return false;
                }
                if (f12 == 0x302)
                {
                    uint32_t mpie = (mstatus >> 7) & 1;
                    mstatus = (mstatus & ~0x8u) | (mpie << 3) | 0x80u | 0x1800u;
                    if (meicontext & 1)
                    {
                        uint32_t ppreempt = (meicontext >> 24) & 0xf;
                        uint32_t pppreempt = (meicontext >> 28) & 0xf;
                        meicontext = (meicontext & ~0xff1f0001u) | (ppreempt << 16) | (pppreempt << 24);
                    }
                    prossimo = mepc;
                    cicliIstr += 1;
                    break;
                }
                if (f12 == 0x105)
                {
                    if (!(mip() & mie))
                    {
                        attesa = true;
                        bloccoH3 = false;
                    }
                    break;
                }
                illegale(ins);
                return false;
            }
            uint32_t csr = ins >> 20;
            uint32_t sorg = (f3 & 4) ? rs1 : a;
            if (csr >= 0xbe0 && csr <= 0xbe3)
            {
                accessoArray(csr, f3 & 3, sorg, rd);
                break;
            }
            bool okL = true;
            bool leggere = !((f3 & 3) == 1 && rd == 0);
            uint32_t vecchio = 0;
            if (leggere || (f3 & 3) != 1)
            {
                vecchio = leggiCsr(csr, okL);
            }
            if (!okL)
            {
                illegale(ins);
                return false;
            }
            bool scrivere = (f3 & 3) == 1 || rs1 != 0;
            if (scrivere)
            {
                uint32_t nuovo = vecchio;
                switch (f3 & 3)
                {
                    case 1:
                        nuovo = sorg;
                        break;
                    case 2:
                        nuovo = vecchio | sorg;
                        break;
                    case 3:
                        nuovo = vecchio & ~sorg;
                        break;
                }
                if (csr == 0xbe4)
                {
                    nuovo = sorg;
                }
                if (csr == 0xbe5 && (f3 & 3) != 1)
                {
                    nuovo = ((f3 & 3) == 2) ? (vecchio | sorg) : (vecchio & ~sorg);
                    if ((f3 & 3) == 2 && (sorg & 2))
                    {
                        uint32_t salvaMt = (mie >> 7) & 1;
                        uint32_t salvaMs = (mie >> 3) & 1;
                        mie &= ~0x88u;
                        meicontext = (nuovo & 0xff1f9ff1u & ~0xcu) | (salvaMt << 3) | (salvaMs << 2);
                        x[rd] = (vecchio & ~0xcu) | (salvaMt << 3) | (salvaMs << 2);
                        if (rd == 0)
                        {
                            x[0] = 0;
                        }
                        break;
                    }
                }
                bool okS = true;
                scriviCsr(csr, nuovo, okS);
                if (!okS)
                {
                    illegale(ins);
                    return false;
                }
            }
            x[rd] = vecchio;
            break;
        }
        default:
            illegale(ins);
            return false;
    }
    pcr = prossimo;
    return true;
}

bool Hazard3::esegui16(uint16_t c)
{
    uint32_t q = c & 3;
    uint32_t f3 = (c >> 13) & 7;
    uint32_t prossimo = pcr + 2;
    uint32_t rdp = 8 + ((c >> 2) & 7);
    uint32_t rs1p = 8 + ((c >> 7) & 7);
    uint32_t rd = (c >> 7) & 31;
    uint32_t rs2 = (c >> 2) & 31;
    if (c == 0)
    {
        illegale(c);
        return false;
    }
    if (q == 0)
    {
        switch (f3)
        {
            case 0:
            {
                uint32_t imm = ((c >> 7) & 0xf) << 6 | ((c >> 11) & 3) << 4 | ((c >> 5) & 1) << 3 | ((c >> 6) & 1) << 2;
                if (!imm)
                {
                    illegale(c);
                    return false;
                }
                x[rdp] = x[2] + imm;
                break;
            }
            case 2:
            {
                uint32_t imm = ((c >> 10) & 7) << 3 | ((c >> 6) & 1) << 2 | ((c >> 5) & 1) << 6;
                bool ok;
                uint32_t v = carica(x[rs1p] + imm, 4, false, ok);
                if (!ok)
                {
                    return false;
                }
                x[rdp] = v;
                break;
            }
            case 6:
            {
                uint32_t imm = ((c >> 10) & 7) << 3 | ((c >> 6) & 1) << 2 | ((c >> 5) & 1) << 6;
                if (!salva(x[rs1p] + imm, 4, x[rdp]))
                {
                    return false;
                }
                break;
            }
            case 4:
            {
                uint32_t sub = (c >> 10) & 7;
                uint32_t ind = x[rs1p];
                bool ok;
                if (sub == 0)
                {
                    ind += ((c >> 5) & 1) << 1 | ((c >> 6) & 1);
                    uint32_t v = carica(ind, 1, false, ok);
                    if (!ok)
                    {
                        return false;
                    }
                    x[rdp] = v;
                }
                else if (sub == 1)
                {
                    ind += ((c >> 5) & 1) << 1;
                    uint32_t v = carica(ind, 2, ((c >> 6) & 1) != 0, ok);
                    if (!ok)
                    {
                        return false;
                    }
                    x[rdp] = v;
                }
                else if (sub == 2)
                {
                    ind += ((c >> 5) & 1) << 1 | ((c >> 6) & 1);
                    if (!salva(ind, 1, x[rdp]))
                    {
                        return false;
                    }
                }
                else if (sub == 3 && !((c >> 6) & 1))
                {
                    ind += ((c >> 5) & 1) << 1;
                    if (!salva(ind, 2, x[rdp]))
                    {
                        return false;
                    }
                }
                else
                {
                    illegale(c);
                    return false;
                }
                break;
            }
            default:
                illegale(c);
                return false;
        }
    }
    else if (q == 1)
    {
        switch (f3)
        {
            case 0:
            {
                int32_t imm = sx(((c >> 12) & 1) << 5 | ((c >> 2) & 31), 6);
                x[rd] = x[rd] + (uint32_t)imm;
                break;
            }
            case 1:
            case 5:
            {
                uint32_t i = ((c >> 12) & 1) << 11 | ((c >> 11) & 1) << 4 | ((c >> 9) & 3) << 8 | ((c >> 8) & 1) << 10 | ((c >> 7) & 1) << 6 |
                             ((c >> 6) & 1) << 7 | ((c >> 3) & 7) << 1 | ((c >> 2) & 1) << 5;
                int32_t imm = sx(i, 12);
                if (f3 == 1)
                {
                    x[1] = pcr + 2;
                }
                prossimo = pcr + (uint32_t)imm;
                cicliIstr += 1;
                break;
            }
            case 2:
            {
                int32_t imm = sx(((c >> 12) & 1) << 5 | ((c >> 2) & 31), 6);
                x[rd] = (uint32_t)imm;
                break;
            }
            case 3:
            {
                if (rd == 2)
                {
                    uint32_t i = ((c >> 12) & 1) << 9 | ((c >> 6) & 1) << 4 | ((c >> 5) & 1) << 6 | ((c >> 3) & 3) << 7 | ((c >> 2) & 1) << 5;
                    int32_t imm = sx(i, 10);
                    if (!imm)
                    {
                        illegale(c);
                        return false;
                    }
                    x[2] += (uint32_t)imm;
                }
                else
                {
                    int32_t imm = sx(((c >> 12) & 1) << 17 | ((c >> 2) & 31) << 12, 18);
                    if (!imm)
                    {
                        illegale(c);
                        return false;
                    }
                    x[rd] = (uint32_t)imm;
                }
                break;
            }
            case 4:
            {
                uint32_t sub = (c >> 10) & 3;
                uint32_t sh = ((c >> 12) & 1) << 5 | ((c >> 2) & 31);
                if (sub == 0)
                {
                    x[rs1p] = x[rs1p] >> (sh & 31);
                }
                else if (sub == 1)
                {
                    x[rs1p] = (uint32_t)((int32_t)x[rs1p] >> (sh & 31));
                }
                else if (sub == 2)
                {
                    x[rs1p] = x[rs1p] & (uint32_t)sx(sh, 6);
                }
                else
                {
                    uint32_t f2 = (c >> 5) & 3;
                    if (!((c >> 12) & 1))
                    {
                        switch (f2)
                        {
                            case 0:
                                x[rs1p] = x[rs1p] - x[rdp];
                                break;
                            case 1:
                                x[rs1p] = x[rs1p] ^ x[rdp];
                                break;
                            case 2:
                                x[rs1p] = x[rs1p] | x[rdp];
                                break;
                            case 3:
                                x[rs1p] = x[rs1p] & x[rdp];
                                break;
                        }
                    }
                    else if (f2 == 2)
                    {
                        x[rs1p] = x[rs1p] * x[rdp];
                    }
                    else if (f2 == 3)
                    {
                        uint32_t u = (c >> 2) & 7;
                        uint32_t v = x[rs1p];
                        switch (u)
                        {
                            case 0:
                                v &= 0xff;
                                break;
                            case 1:
                                v = (uint32_t)(int32_t)(int8_t)v;
                                break;
                            case 2:
                                v &= 0xffff;
                                break;
                            case 3:
                                v = (uint32_t)(int32_t)(int16_t)v;
                                break;
                            case 5:
                                v = ~v;
                                break;
                            default:
                                illegale(c);
                                return false;
                        }
                        x[rs1p] = v;
                    }
                    else
                    {
                        illegale(c);
                        return false;
                    }
                }
                break;
            }
            case 6:
            case 7:
            {
                uint32_t i = ((c >> 12) & 1) << 8 | ((c >> 10) & 3) << 3 | ((c >> 5) & 3) << 6 | ((c >> 3) & 3) << 1 | ((c >> 2) & 1) << 5;
                int32_t imm = sx(i, 9);
                bool cond = f3 == 6 ? x[rs1p] == 0 : x[rs1p] != 0;
                if (cond)
                {
                    prossimo = pcr + (uint32_t)imm;
                    cicliIstr += 1;
                }
                break;
            }
        }
    }
    else
    {
        switch (f3)
        {
            case 0:
            {
                uint32_t sh = ((c >> 12) & 1) << 5 | ((c >> 2) & 31);
                x[rd] = x[rd] << (sh & 31);
                break;
            }
            case 2:
            {
                uint32_t imm = ((c >> 12) & 1) << 5 | ((c >> 4) & 7) << 2 | ((c >> 2) & 3) << 6;
                bool ok;
                uint32_t v = carica(x[2] + imm, 4, false, ok);
                if (!ok)
                {
                    return false;
                }
                x[rd] = v;
                break;
            }
            case 4:
            {
                bool bit12 = ((c >> 12) & 1) != 0;
                if (!bit12)
                {
                    if (rs2 == 0)
                    {
                        prossimo = x[rd] & ~1u;
                        cicliIstr += 1;
                    }
                    else
                    {
                        x[rd] = x[rs2];
                    }
                }
                else
                {
                    if (rd == 0 && rs2 == 0)
                    {
                        trappola(3, 0);
                        return false;
                    }
                    if (rs2 == 0)
                    {
                        uint32_t dest = x[rd] & ~1u;
                        x[1] = pcr + 2;
                        prossimo = dest;
                        cicliIstr += 1;
                    }
                    else
                    {
                        x[rd] = x[rd] + x[rs2];
                    }
                }
                break;
            }
            case 6:
            {
                uint32_t imm = ((c >> 9) & 0xf) << 2 | ((c >> 7) & 3) << 6;
                if (!salva(x[2] + imm, 4, x[rs2]))
                {
                    return false;
                }
                break;
            }
            case 5:
            {
                uint32_t sel = (c >> 8) & 0x1f;
                if ((c >> 10) == 0x2b && ((c >> 5) & 3) == 1)
                {
                    uint32_t r1 = REG_S[(c >> 7) & 7];
                    uint32_t r2 = REG_S[(c >> 2) & 7];
                    x[r1] = x[10];
                    x[r2] = x[11];
                    break;
                }
                if ((c >> 10) == 0x2b && ((c >> 5) & 3) == 3)
                {
                    uint32_t r1 = REG_S[(c >> 7) & 7];
                    uint32_t r2 = REG_S[(c >> 2) & 7];
                    uint32_t v1 = x[r1];
                    uint32_t v2 = x[r2];
                    x[10] = v1;
                    x[11] = v2;
                    break;
                }
                if (sel == 0x18 || sel == 0x1a || sel == 0x1c || sel == 0x1e)
                {
                    uint32_t rlist = (c >> 4) & 0xf;
                    uint32_t spimm = (c >> 2) & 3;
                    if (rlist < 4)
                    {
                        illegale(c);
                        return false;
                    }
                    int regs[13];
                    int nr = 0;
                    regs[nr++] = 1;
                    int nS = (int)rlist - 4;
                    if (rlist == 15)
                    {
                        nS = 12;
                    }
                    static const int ordS[12] = {8, 9, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27};
                    for (int i = 0; i < nS; i++)
                    {
                        regs[nr++] = ordS[i];
                    }
                    uint32_t base = nr <= 4 ? 16 : (nr <= 8 ? 32 : (nr <= 12 ? 48 : 64));
                    uint32_t adj = base + spimm * 16;
                    if (sel == 0x18)
                    {
                        uint32_t ind = x[2] - 4;
                        for (int i = nr - 1; i >= 0; i--)
                        {
                            if (!salva(ind, 4, x[regs[i]]))
                            {
                                return false;
                            }
                            ind -= 4;
                        }
                        x[2] -= adj;
                    }
                    else
                    {
                        uint32_t ind = x[2] + adj - 4;
                        for (int i = nr - 1; i >= 0; i--)
                        {
                            bool ok;
                            uint32_t v = carica(ind, 4, false, ok);
                            if (!ok)
                            {
                                return false;
                            }
                            x[regs[i]] = v;
                            ind -= 4;
                        }
                        x[2] += adj;
                        if (sel == 0x1c)
                        {
                            x[10] = 0;
                        }
                        if (sel == 0x1c || sel == 0x1e)
                        {
                            prossimo = x[1] & ~1u;
                            cicliIstr += 1;
                        }
                    }
                    break;
                }
                illegale(c);
                return false;
            }
            default:
                illegale(c);
                return false;
        }
    }
    pcr = prossimo;
    return true;
}
