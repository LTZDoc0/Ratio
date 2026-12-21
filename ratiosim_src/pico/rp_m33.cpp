#include "rp_m33.h"

#include <cstdio>

static const int ECC_NMI = 2;
static const int ECC_HARDFAULT = 3;
static const int ECC_SVC = 11;
static const int ECC_PENDSV = 14;
static const int ECC_SYSTICK = 15;
static const int PRIO_BASE = 256;

CortexM33::CortexM33(Bus *b, int n) : Processore(b, n)
{
    std::memset(r, 0, sizeof(r));
    std::memset(s, 0, sizeof(s));
    std::memset(attivo, 0, sizeof(attivo));
    std::memset(pendente, 0, sizeof(pendente));
    std::memset(prioIrq, 0, sizeof(prioIrq));
    std::memset(prioSis, 0, sizeof(prioSis));
}

void CortexM33::reset(uint32_t v)
{
    std::memset(r, 0, sizeof(r));
    std::memset(s, 0, sizeof(s));
    std::memset(attivo, 0, sizeof(attivo));
    std::memset(pendente, 0, sizeof(pendente));
    std::memset(prioIrq, 0, sizeof(prioIrq));
    std::memset(prioSis, 0, sizeof(prioSis));
    std::memset(mpuRbar, 0, sizeof(mpuRbar));
    std::memset(mpuRlar, 0, sizeof(mpuRlar));
    std::memset(sauRbar, 0, sizeof(sauRbar));
    std::memset(sauRlar, 0, sizeof(sauRlar));
    mpuMair[0] = mpuMair[1] = 0;
    fN = fZ = fC = fV = fQ = false;
    ge = 0;
    itStato = 0;
    primask = false;
    faultmask = false;
    basepri = 0;
    spsel = false;
    npriv = false;
    fpca = false;
    gestore = false;
    ipsr = 0;
    msplim = 0;
    psplim = 0;
    irqAbilitati = 0;
    irqPendenti = 0;
    vtor = v;
    aircr = 0;
    scr = 0;
    ccr = 0x201;
    shcsr = 0;
    cpacr = 0;
    fpccr = 0xc0000004u;
    fpcar = 0;
    fpdscr = 0;
    fpscr = 0;
    demcr = 0;
    dwtCtrl = 0x40000000u;
    cyccntBase = 0;
    cicliCyccnt = 0;
    mpuRnr = 0;
    mpuCtrl = 0;
    sauCtrl = 0;
    sauRnr = 0;
    registroEvento = false;
    attesa = false;
    bloccato = false;
    daControllare = true;
    stCsr = 0;
    stRvr = 0;
    stCvr = 0;
    stConta = false;
    stResto = 0;
    spAlt = 0;
    riservaAttiva = false;
    dcpX = dcpY = 0;
    dcpSoloX = false;
    dcpArrotonda = false;
    r[13] = bus->leggi32(indice, vtor) & ~3u;
    r[15] = bus->leggi32(indice, vtor + 4) & ~1u;
    cicli = 0;
    ultimoErrore.clear();
}

void CortexM33::avvia(uint32_t pc, uint32_t sp, uint32_t vt)
{
    reset(vt);
    r[13] = sp & ~3u;
    r[15] = pc & ~1u;
}

uint32_t CortexM33::registro(int n) const
{
    if (n >= 0 && n < 16)
    {
        return r[n];
    }
    if (n == 16)
    {
        return xpsr();
    }
    if (n == 17)
    {
        return primask ? 1u : 0u;
    }
    if (n == 18)
    {
        return spAlt;
    }
    return 0;
}

void CortexM33::impostaRegistro(int n, uint32_t v)
{
    if (n >= 0 && n < 15)
    {
        r[n] = v;
    }
    else if (n == 15)
    {
        r[15] = v & ~1u;
    }
}

void CortexM33::errore(const char *t, uint32_t a)
{
    char b[160];
    std::snprintf(b, sizeof(b), "core %d: %s 0x%08X (pc 0x%08X)", indice, t, a, pcAtt);
    ultimoErrore = b;
    bloccato = true;
}

uint32_t CortexM33::xpsr() const
{
    return (fN ? 0x80000000u : 0) | (fZ ? 0x40000000u : 0) | (fC ? 0x20000000u : 0) | (fV ? 0x10000000u : 0) | (fQ ? 0x08000000u : 0) |
           ((itStato & 3) << 25) | (1u << 24) | ((ge & 0xf) << 16) | (((itStato >> 2) & 0x3f) << 10) | (ipsr & 0x1ff);
}

void CortexM33::impostaApsr(uint32_t v, bool conGe)
{
    fN = (v & 0x80000000u) != 0;
    fZ = (v & 0x40000000u) != 0;
    fC = (v & 0x20000000u) != 0;
    fV = (v & 0x10000000u) != 0;
    fQ = (v & 0x08000000u) != 0;
    if (conGe)
    {
        ge = (v >> 16) & 0xf;
    }
}

void CortexM33::cambiaStack(bool processo)
{
    if (spsel != processo)
    {
        uint32_t t = r[13];
        r[13] = spAlt;
        spAlt = t;
        spsel = processo;
    }
}

uint32_t CortexM33::spMain() const
{
    return spsel ? spAlt : r[13];
}

uint32_t CortexM33::spProcess() const
{
    return spsel ? r[13] : spAlt;
}

void CortexM33::impostaSpMain(uint32_t v)
{
    if (spsel)
    {
        spAlt = v & ~3u;
    }
    else
    {
        r[13] = v & ~3u;
    }
}

void CortexM33::impostaSpProcess(uint32_t v)
{
    if (spsel)
    {
        r[13] = v & ~3u;
    }
    else
    {
        spAlt = v & ~3u;
    }
}

int CortexM33::prioEccezione(int n) const
{
    if (n == ECC_NMI)
    {
        return -2;
    }
    if (n == ECC_HARDFAULT)
    {
        return -1;
    }
    if (n >= 16 && n < N_ECC)
    {
        return prioIrq[n - 16];
    }
    if (n >= 4 && n < 16)
    {
        return prioSis[n];
    }
    return PRIO_BASE;
}

int CortexM33::gruppo(int p) const
{
    if (p < 0)
    {
        return p;
    }
    int pg = (int)((aircr >> 8) & 7);
    int maschera = (2 << pg) - 1;
    return p & ~maschera;
}

int CortexM33::prioEsecuzione() const
{
    int p = PRIO_BASE;
    for (int n = 2; n < N_ECC; n++)
    {
        if (attivo[n])
        {
            int q = gruppo(prioEccezione(n));
            if (q < p)
            {
                p = q;
            }
        }
    }
    if (basepri && gruppo((int)basepri) < p)
    {
        p = gruppo((int)basepri);
    }
    if (primask && p > 0)
    {
        p = 0;
    }
    if (faultmask && p > -1)
    {
        p = -1;
    }
    return p;
}

void CortexM33::aggiornaPendentiIrq()
{
    for (int i = 0; i < 64; i++)
    {
        bool linea = ((irqLinee >> i) & 1) && !attivo[16 + i];
        pendente[16 + i] = linea || ((irqPendenti >> i) & 1);
    }
}

int CortexM33::eccezionePendente(int limite) const
{
    int migliore = 0;
    int prioMigliore = limite;
    if (pendente[ECC_NMI] && -2 < prioMigliore)
    {
        return ECC_NMI;
    }
    for (int n = 3; n < N_ECC; n++)
    {
        if (!pendente[n])
        {
            continue;
        }
        if (n >= 16 && !((irqAbilitati >> (n - 16)) & 1))
        {
            continue;
        }
        int p = gruppo(prioEccezione(n));
        if (p < prioMigliore)
        {
            prioMigliore = p;
            migliore = n;
        }
    }
    return migliore;
}

bool CortexM33::controllaEccezioni()
{
    daControllare = false;
    aggiornaPendentiIrq();
    int n = eccezionePendente(prioEsecuzione());
    if (n == 0)
    {
        return false;
    }
    if (n >= 16)
    {
        irqPendenti &= ~(1ull << (n - 16));
    }
    pendente[n] = false;
    entraEccezione(n);
    return true;
}

void CortexM33::entraEccezione(int n)
{
    bool usaPsp = spsel && !gestore;
    bool conFp = fpca;
    uint32_t sp = usaPsp ? spProcess() : spMain();
    uint32_t dim = conFp ? 0x68 : 0x20;
    uint32_t allinea = ((sp - dim) & 4) ? 1 : 0;
    sp = (sp - dim) & ~4u;
    if (usaPsp)
    {
        impostaSpProcess(sp);
    }
    else
    {
        impostaSpMain(sp);
    }
    wr32(sp, r[0]);
    wr32(sp + 4, r[1]);
    wr32(sp + 8, r[2]);
    wr32(sp + 12, r[3]);
    wr32(sp + 16, r[12]);
    wr32(sp + 20, r[14]);
    wr32(sp + 24, r[15] & ~1u);
    wr32(sp + 28, (xpsr() & ~(1u << 9)) | (allinea << 9));
    if (conFp)
    {
        for (int i = 0; i < 16; i++)
        {
            wr32(sp + 32 + 4 * (uint32_t)i, s[i]);
        }
        wr32(sp + 96, fpscr);
        wr32(sp + 100, 0);
    }
    uint32_t exc = 0xffffff81u | 0x60u | (conFp ? 0u : 0x10u);
    if (!gestore)
    {
        exc |= 0x8u;
        if (spsel)
        {
            exc |= 0x4u;
        }
    }
    r[14] = exc;
    gestore = true;
    ipsr = (uint32_t)n;
    attivo[n] = true;
    itStato = 0;
    fpca = false;
    cambiaStack(false);
    registroEvento = true;
    r[15] = bus->leggi32(indice, vtor + 4u * (uint32_t)n) & ~1u;
    cicli += 12;
}

void CortexM33::esceEccezione(uint32_t exc)
{
    if (ipsr < (uint32_t)N_ECC)
    {
        attivo[ipsr] = false;
    }
    if (exc & 0x8)
    {
        gestore = false;
        cambiaStack((exc & 0x4) != 0);
    }
    else
    {
        gestore = true;
        cambiaStack(false);
    }
    uint32_t sp = r[13];
    r[0] = rd32(sp);
    r[1] = rd32(sp + 4);
    r[2] = rd32(sp + 8);
    r[3] = rd32(sp + 12);
    r[12] = rd32(sp + 16);
    r[14] = rd32(sp + 20);
    prossimo = rd32(sp + 24) & ~1u;
    uint32_t psr = rd32(sp + 28);
    uint32_t dim = 0x20;
    if (!(exc & 0x10))
    {
        for (int i = 0; i < 16; i++)
        {
            s[i] = rd32(sp + 32 + 4 * (uint32_t)i);
        }
        fpscr = rd32(sp + 96);
        dim = 0x68;
        fpca = true;
    }
    else
    {
        fpca = false;
    }
    r[13] = (sp + dim) | ((psr & (1u << 9)) ? 4u : 0u);
    impostaApsr(psr, true);
    itStato = ((psr >> 25) & 3) | (((psr >> 10) & 0x3f) << 2);
    ipsr = gestore ? (psr & 0x1ff) : 0;
    registroEvento = true;
    daControllare = true;
    ritornoEcc = true;
    cicli += 12;
}

bool CortexM33::condizione(int c) const
{
    bool ris = false;
    switch (c >> 1)
    {
        case 0:
            ris = fZ;
            break;
        case 1:
            ris = fC;
            break;
        case 2:
            ris = fN;
            break;
        case 3:
            ris = fV;
            break;
        case 4:
            ris = fC && !fZ;
            break;
        case 5:
            ris = fN == fV;
            break;
        case 6:
            ris = (fN == fV) && !fZ;
            break;
        default:
            ris = true;
            break;
    }
    if ((c & 1) && c != 15)
    {
        ris = !ris;
    }
    return ris;
}

uint32_t CortexM33::leggiSpeciale(int sysm) const
{
    uint32_t psr = xpsr();
    switch (sysm)
    {
        case 0:
            return psr & 0xf80f0000u;
        case 1:
            return psr & 0xf80f01ffu;
        case 2:
            return psr & 0xf80f0000u;
        case 3:
            return psr & 0xf80f01ffu;
        case 5:
        case 7:
            return ipsr;
        case 6:
            return 0;
        case 8:
            return spMain();
        case 9:
            return spProcess();
        case 10:
            return msplim;
        case 11:
            return psplim;
        case 16:
            return primask ? 1 : 0;
        case 17:
        case 18:
            return basepri;
        case 19:
            return faultmask ? 1 : 0;
        case 20:
            return (spsel ? 2u : 0u) | (npriv ? 1u : 0u) | (fpca ? 4u : 0u);
    }
    return 0;
}

void CortexM33::scriviSpeciale(int sysm, uint32_t mask, uint32_t v)
{
    switch (sysm)
    {
        case 0:
        case 1:
        case 2:
        case 3:
            if (mask & 2)
            {
                fN = (v & 0x80000000u) != 0;
                fZ = (v & 0x40000000u) != 0;
                fC = (v & 0x20000000u) != 0;
                fV = (v & 0x10000000u) != 0;
                fQ = (v & 0x08000000u) != 0;
            }
            if (mask & 1)
            {
                ge = (v >> 16) & 0xf;
            }
            break;
        case 8:
            impostaSpMain(v);
            break;
        case 9:
            impostaSpProcess(v);
            break;
        case 10:
            msplim = v & ~7u;
            break;
        case 11:
            psplim = v & ~7u;
            break;
        case 16:
            primask = (v & 1) != 0;
            daControllare = true;
            break;
        case 17:
            basepri = v & 0xf0;
            daControllare = true;
            break;
        case 18:
            if ((v & 0xf0) && (!basepri || (v & 0xf0) < basepri))
            {
                basepri = v & 0xf0;
            }
            daControllare = true;
            break;
        case 19:
            faultmask = (v & 1) != 0;
            daControllare = true;
            break;
        case 20:
            npriv = (v & 1) != 0;
            fpca = (v & 4) != 0;
            if (!gestore)
            {
                cambiaStack((v & 2) != 0);
            }
            break;
    }
}

void CortexM33::impostaIrq(int n, bool livello)
{
    if (n < 0 || n > 63)
    {
        return;
    }
    uint64_t b = 1ull << n;
    uint64_t prima = irqLinee;
    if (livello)
    {
        irqLinee |= b;
    }
    else
    {
        irqLinee &= ~b;
    }
    if (prima != irqLinee)
    {
        daControllare = true;
        if (livello)
        {
            if ((irqAbilitati & b) || (scr & 0x10))
            {
                attesa = false;
                registroEvento = true;
            }
        }
    }
}

void CortexM33::evento()
{
    registroEvento = true;
    attesa = false;
}

void CortexM33::sveglia()
{
    attesa = false;
}

int64_t CortexM33::cicliAlProssimoSystick() const
{
    if (!(stCsr & 1) || (stRvr & 0xffffff) == 0)
    {
        return INT64_MAX;
    }
    int64_t t = (int64_t)stCvr + 1;
    if (!(stCsr & 4))
    {
        t = t * cicliPerTickEsterno - stResto;
        if (t < 1)
        {
            t = 1;
        }
    }
    return t;
}

void CortexM33::avanzaSystick(int64_t c)
{
    cicliCyccnt += (uint64_t)c;
    if (!(stCsr & 1))
    {
        return;
    }
    if ((stRvr & 0xffffff) == 0)
    {
        stCvr = 0;
        return;
    }
    if (!(stCsr & 4))
    {
        int64_t k = cicliPerTickEsterno > 0 ? cicliPerTickEsterno : 1;
        stResto += c;
        c = stResto / k;
        stResto -= c * k;
    }
    while (c > 0)
    {
        if ((int64_t)stCvr >= c)
        {
            stCvr -= (uint32_t)c;
            return;
        }
        c -= (int64_t)stCvr + 1;
        stCvr = stRvr & 0xffffff;
        stConta = true;
        if (stCsr & 2)
        {
            pendente[ECC_SYSTICK] = true;
            daControllare = true;
            attesa = false;
        }
        int64_t periodo = (int64_t)(stRvr & 0xffffff) + 1;
        if (c > periodo)
        {
            c %= periodo;
        }
    }
}

uint32_t CortexM33::leggiPpb(uint32_t off)
{
    off &= 0xffff;
    switch (off)
    {
        case 0x1000:
            return dwtCtrl;
        case 0x1004:
            return (uint32_t)cicliCyccnt + cyccntBase;
        case 0xe004:
            return 1;
        case 0xe010:
        {
            uint32_t v = (stCsr & 7) | (stConta ? 0x10000u : 0u);
            stConta = false;
            return v;
        }
        case 0xe014:
            return stRvr;
        case 0xe018:
            return stCvr;
        case 0xe01c:
            return 0x0000270f;
        case 0xed00:
            return 0x411fd210;
        case 0xed04:
        {
            aggiornaPendentiIrq();
            int vp = eccezionePendente(PRIO_BASE + 1);
            uint32_t v = (pendente[ECC_NMI] ? 0x80000000u : 0) | (pendente[ECC_PENDSV] ? 0x10000000u : 0) |
                         (pendente[ECC_SYSTICK] ? 0x04000000u : 0) | ((uint32_t)vp << 12) | (ipsr & 0x1ff);
            for (int i = 16; i < N_ECC; i++)
            {
                if (pendente[i])
                {
                    v |= 1u << 22;
                }
            }
            return v;
        }
        case 0xed08:
            return vtor;
        case 0xed0c:
            return 0xfa050000u | (aircr & 0x700);
        case 0xed10:
            return scr;
        case 0xed14:
            return ccr;
        case 0xed18:
        case 0xed1c:
        case 0xed20:
        {
            int b = (int)(off - 0xed14);
            uint32_t v = 0;
            for (int k = 0; k < 4; k++)
            {
                v |= (uint32_t)prioSis[b + k] << (8 * k);
            }
            return v;
        }
        case 0xed24:
            return shcsr | (attivo[ECC_SVC] ? (1u << 7) : 0);
        case 0xed28:
        case 0xed2c:
        case 0xed30:
        case 0xed34:
        case 0xed38:
            return 0;
        case 0xed88:
            return cpacr;
        case 0xed8c:
            return 0xcff;
        case 0xed90:
            return 0x800;
        case 0xed94:
            return mpuCtrl;
        case 0xed98:
            return mpuRnr;
        case 0xed9c:
            return mpuRbar[mpuRnr & 7];
        case 0xeda0:
            return mpuRlar[mpuRnr & 7];
        case 0xedc0:
            return mpuMair[0];
        case 0xedc4:
            return mpuMair[1];
        case 0xedd0:
            return sauCtrl;
        case 0xedd4:
            return 8;
        case 0xedd8:
            return sauRnr;
        case 0xeddc:
            return sauRbar[sauRnr & 7];
        case 0xede0:
            return sauRlar[sauRnr & 7];
        case 0xedfc:
            return demcr;
        case 0xef34:
            return fpccr | (fpca ? 1u : 0u);
        case 0xef38:
            return fpcar;
        case 0xef3c:
            return fpdscr;
        case 0xef40:
            return 0x10110021;
        case 0xef44:
            return 0x11000011;
        case 0xef48:
            return 0x00000040;
    }
    if (off >= 0xe100 && off < 0xe108)
    {
        return (uint32_t)(irqAbilitati >> (8 * (off - 0xe100)));
    }
    if (off >= 0xe180 && off < 0xe188)
    {
        return (uint32_t)(irqAbilitati >> (8 * (off - 0xe180)));
    }
    if ((off >= 0xe200 && off < 0xe208) || (off >= 0xe280 && off < 0xe288))
    {
        aggiornaPendentiIrq();
        int base = (int)((off & 0x7) * 8);
        uint32_t v = 0;
        for (int i = 0; i < 32; i++)
        {
            if (base + i < 64 && pendente[16 + base + i])
            {
                v |= 1u << i;
            }
        }
        return v;
    }
    if (off >= 0xe300 && off < 0xe308)
    {
        int base = (int)((off & 0x7) * 8);
        uint32_t v = 0;
        for (int i = 0; i < 32; i++)
        {
            if (base + i < 64 && attivo[16 + base + i])
            {
                v |= 1u << i;
            }
        }
        return v;
    }
    if (off >= 0xe400 && off < 0xe440)
    {
        int b = (int)(off - 0xe400);
        uint32_t v = 0;
        for (int k = 0; k < 4; k++)
        {
            v |= (uint32_t)prioIrq[b + k] << (8 * k);
        }
        return v;
    }
    return 0;
}

void CortexM33::scriviPpb(uint32_t off, uint32_t v)
{
    off &= 0xffff;
    switch (off)
    {
        case 0x1000:
            dwtCtrl = (dwtCtrl & 0xf0000000u) | (v & 0x0fffffffu);
            return;
        case 0x1004:
            cyccntBase = v - (uint32_t)cicliCyccnt;
            return;
        case 0xe010:
            stCsr = v & 7;
            return;
        case 0xe014:
            stRvr = v & 0xffffff;
            return;
        case 0xe018:
            stCvr = 0;
            stConta = false;
            return;
        case 0xed04:
            if (v & 0x80000000u)
            {
                pendente[ECC_NMI] = true;
            }
            if (v & 0x10000000u)
            {
                pendente[ECC_PENDSV] = true;
            }
            if (v & 0x08000000u)
            {
                pendente[ECC_PENDSV] = false;
            }
            if (v & 0x04000000u)
            {
                pendente[ECC_SYSTICK] = true;
            }
            if (v & 0x02000000u)
            {
                pendente[ECC_SYSTICK] = false;
            }
            daControllare = true;
            return;
        case 0xed08:
            vtor = v & 0xffffff80u;
            return;
        case 0xed0c:
            if ((v >> 16) == 0x05fa)
            {
                aircr = v & 0x700;
                if (v & 4)
                {
                    ultimoErrore = "SYSRESETREQ";
                }
                daControllare = true;
            }
            return;
        case 0xed10:
            scr = v & 0x1e;
            return;
        case 0xed14:
            ccr = (v & 0x31b) | 0x200;
            return;
        case 0xed18:
        case 0xed1c:
        case 0xed20:
        {
            int b = (int)(off - 0xed14);
            for (int k = 0; k < 4; k++)
            {
                prioSis[b + k] = (uint8_t)((v >> (8 * k)) & 0xf0);
            }
            daControllare = true;
            return;
        }
        case 0xed24:
            shcsr = v & 0x003f0000u;
            return;
        case 0xed88:
            cpacr = v;
            return;
        case 0xed94:
            mpuCtrl = v & 7;
            return;
        case 0xed98:
            mpuRnr = v & 7;
            return;
        case 0xed9c:
            mpuRbar[mpuRnr & 7] = v;
            return;
        case 0xeda0:
            mpuRlar[mpuRnr & 7] = v;
            return;
        case 0xedc0:
            mpuMair[0] = v;
            return;
        case 0xedc4:
            mpuMair[1] = v;
            return;
        case 0xedd0:
            sauCtrl = v & 3;
            return;
        case 0xedd8:
            sauRnr = v & 7;
            return;
        case 0xeddc:
            sauRbar[sauRnr & 7] = v;
            return;
        case 0xede0:
            sauRlar[sauRnr & 7] = v;
            return;
        case 0xedfc:
            demcr = v;
            return;
        case 0xef00:
            if ((v & 0x1ff) < 64)
            {
                irqPendenti |= 1ull << (v & 0x1ff);
                daControllare = true;
                attesa = false;
            }
            return;
        case 0xef34:
            fpccr = (v & 0xfffffffeu);
            fpca = false;
            return;
        case 0xef38:
            fpcar = v & ~7u;
            return;
        case 0xef3c:
            fpdscr = v & 0x07c00000u;
            return;
    }
    if (off >= 0xe100 && off < 0xe108)
    {
        irqAbilitati |= (uint64_t)v << (8 * (off - 0xe100));
        daControllare = true;
        return;
    }
    if (off >= 0xe180 && off < 0xe188)
    {
        irqAbilitati &= ~((uint64_t)v << (8 * (off - 0xe180)));
        return;
    }
    if (off >= 0xe200 && off < 0xe208)
    {
        irqPendenti |= (uint64_t)v << (8 * (off - 0xe200));
        daControllare = true;
        attesa = false;
        return;
    }
    if (off >= 0xe280 && off < 0xe288)
    {
        irqPendenti &= ~((uint64_t)v << (8 * (off - 0xe280)));
        return;
    }
    if (off >= 0xe400 && off < 0xe440)
    {
        int b = (int)(off - 0xe400);
        for (int k = 0; k < 4; k++)
        {
            prioIrq[b + k] = (uint8_t)((v >> (8 * k)) & 0xf0);
        }
        daControllare = true;
    }
}

uint32_t CortexM33::rd32(uint32_t a)
{
    if (a & 3)
    {
        return bus->leggi8(indice, a) | ((uint32_t)bus->leggi8(indice, a + 1) << 8) | ((uint32_t)bus->leggi8(indice, a + 2) << 16) |
               ((uint32_t)bus->leggi8(indice, a + 3) << 24);
    }
    return bus->leggi32(indice, a);
}

uint32_t CortexM33::rd16(uint32_t a)
{
    if (a & 1)
    {
        return bus->leggi8(indice, a) | ((uint32_t)bus->leggi8(indice, a + 1) << 8);
    }
    return bus->leggi16(indice, a);
}

uint32_t CortexM33::rd8(uint32_t a)
{
    return bus->leggi8(indice, a);
}

void CortexM33::wr32(uint32_t a, uint32_t v)
{
    if (a & 3)
    {
        bus->scrivi8(indice, a, (uint8_t)v);
        bus->scrivi8(indice, a + 1, (uint8_t)(v >> 8));
        bus->scrivi8(indice, a + 2, (uint8_t)(v >> 16));
        bus->scrivi8(indice, a + 3, (uint8_t)(v >> 24));
        return;
    }
    bus->scrivi32(indice, a, v);
}

void CortexM33::wr16(uint32_t a, uint32_t v)
{
    if (a & 1)
    {
        bus->scrivi8(indice, a, (uint8_t)v);
        bus->scrivi8(indice, a + 1, (uint8_t)(v >> 8));
        return;
    }
    bus->scrivi16(indice, a, (uint16_t)v);
}

void CortexM33::wr8(uint32_t a, uint32_t v)
{
    bus->scrivi8(indice, a, (uint8_t)v);
}

uint32_t CortexM33::leggiR(int n) const
{
    if (n == 15)
    {
        return pcAtt + 4;
    }
    return r[n];
}

void CortexM33::scriviR(int n, uint32_t v)
{
    if (n == 15)
    {
        scriviPcAlu(v);
    }
    else
    {
        r[n] = v;
    }
}

void CortexM33::scriviPcAlu(uint32_t v)
{
    prossimo = v & ~1u;
}

void CortexM33::scriviPcBx(uint32_t v)
{
    if (gestore && (v >> 24) == 0xff)
    {
        esceEccezione(v);
    }
    else
    {
        prossimo = v & ~1u;
    }
}

void CortexM33::flagsNZ(uint32_t v)
{
    fN = (v >> 31) != 0;
    fZ = v == 0;
}

uint32_t CortexM33::somma(uint32_t a, uint32_t b, uint32_t c, bool flags)
{
    uint64_t u = (uint64_t)a + (uint64_t)b + c;
    uint32_t ris = (uint32_t)u;
    if (flags)
    {
        int64_t sg = (int64_t)(int32_t)a + (int64_t)(int32_t)b + (int64_t)c;
        fN = (ris >> 31) != 0;
        fZ = ris == 0;
        fC = (u >> 32) != 0;
        fV = sg != (int64_t)(int32_t)ris;
    }
    return ris;
}

uint32_t CortexM33::scorri(uint32_t v, int tipo, int n, bool &carry)
{
    if (n == 0 && tipo != 4)
    {
        return v;
    }
    switch (tipo)
    {
        case 0:
            if (n >= 33)
            {
                carry = false;
                return 0;
            }
            if (n == 32)
            {
                carry = v & 1;
                return 0;
            }
            carry = (v >> (32 - n)) & 1;
            return v << n;
        case 1:
            if (n >= 33)
            {
                carry = false;
                return 0;
            }
            if (n == 32)
            {
                carry = (v >> 31) & 1;
                return 0;
            }
            carry = (v >> (n - 1)) & 1;
            return v >> n;
        case 2:
            if (n >= 32)
            {
                carry = (v >> 31) & 1;
                return carry ? 0xffffffffu : 0;
            }
            carry = (v >> (n - 1)) & 1;
            return (uint32_t)((int32_t)v >> n);
        case 3:
        {
            int k = n & 31;
            uint32_t ris = k ? ((v >> k) | (v << (32 - k))) : v;
            carry = (ris >> 31) & 1;
            return ris;
        }
        case 4:
        {
            bool c = carry;
            carry = v & 1;
            return (v >> 1) | (c ? 0x80000000u : 0);
        }
    }
    return v;
}

uint32_t CortexM33::espandiImm(uint32_t imm12, bool &carry)
{
    uint32_t imm8 = imm12 & 0xff;
    if ((imm12 >> 10) == 0)
    {
        switch ((imm12 >> 8) & 3)
        {
            case 0:
                return imm8;
            case 1:
                return imm8 | (imm8 << 16);
            case 2:
                return (imm8 << 8) | (imm8 << 24);
            default:
                return imm8 | (imm8 << 8) | (imm8 << 16) | (imm8 << 24);
        }
    }
    uint32_t v = 0x80 | (imm12 & 0x7f);
    int rot = (int)((imm12 >> 7) & 0x1f);
    uint32_t ris = (v >> rot) | (v << (32 - rot));
    carry = (ris >> 31) & 1;
    return ris;
}

int CortexM33::passo()
{
    if (bloccato)
    {
        attesa = true;
        return 1;
    }
    if (daControllare && !inIt())
    {
        if (controllaEccezioni())
        {
            attesa = false;
            return 12;
        }
    }
    if (attesa)
    {
        if (((irqLinee | irqPendenti) & irqAbilitati) || pendente[ECC_SYSTICK] || pendente[ECC_PENDSV])
        {
            attesa = false;
            daControllare = true;
        }
        cicli += 1;
        return 1;
    }
    pcAtt = r[15];
    if (pcAtt < 0x8000 && bus->chiamataRom(indice, pcAtt))
    {
        if (r[15] == pcAtt)
        {
            prossimo = pcAtt;
            scriviPcBx(r[14]);
            r[15] = prossimo;
        }
        cicli += 4;
        return 4;
    }
    uint32_t h1 = bus->leggi16(indice, pcAtt);
    bool lungo = (h1 >> 11) >= 0x1d;
    uint32_t h2 = lungo ? bus->leggi16(indice, pcAtt + 2) : 0;
    prossimo = pcAtt + (lungo ? 4 : 2);
    costo = 1;
    bool eraIt = (h1 & 0xff00) == 0xbf00 && (h1 & 0xf) != 0;
    bool esegui = true;
    if (inIt())
    {
        esegui = condizione((int)(itStato >> 4));
    }
    bool ok = true;
    ritornoEcc = false;
    if (esegui)
    {
        ok = lungo ? esegui32(h1, h2) : esegui16(h1);
    }
    if (!ok)
    {
        char b[96];
        if (lungo)
        {
            std::snprintf(b, sizeof(b), "istruzione non emulata %04X %04X", (unsigned)h1, (unsigned)h2);
        }
        else
        {
            std::snprintf(b, sizeof(b), "istruzione non emulata %04X", (unsigned)h1);
        }
        errore(b, pcAtt);
        return 1;
    }
    if (!eraIt && !ritornoEcc && inIt())
    {
        if ((itStato & 7) == 0)
        {
            itStato = 0;
        }
        else
        {
            itStato = (itStato & 0xe0) | ((itStato << 1) & 0x1f);
        }
    }
    r[15] = prossimo;
    cicli += (uint64_t)costo;
    return costo;
}
