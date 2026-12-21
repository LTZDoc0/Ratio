#include "rp_m0.h"

#include <cstdio>

static const int ECC_NMI = 2;
static const int ECC_HARDFAULT = 3;
static const int ECC_SVC = 11;
static const int ECC_PENDSV = 14;
static const int ECC_SYSTICK = 15;
static const int PRIO_BASE = 4;

static inline uint32_t estendi8(uint32_t v)
{
    return (uint32_t)(int32_t)(int8_t)(v & 0xff);
}

static inline uint32_t estendi16(uint32_t v)
{
    return (uint32_t)(int32_t)(int16_t)(v & 0xffff);
}

CortexM0::CortexM0(Bus *b, int n) : Processore(b, n)
{
    std::memset(r, 0, sizeof(r));
    std::memset(attivo, 0, sizeof(attivo));
    std::memset(pendente, 0, sizeof(pendente));
    std::memset(prioIrq, 0, sizeof(prioIrq));
}

void CortexM0::reset(uint32_t v)
{
    std::memset(r, 0, sizeof(r));
    std::memset(attivo, 0, sizeof(attivo));
    std::memset(pendente, 0, sizeof(pendente));
    std::memset(prioIrq, 0, sizeof(prioIrq));
    fN = fZ = fC = fV = false;
    primask = false;
    spsel = false;
    npriv = false;
    gestore = false;
    ipsr = 0;
    irqAbilitati = 0;
    irqPendenti = 0;
    vtor = v;
    shpr2 = 0;
    shpr3 = 0;
    scr = 0;
    registroEvento = false;
    attesa = false;
    bloccato = false;
    daControllare = true;
    stCsr = 0;
    stRvr = 0;
    stCvr = 0;
    stConta = false;
    spAlt = 0;
    r[13] = bus->leggi32(indice, vtor) & ~3u;
    r[15] = bus->leggi32(indice, vtor + 4) & ~1u;
    cicli = 0;
    ultimoErrore.clear();
}

void CortexM0::errore(const char *t, uint32_t a)
{
    char b[160];
    std::snprintf(b, sizeof(b), "core %d: %s 0x%08X (pc 0x%08X)", indice, t, a, r[15]);
    ultimoErrore = b;
}

uint32_t CortexM0::xpsr() const
{
    return (fN ? 0x80000000u : 0) | (fZ ? 0x40000000u : 0) | (fC ? 0x20000000u : 0) | (fV ? 0x10000000u : 0) | (1u << 24) | (ipsr & 0x3f);
}

void CortexM0::impostaApsr(uint32_t v)
{
    fN = (v & 0x80000000u) != 0;
    fZ = (v & 0x40000000u) != 0;
    fC = (v & 0x20000000u) != 0;
    fV = (v & 0x10000000u) != 0;
}

void CortexM0::cambiaStack(bool processo)
{
    if (spsel != processo)
    {
        uint32_t t = r[13];
        r[13] = spAlt;
        spAlt = t;
        spsel = processo;
    }
}

uint32_t CortexM0::spMain() const
{
    return spsel ? spAlt : r[13];
}

uint32_t CortexM0::spProcess() const
{
    return spsel ? r[13] : spAlt;
}

void CortexM0::impostaSpMain(uint32_t v)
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

void CortexM0::impostaSpProcess(uint32_t v)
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

int CortexM0::prioEccezione(int n) const
{
    switch (n)
    {
        case ECC_NMI:
            return -2;
        case ECC_HARDFAULT:
            return -1;
        case ECC_SVC:
            return (int)(shpr2 >> 30);
        case ECC_PENDSV:
            return (int)((shpr3 >> 22) & 3);
        case ECC_SYSTICK:
            return (int)(shpr3 >> 30);
    }
    if (n >= 16 && n < 48)
    {
        return prioIrq[n - 16];
    }
    return PRIO_BASE;
}

int CortexM0::prioEsecuzione() const
{
    int p = PRIO_BASE;
    for (int n = 2; n < 48; n++)
    {
        if (attivo[n])
        {
            int q = prioEccezione(n);
            if (q < p)
            {
                p = q;
            }
        }
    }
    if (primask && p > 0)
    {
        p = 0;
    }
    return p;
}

void CortexM0::aggiornaPendentiIrq()
{
    for (int i = 0; i < 32; i++)
    {
        bool linea = ((irqLinee >> i) & 1) && !attivo[16 + i];
        pendente[16 + i] = linea || ((irqPendenti >> i) & 1);
    }
}

int CortexM0::eccezionePendente(int limite) const
{
    int migliore = 0;
    int prioMigliore = limite;
    if (pendente[ECC_NMI] && -2 < prioMigliore)
    {
        return ECC_NMI;
    }
    for (int n = 3; n < 48; n++)
    {
        if (!pendente[n])
        {
            continue;
        }
        if (n >= 16 && !((irqAbilitati >> (n - 16)) & 1))
        {
            continue;
        }
        int p = prioEccezione(n);
        if (p < prioMigliore)
        {
            prioMigliore = p;
            migliore = n;
        }
    }
    return migliore;
}

bool CortexM0::controllaEccezioni()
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
        irqPendenti &= ~(1u << (n - 16));
    }
    pendente[n] = false;
    entraEccezione(n);
    return true;
}

void CortexM0::entraEccezione(int n)
{
    bool usaPsp = spsel && !gestore;
    uint32_t sp = usaPsp ? spProcess() : spMain();
    uint32_t allinea = (sp & 4) ? 1 : 0;
    sp = (sp - 0x20) & ~4u;
    if (usaPsp)
    {
        impostaSpProcess(sp);
    }
    else
    {
        impostaSpMain(sp);
    }
    bus->scrivi32(indice, sp, r[0]);
    bus->scrivi32(indice, sp + 4, r[1]);
    bus->scrivi32(indice, sp + 8, r[2]);
    bus->scrivi32(indice, sp + 12, r[3]);
    bus->scrivi32(indice, sp + 16, r[12]);
    bus->scrivi32(indice, sp + 20, r[14]);
    bus->scrivi32(indice, sp + 24, r[15] & ~1u);
    bus->scrivi32(indice, sp + 28, (xpsr() & ~(1u << 9)) | (allinea << 9));
    if (gestore)
    {
        r[14] = 0xfffffff1u;
    }
    else
    {
        r[14] = spsel ? 0xfffffffdu : 0xfffffff9u;
    }
    gestore = true;
    ipsr = (uint32_t)n;
    attivo[n] = true;
    cambiaStack(false);
    registroEvento = true;
    r[15] = bus->leggi32(indice, vtor + 4u * (uint32_t)n) & ~1u;
    cicli += 15;
}

void CortexM0::esceEccezione(uint32_t exc)
{
    if (ipsr < 48)
    {
        attivo[ipsr] = false;
    }
    uint32_t sp;
    switch (exc & 0xf)
    {
        case 0x1:
            gestore = true;
            cambiaStack(false);
            sp = r[13];
            break;
        case 0xd:
            gestore = false;
            cambiaStack(true);
            sp = r[13];
            break;
        default:
            gestore = false;
            cambiaStack(false);
            sp = r[13];
            break;
    }
    r[0] = bus->leggi32(indice, sp);
    r[1] = bus->leggi32(indice, sp + 4);
    r[2] = bus->leggi32(indice, sp + 8);
    r[3] = bus->leggi32(indice, sp + 12);
    r[12] = bus->leggi32(indice, sp + 16);
    r[14] = bus->leggi32(indice, sp + 20);
    r[15] = bus->leggi32(indice, sp + 24) & ~1u;
    uint32_t psr = bus->leggi32(indice, sp + 28);
    r[13] = (sp + 0x20) | ((psr & (1u << 9)) ? 4u : 0u);
    impostaApsr(psr);
    ipsr = gestore ? (psr & 0x3f) : 0;
    registroEvento = true;
    daControllare = true;
    cicli += 15;
}

void CortexM0::bxScriviPc(uint32_t v)
{
    if (gestore && (v >> 28) == 0xf)
    {
        esceEccezione(v & 0x0fffffff);
    }
    else
    {
        r[15] = v & ~1u;
    }
}

uint32_t CortexM0::somma(uint32_t a, uint32_t b, uint32_t c)
{
    uint64_t u = (uint64_t)a + (uint64_t)b + c;
    int64_t s = (int64_t)(int32_t)a + (int64_t)(int32_t)b + (int64_t)c;
    uint32_t ris = (uint32_t)u;
    fN = (ris >> 31) != 0;
    fZ = ris == 0;
    fC = (u >> 32) != 0;
    fV = s != (int64_t)(int32_t)ris;
    return ris;
}

bool CortexM0::condizione(int c) const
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

uint32_t CortexM0::leggiSpeciale(int sysm) const
{
    switch (sysm)
    {
        case 0:
            return xpsr() & 0xf0000000u;
        case 1:
            return xpsr() & 0xf000003fu;
        case 2:
            return xpsr() & 0xf0000000u;
        case 3:
            return xpsr();
        case 5:
            return ipsr;
        case 6:
            return 0;
        case 7:
            return ipsr;
        case 8:
            return spMain();
        case 9:
            return spProcess();
        case 16:
            return primask ? 1 : 0;
        case 20:
            return (spsel ? 2u : 0u) | (npriv ? 1u : 0u);
    }
    return 0;
}

void CortexM0::scriviSpeciale(int sysm, uint32_t v)
{
    switch (sysm)
    {
        case 0:
        case 1:
        case 2:
        case 3:
            impostaApsr(v);
            break;
        case 8:
            impostaSpMain(v);
            break;
        case 9:
            impostaSpProcess(v);
            break;
        case 16:
            primask = (v & 1) != 0;
            daControllare = true;
            break;
        case 20:
            npriv = (v & 1) != 0;
            if (!gestore)
            {
                cambiaStack((v & 2) != 0);
            }
            break;
    }
}

void CortexM0::impostaIrq(int n, bool livello)
{
    if (n < 0 || n > 31)
    {
        return;
    }
    uint32_t b = 1u << n;
    uint32_t prima = irqLinee;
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
                if (attesa)
                {
                    attesa = false;
                }
                registroEvento = true;
            }
        }
    }
}

void CortexM0::evento()
{
    registroEvento = true;
    attesa = false;
}

void CortexM0::sveglia()
{
    attesa = false;
}

int64_t CortexM0::cicliAlProssimoSystick() const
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

void CortexM0::avanzaSystick(int64_t c)
{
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

uint32_t CortexM0::leggiPpb(uint32_t off)
{
    switch (off)
    {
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
        case 0xe100:
        case 0xe180:
            return irqAbilitati;
        case 0xe200:
        case 0xe280:
            aggiornaPendentiIrq();
            {
                uint32_t v = 0;
                for (int i = 0; i < 32; i++)
                {
                    if (pendente[16 + i])
                    {
                        v |= 1u << i;
                    }
                }
                return v;
            }
        case 0xed00:
            return 0x410cc601;
        case 0xed04:
        {
            aggiornaPendentiIrq();
            int vp = eccezionePendente(PRIO_BASE + 1);
            uint32_t v = (pendente[ECC_NMI] ? 0x80000000u : 0) | (pendente[ECC_PENDSV] ? 0x10000000u : 0) |
                         (pendente[ECC_SYSTICK] ? 0x04000000u : 0) | ((uint32_t)vp << 12) | (ipsr & 0x3f);
            for (int i = 16; i < 48; i++)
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
            return 0xfa050000;
        case 0xed10:
            return scr;
        case 0xed14:
            return 0x204;
        case 0xed1c:
            return shpr2;
        case 0xed20:
            return shpr3;
        case 0xed24:
            return attivo[ECC_SVC] ? (1u << 15) : 0;
        case 0xed90:
            return 0x800;
    }
    if (off >= 0xe400 && off < 0xe420)
    {
        int b = (int)(off - 0xe400);
        uint32_t v = 0;
        for (int k = 0; k < 4; k++)
        {
            v |= (uint32_t)prioIrq[b + k] << (8 * k + 6);
        }
        return v;
    }
    return 0;
}

void CortexM0::scriviPpb(uint32_t off, uint32_t v)
{
    switch (off)
    {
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
        case 0xe100:
            irqAbilitati |= v;
            daControllare = true;
            return;
        case 0xe180:
            irqAbilitati &= ~v;
            return;
        case 0xe200:
            irqPendenti |= v;
            daControllare = true;
            attesa = false;
            return;
        case 0xe280:
            irqPendenti &= ~v;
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
            vtor = v & 0xffffff00u;
            return;
        case 0xed0c:
            if ((v >> 16) == 0x05fa && (v & 4))
            {
                ultimoErrore = "SYSRESETREQ";
            }
            return;
        case 0xed10:
            scr = v & 0x16;
            return;
        case 0xed1c:
            shpr2 = v & 0xc0000000u;
            daControllare = true;
            return;
        case 0xed20:
            shpr3 = v & 0xc0c00000u;
            daControllare = true;
            return;
    }
    if (off >= 0xe400 && off < 0xe420)
    {
        int b = (int)(off - 0xe400);
        for (int k = 0; k < 4; k++)
        {
            prioIrq[b + k] = (uint8_t)((v >> (8 * k + 6)) & 3);
        }
        daControllare = true;
    }
}

int CortexM0::passo()
{
    if (bloccato)
    {
        attesa = true;
        return 1;
    }
    if (daControllare)
    {
        if (controllaEccezioni())
        {
            attesa = false;
        }
    }
    if (attesa)
    {
        return 1;
    }
    uint32_t pcIstr = r[15];
    uint32_t op = bus->leggi16(indice, pcIstr);
    r[15] = pcIstr + 2;
    int dc = 1;
    uint32_t pcLett = pcIstr + 4;
    switch (op >> 12)
    {
        case 0x0:
        case 0x1:
        {
            int sub = (op >> 11) & 3;
            if ((op >> 11) == 0)
            {
                uint32_t imm = (op >> 6) & 31;
                uint32_t m = r[(op >> 3) & 7];
                uint32_t ris = m << imm;
                if (imm)
                {
                    fC = ((m >> (32 - imm)) & 1) != 0;
                }
                r[op & 7] = ris;
                fN = (ris >> 31) != 0;
                fZ = ris == 0;
            }
            else if ((op >> 11) == 1)
            {
                uint32_t imm = (op >> 6) & 31;
                uint32_t m = r[(op >> 3) & 7];
                uint32_t ris;
                if (imm == 0)
                {
                    fC = (m >> 31) != 0;
                    ris = 0;
                }
                else
                {
                    fC = ((m >> (imm - 1)) & 1) != 0;
                    ris = m >> imm;
                }
                r[op & 7] = ris;
                fN = (ris >> 31) != 0;
                fZ = ris == 0;
            }
            else if ((op >> 11) == 2)
            {
                uint32_t imm = (op >> 6) & 31;
                uint32_t m = r[(op >> 3) & 7];
                uint32_t ris;
                if (imm == 0)
                {
                    fC = (m >> 31) != 0;
                    ris = (m >> 31) ? 0xffffffffu : 0u;
                }
                else
                {
                    fC = ((m >> (imm - 1)) & 1) != 0;
                    ris = (uint32_t)((int32_t)m >> imm);
                }
                r[op & 7] = ris;
                fN = (ris >> 31) != 0;
                fZ = ris == 0;
            }
            else
            {
                (void)sub;
                int tipo = (op >> 9) & 3;
                uint32_t rn = r[(op >> 3) & 7];
                uint32_t val = (tipo & 2) ? ((op >> 6) & 7) : r[(op >> 6) & 7];
                if (tipo & 1)
                {
                    r[op & 7] = somma(rn, ~val, 1);
                }
                else
                {
                    r[op & 7] = somma(rn, val, 0);
                }
            }
            break;
        }
        case 0x2:
        case 0x3:
        {
            int rd = (op >> 8) & 7;
            uint32_t imm = op & 0xff;
            switch ((op >> 11) & 3)
            {
                case 0:
                    r[rd] = imm;
                    fN = false;
                    fZ = imm == 0;
                    break;
                case 1:
                    somma(r[rd], ~imm, 1);
                    break;
                case 2:
                    r[rd] = somma(r[rd], imm, 0);
                    break;
                default:
                    r[rd] = somma(r[rd], ~imm, 1);
                    break;
            }
            break;
        }
        case 0x4:
        {
            if ((op >> 10) == 0x10)
            {
                int rdn = op & 7;
                uint32_t m = r[(op >> 3) & 7];
                uint32_t a = r[rdn];
                uint32_t ris = 0;
                bool scrivi = true;
                bool logico = true;
                switch ((op >> 6) & 15)
                {
                    case 0x0:
                        ris = a & m;
                        break;
                    case 0x1:
                        ris = a ^ m;
                        break;
                    case 0x2:
                    {
                        uint32_t s = m & 0xff;
                        if (s == 0)
                        {
                            ris = a;
                        }
                        else if (s < 32)
                        {
                            fC = ((a >> (32 - s)) & 1) != 0;
                            ris = a << s;
                        }
                        else
                        {
                            fC = (s == 32) ? ((a & 1) != 0) : false;
                            ris = 0;
                        }
                        break;
                    }
                    case 0x3:
                    {
                        uint32_t s = m & 0xff;
                        if (s == 0)
                        {
                            ris = a;
                        }
                        else if (s < 32)
                        {
                            fC = ((a >> (s - 1)) & 1) != 0;
                            ris = a >> s;
                        }
                        else
                        {
                            fC = (s == 32) ? ((a >> 31) != 0) : false;
                            ris = 0;
                        }
                        break;
                    }
                    case 0x4:
                    {
                        uint32_t s = m & 0xff;
                        if (s == 0)
                        {
                            ris = a;
                        }
                        else if (s < 32)
                        {
                            fC = ((a >> (s - 1)) & 1) != 0;
                            ris = (uint32_t)((int32_t)a >> s);
                        }
                        else
                        {
                            fC = (a >> 31) != 0;
                            ris = fC ? 0xffffffffu : 0u;
                        }
                        break;
                    }
                    case 0x5:
                        ris = somma(a, m, fC ? 1 : 0);
                        logico = false;
                        break;
                    case 0x6:
                        ris = somma(a, ~m, fC ? 1 : 0);
                        logico = false;
                        break;
                    case 0x7:
                    {
                        uint32_t s = m & 0xff;
                        if (s == 0)
                        {
                            ris = a;
                        }
                        else
                        {
                            uint32_t k = s & 31;
                            ris = k ? ((a >> k) | (a << (32 - k))) : a;
                            fC = (ris >> 31) != 0;
                        }
                        break;
                    }
                    case 0x8:
                        ris = a & m;
                        scrivi = false;
                        break;
                    case 0x9:
                        ris = somma(0, ~m, 1);
                        logico = false;
                        break;
                    case 0xa:
                        somma(a, ~m, 1);
                        scrivi = false;
                        logico = false;
                        break;
                    case 0xb:
                        somma(a, m, 0);
                        scrivi = false;
                        logico = false;
                        break;
                    case 0xc:
                        ris = a | m;
                        break;
                    case 0xd:
                        ris = a * m;
                        break;
                    case 0xe:
                        ris = a & ~m;
                        break;
                    default:
                        ris = ~m;
                        break;
                }
                if (logico)
                {
                    fN = (ris >> 31) != 0;
                    fZ = ris == 0;
                }
                if (scrivi)
                {
                    r[rdn] = ris;
                }
            }
            else if ((op >> 10) == 0x11)
            {
                int tipo = (op >> 8) & 3;
                int rm = (op >> 3) & 15;
                int rdn = ((op >> 4) & 8) | (op & 7);
                uint32_t vm = rm == 15 ? pcLett : r[rm];
                if (tipo == 0)
                {
                    uint32_t vd = rdn == 15 ? pcLett : r[rdn];
                    uint32_t ris = vd + vm;
                    if (rdn == 15)
                    {
                        r[15] = ris & ~1u;
                        dc += 1;
                    }
                    else if (rdn == 13)
                    {
                        r[13] = ris & ~3u;
                    }
                    else
                    {
                        r[rdn] = ris;
                    }
                }
                else if (tipo == 1)
                {
                    uint32_t vd = rdn == 15 ? pcLett : r[rdn];
                    somma(vd, ~vm, 1);
                }
                else if (tipo == 2)
                {
                    if (rdn == 15)
                    {
                        r[15] = vm & ~1u;
                        dc += 1;
                    }
                    else if (rdn == 13)
                    {
                        r[13] = vm & ~3u;
                    }
                    else
                    {
                        r[rdn] = vm;
                    }
                }
                else
                {
                    uint32_t dest = r[rm];
                    if (op & 0x80)
                    {
                        r[14] = (pcIstr + 2) | 1u;
                        r[15] = dest & ~1u;
                    }
                    else
                    {
                        bxScriviPc(dest);
                    }
                    dc += 1;
                }
            }
            else
            {
                uint32_t ind = (pcLett & ~3u) + ((op & 0xff) << 2);
                r[(op >> 8) & 7] = bus->leggi32(indice, ind);
                dc += bus->attesaAccesso(ind);
            }
            break;
        }
        case 0x5:
        {
            uint32_t ind = r[(op >> 3) & 7] + r[(op >> 6) & 7];
            int rt = op & 7;
            dc += bus->attesaAccesso(ind);
            switch ((op >> 9) & 7)
            {
                case 0:
                    bus->scrivi32(indice, ind, r[rt]);
                    break;
                case 1:
                    bus->scrivi16(indice, ind, (uint16_t)r[rt]);
                    break;
                case 2:
                    bus->scrivi8(indice, ind, (uint8_t)r[rt]);
                    break;
                case 3:
                    r[rt] = estendi8(bus->leggi8(indice, ind));
                    break;
                case 4:
                    r[rt] = bus->leggi32(indice, ind);
                    break;
                case 5:
                    r[rt] = bus->leggi16(indice, ind);
                    break;
                case 6:
                    r[rt] = bus->leggi8(indice, ind);
                    break;
                default:
                    r[rt] = estendi16(bus->leggi16(indice, ind));
                    break;
            }
            break;
        }
        case 0x6:
        {
            uint32_t ind = r[(op >> 3) & 7] + (((op >> 6) & 31) << 2);
            dc += bus->attesaAccesso(ind);
            if (op & 0x800)
            {
                r[op & 7] = bus->leggi32(indice, ind);
            }
            else
            {
                bus->scrivi32(indice, ind, r[op & 7]);
            }
            break;
        }
        case 0x7:
        {
            uint32_t ind = r[(op >> 3) & 7] + ((op >> 6) & 31);
            dc += bus->attesaAccesso(ind);
            if (op & 0x800)
            {
                r[op & 7] = bus->leggi8(indice, ind);
            }
            else
            {
                bus->scrivi8(indice, ind, (uint8_t)r[op & 7]);
            }
            break;
        }
        case 0x8:
        {
            uint32_t ind = r[(op >> 3) & 7] + (((op >> 6) & 31) << 1);
            dc += bus->attesaAccesso(ind);
            if (op & 0x800)
            {
                r[op & 7] = bus->leggi16(indice, ind);
            }
            else
            {
                bus->scrivi16(indice, ind, (uint16_t)r[op & 7]);
            }
            break;
        }
        case 0x9:
        {
            uint32_t ind = r[13] + ((op & 0xff) << 2);
            dc += bus->attesaAccesso(ind);
            if (op & 0x800)
            {
                r[(op >> 8) & 7] = bus->leggi32(indice, ind);
            }
            else
            {
                bus->scrivi32(indice, ind, r[(op >> 8) & 7]);
            }
            break;
        }
        case 0xa:
        {
            uint32_t imm = (op & 0xff) << 2;
            if (op & 0x800)
            {
                r[(op >> 8) & 7] = r[13] + imm;
            }
            else
            {
                r[(op >> 8) & 7] = (pcLett & ~3u) + imm;
            }
            break;
        }
        case 0xb:
        {
            if ((op & 0xff00) == 0xb000)
            {
                uint32_t imm = (op & 0x7f) << 2;
                if (op & 0x80)
                {
                    r[13] -= imm;
                }
                else
                {
                    r[13] += imm;
                }
            }
            else if ((op & 0xff00) == 0xb200)
            {
                uint32_t m = r[(op >> 3) & 7];
                int rd = op & 7;
                switch ((op >> 6) & 3)
                {
                    case 0:
                        r[rd] = estendi16(m);
                        break;
                    case 1:
                        r[rd] = estendi8(m);
                        break;
                    case 2:
                        r[rd] = m & 0xffff;
                        break;
                    default:
                        r[rd] = m & 0xff;
                        break;
                }
            }
            else if ((op & 0xfe00) == 0xb400)
            {
                int n = 0;
                for (int i = 0; i < 9; i++)
                {
                    if (op & (1u << i))
                    {
                        n++;
                    }
                }
                uint32_t ind = r[13] - 4u * (uint32_t)n;
                r[13] = ind;
                for (int i = 0; i < 8; i++)
                {
                    if (op & (1u << i))
                    {
                        bus->scrivi32(indice, ind, r[i]);
                        ind += 4;
                    }
                }
                if (op & 0x100)
                {
                    bus->scrivi32(indice, ind, r[14]);
                }
                dc += n;
            }
            else if ((op & 0xfe00) == 0xbc00)
            {
                uint32_t ind = r[13];
                for (int i = 0; i < 8; i++)
                {
                    if (op & (1u << i))
                    {
                        r[i] = bus->leggi32(indice, ind);
                        ind += 4;
                        dc++;
                    }
                }
                if (op & 0x100)
                {
                    uint32_t nuovo = bus->leggi32(indice, ind);
                    r[13] = ind + 4;
                    bxScriviPc(nuovo);
                    dc += 3;
                }
                else
                {
                    r[13] = ind;
                }
            }
            else if ((op & 0xffe8) == 0xb660)
            {
                primask = (op & 0x10) != 0;
                daControllare = true;
            }
            else if ((op & 0xff00) == 0xba00)
            {
                uint32_t m = r[(op >> 3) & 7];
                int rd = op & 7;
                switch ((op >> 6) & 3)
                {
                    case 0:
                        r[rd] = (m >> 24) | ((m >> 8) & 0xff00) | ((m << 8) & 0xff0000) | (m << 24);
                        break;
                    case 1:
                        r[rd] = ((m >> 8) & 0x00ff00ffu) | ((m << 8) & 0xff00ff00u);
                        break;
                    case 3:
                        r[rd] = estendi16(((m >> 8) & 0xff) | ((m & 0xff) << 8));
                        break;
                    default:
                        entraEccezione(ECC_HARDFAULT);
                        break;
                }
            }
            else if ((op & 0xff00) == 0xbe00)
            {
                r[15] = pcIstr;
                errore("BKPT", op & 0xff);
                bloccato = true;
            }
            else if ((op & 0xff00) == 0xbf00)
            {
                switch ((op >> 4) & 0xf)
                {
                    case 2:
                        dc += 1;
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
                        dc += 1;
                        attesa = true;
                        daControllare = true;
                        break;
                    case 4:
                        bus->segnalaEvento(indice);
                        break;
                    default:
                        break;
                }
            }
            else
            {
                errore("istruzione non valida", op);
                entraEccezione(ECC_HARDFAULT);
            }
            break;
        }
        case 0xc:
        {
            int rn = (op >> 8) & 7;
            uint32_t ind = r[rn];
            if (op & 0x800)
            {
                for (int i = 0; i < 8; i++)
                {
                    if (op & (1u << i))
                    {
                        r[i] = bus->leggi32(indice, ind);
                        ind += 4;
                        dc++;
                    }
                }
                if (!(op & (1u << rn)))
                {
                    r[rn] = ind;
                }
            }
            else
            {
                for (int i = 0; i < 8; i++)
                {
                    if (op & (1u << i))
                    {
                        bus->scrivi32(indice, ind, r[i]);
                        ind += 4;
                        dc++;
                    }
                }
                r[rn] = ind;
            }
            break;
        }
        case 0xd:
        {
            int c = (op >> 8) & 15;
            if (c == 15)
            {
                pendente[ECC_SVC] = true;
                daControllare = true;
            }
            else if (c == 14)
            {
                r[15] = pcIstr;
                errore("UDF", op);
                entraEccezione(ECC_HARDFAULT);
            }
            else if (condizione(c))
            {
                r[15] = pcLett + (estendi8(op) << 1);
                dc += 1;
            }
            break;
        }
        case 0xe:
        {
            if (op & 0x800)
            {
                errore("istruzione non valida", op);
                entraEccezione(ECC_HARDFAULT);
            }
            else
            {
                uint32_t off = op & 0x7ff;
                if (off & 0x400)
                {
                    off |= 0xfffff800u;
                }
                r[15] = pcLett + (off << 1);
                dc += 1;
            }
            break;
        }
        default:
        {
            uint32_t op2 = bus->leggi16(indice, pcIstr + 2);
            r[15] = pcIstr + 4;
            if ((op & 0xf800) == 0xf000 && (op2 & 0xd000) == 0xd000)
            {
                uint32_t s = (op >> 10) & 1;
                uint32_t j1 = (op2 >> 13) & 1;
                uint32_t j2 = (op2 >> 11) & 1;
                uint32_t i1 = 1 - (j1 ^ s);
                uint32_t i2 = 1 - (j2 ^ s);
                uint32_t off = (s << 24) | (i1 << 23) | (i2 << 22) | ((op & 0x3ff) << 12) | ((op2 & 0x7ff) << 1);
                if (s)
                {
                    off |= 0xfe000000u;
                }
                r[14] = (pcIstr + 4) | 1u;
                r[15] = pcIstr + 4 + off;
                dc += 3;
            }
            else if ((op & 0xfff0) == 0xf3b0 && (op2 & 0xff00) == 0x8f00)
            {
                dc += 2;
            }
            else if ((op & 0xfff0) == 0xf3e0 && (op2 & 0xf000) == 0x8000)
            {
                r[(op2 >> 8) & 15] = leggiSpeciale(op2 & 0xff);
                dc += 2;
            }
            else if ((op & 0xfff0) == 0xf380 && (op2 & 0xff00) == 0x8800)
            {
                scriviSpeciale(op2 & 0xff, r[op & 15]);
                dc += 2;
            }
            else
            {
                r[15] = pcIstr;
                errore("istruzione a 32 bit non valida", (op << 16) | op2);
                entraEccezione(ECC_HARDFAULT);
            }
            break;
        }
    }
    cicli += (uint64_t)dc;
    return dc;
}
