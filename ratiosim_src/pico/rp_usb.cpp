#include "rp_usb.h"
#include "rp2040.h"
#include <cstdio>
#include <cstdlib>
static bool DBG = getenv("USBDBG") != nullptr;

static const uint32_t SIE_VBUS = 1u << 0;
static const uint32_t SIE_CONNESSO = 1u << 16;
static const uint32_t SIE_SETUP = 1u << 17;
static const uint32_t SIE_TRANS = 1u << 18;
static const uint32_t SIE_RESET_BUS = 1u << 19;
static const uint32_t SIE_W1C = 0xff0e0800u | SIE_CONNESSO | SIE_SETUP | SIE_TRANS | SIE_RESET_BUS | (1u << 4);

static const uint32_t BC_PIENO = 1u << 15;
static const uint32_t BC_DISPONIBILE = 1u << 10;
static const uint32_t BC_LUNGHEZZA = 0x3ff;

static const int64_t RITARDO_NS = 10000;

UsbCdc::UsbCdc(Rp2040 *c, std::vector<uint8_t> *d) : chip(c), ram(d)
{
    reset();
}

void UsbCdc::reset()
{
    addrEndp = 0;
    mainCtrl = 0;
    sieCtrl = 0;
    sieStatus = 0;
    intEpCtrl = 0;
    buffStatus = 0;
    epAbort = 0;
    epAbortDone = 0;
    epStallArm = 0;
    nakPoll = 0;
    epStatusStallNak = 0;
    muxing = 0;
    pwr = 0;
    intE = 0;
    intF = 0;
    sof = 0;
    fase = FASE_SPENTA;
    tReset = INT64_MAX;
    for (int i = 0; i < 16; i++)
    {
        tIn[i] = INT64_MAX;
        tOut[i] = INT64_MAX;
        inPendente[i] = false;
        outPendente[i] = false;
    }
    datiEp0.clear();
    richiestiEp0 = 0;
    statoOutEp0 = false;
    descrittori.clear();
    epIn = -1;
    epOut = -1;
    interfacciaCdc = 0;
}

uint32_t UsbCdc::intRaw() const
{
    uint32_t r = 0;
    if (sieStatus & SIE_TRANS)
    {
        r |= 1u << 3;
    }
    if (buffStatus)
    {
        r |= 1u << 4;
    }
    if (sieStatus & (1u << 31))
    {
        r |= 1u << 5;
    }
    if (sieStatus & (1u << 29))
    {
        r |= 1u << 10;
    }
    if (sieStatus & SIE_VBUS)
    {
        r |= 1u << 11;
    }
    if (sieStatus & SIE_RESET_BUS)
    {
        r |= 1u << 12;
    }
    if (sieStatus & SIE_CONNESSO)
    {
        r |= 1u << 13;
    }
    if (sieStatus & (1u << 4))
    {
        r |= 1u << 14;
    }
    if (sieStatus & (1u << 11))
    {
        r |= 1u << 15;
    }
    if (sieStatus & SIE_SETUP)
    {
        r |= 1u << 16;
    }
    if (epAbortDone)
    {
        r |= 1u << 18;
    }
    if (epStatusStallNak)
    {
        r |= 1u << 19;
    }
    return r;
}

void UsbCdc::aggiornaIrq()
{
    chip->impostaIrq(IRQ_USB, ((intRaw() & intE) | intF) != 0);
}

uint32_t UsbCdc::leggi(uint32_t off)
{
    switch (off)
    {
        case 0x00:
            return addrEndp;
        case 0x40:
            return mainCtrl;
        case 0x48:
            return sof & 0x7ff;
        case 0x4c:
            return sieCtrl;
        case 0x50:
            return sieStatus;
        case 0x54:
            return intEpCtrl;
        case 0x58:
            return buffStatus;
        case 0x5c:
            return 0;
        case 0x60:
            return epAbort;
        case 0x64:
            return epAbortDone;
        case 0x68:
            return epStallArm;
        case 0x6c:
            return nakPoll;
        case 0x70:
            return epStatusStallNak;
        case 0x74:
            return muxing;
        case 0x78:
            return pwr;
        case 0x8c:
            return intRaw();
        case 0x90:
            return intE;
        case 0x94:
            return intF;
        case 0x98:
            return (intRaw() & intE) | intF;
    }
    return 0;
}

void UsbCdc::scrivi(uint32_t off, uint32_t v, uint32_t grezzo)
{
    if (DBG) fprintf(stderr, "%.3f W %02x=%08x g=%08x fase=%d\n", chip->ora()/1e6, off, v, grezzo, (int)fase);
    switch (off)
    {
        case 0x00:
            addrEndp = v;
            break;
        case 0x40:
            mainCtrl = v & 0x80000003u;
            break;
        case 0x44:
            sof = v & 0x7ff;
            break;
        case 0x4c:
            sieCtrl = v;
            if ((sieCtrl & (1u << 16)) && (mainCtrl & 1) && fase == FASE_SPENTA)
            {
                fase = FASE_RESET;
                tReset = chip->ora() + 10000000;
            }
            if (!(sieCtrl & (1u << 16)) && fase != FASE_SPENTA)
            {
                fase = FASE_SPENTA;
                tReset = INT64_MAX;
                for (int i = 0; i < 16; i++)
                {
                    tIn[i] = INT64_MAX;
                    tOut[i] = INT64_MAX;
                    inPendente[i] = false;
                    outPendente[i] = false;
                }
                sieStatus &= ~(SIE_CONNESSO | (3u << 2));
            }
            break;
        case 0x50:
        {
            uint32_t prima = sieStatus;
            sieStatus &= ~(grezzo & SIE_W1C);
            if ((prima & SIE_RESET_BUS) && !(sieStatus & SIE_RESET_BUS) && fase == FASE_RESET)
            {
                fase = FASE_INDIRIZZO;
                inviaSetup(0x00, 5, 1, 0, 0);
            }
            break;
        }
        case 0x54:
            intEpCtrl = v;
            break;
        case 0x58:
            buffStatus &= ~grezzo;
            break;
        case 0x60:
            epAbort = v;
            epAbortDone |= v;
            break;
        case 0x64:
            epAbortDone &= ~grezzo;
            break;
        case 0x68:
            epStallArm = v;
            break;
        case 0x6c:
            nakPoll = v;
            break;
        case 0x70:
            epStatusStallNak &= ~grezzo;
            break;
        case 0x74:
            muxing = v;
            break;
        case 0x78:
            pwr = v;
            if (v & (1u << 3))
            {
                if (v & (1u << 2))
                {
                    sieStatus |= SIE_VBUS;
                }
                else
                {
                    sieStatus &= ~SIE_VBUS;
                }
            }
            break;
        case 0x90:
            intE = v & 0xfffff;
            break;
        case 0x94:
            intF = v & 0xfffff;
            break;
    }
    aggiornaIrq();
}

uint32_t UsbCdc::controlloBuffer(int ep, bool out) const
{
    uint32_t o = 0x80 + (uint32_t)ep * 8 + (out ? 4 : 0);
    const uint8_t *p = &(*ram)[o];
    return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

void UsbCdc::scriviControlloBuffer(int ep, bool out, uint32_t v)
{
    uint32_t o = 0x80 + (uint32_t)ep * 8 + (out ? 4 : 0);
    uint8_t *p = &(*ram)[o];
    p[0] = (uint8_t)v;
    p[1] = (uint8_t)(v >> 8);
    p[2] = (uint8_t)(v >> 16);
    p[3] = (uint8_t)(v >> 24);
}

uint32_t UsbCdc::indirizzoBuffer(int ep, bool out) const
{
    if (ep == 0)
    {
        return 0x100;
    }
    uint32_t o = 0x08 + (uint32_t)(ep - 1) * 8 + (out ? 4 : 0);
    const uint8_t *p = &(*ram)[o];
    uint32_t c = (uint32_t)p[0] | ((uint32_t)p[1] << 8);
    return c & 0xffc0;
}

void UsbCdc::dpramScritta(uint32_t off)
{
    if (off < 0x80 || off >= 0x100 || fase == FASE_SPENTA)
    {
        return;
    }
    int ep = (int)((off - 0x80) / 8);
    bool out = ((off - 0x80) & 4) != 0;
    uint32_t bc = controlloBuffer(ep, out);
    if (DBG) fprintf(stderr, "%.3f BC ep%d %s %08x\n", chip->ora()/1e6, ep, out?"OUT":"IN", bc);
    if (!(bc & BC_DISPONIBILE))
    {
        return;
    }
    if (out)
    {
        if (!outPendente[ep])
        {
            outPendente[ep] = true;
            tOut[ep] = chip->ora() + RITARDO_NS;
        }
    }
    else
    {
        if (!inPendente[ep])
        {
            inPendente[ep] = true;
            tIn[ep] = chip->ora() + RITARDO_NS;
        }
    }
}

void UsbCdc::bufferPronto(int ep, bool out)
{
    buffStatus |= 1u << (ep * 2 + (out ? 1 : 0));
    aggiornaIrq();
}

void UsbCdc::inviaSetup(uint8_t tipo, uint8_t richiesta, uint16_t valore, uint16_t indice, uint16_t lunghezza)
{
    if (DBG) fprintf(stderr, "%.3f SETUP %02x %02x %04x %04x %d\n", chip->ora()/1e6, tipo, richiesta, valore, indice, lunghezza);
    uint8_t *p = ram->data();
    p[0] = tipo;
    p[1] = richiesta;
    p[2] = (uint8_t)valore;
    p[3] = (uint8_t)(valore >> 8);
    p[4] = (uint8_t)indice;
    p[5] = (uint8_t)(indice >> 8);
    p[6] = (uint8_t)lunghezza;
    p[7] = (uint8_t)(lunghezza >> 8);
    datiEp0.clear();
    richiestiEp0 = lunghezza;
    statoOutEp0 = false;
    inPendente[0] = false;
    outPendente[0] = false;
    tIn[0] = INT64_MAX;
    tOut[0] = INT64_MAX;
    sieStatus |= SIE_SETUP;
    aggiornaIrq();
}

void UsbCdc::analizzaDescrittori()
{
    size_t i = 0;
    int classeInterfaccia = -1;
    while (i + 2 <= descrittori.size())
    {
        int len = descrittori[i];
        if (len < 2 || i + (size_t)len > descrittori.size())
        {
            break;
        }
        int tipo = descrittori[i + 1];
        if (tipo == 4 && len >= 9)
        {
            classeInterfaccia = descrittori[i + 5];
            if (classeInterfaccia == 2)
            {
                interfacciaCdc = descrittori[i + 2];
            }
        }
        if (tipo == 5 && len >= 7 && classeInterfaccia == 10)
        {
            int ind = descrittori[i + 2];
            int attr = descrittori[i + 3];
            if ((attr & 3) == 2)
            {
                if (ind & 0x80)
                {
                    epIn = ind & 0xf;
                }
                else
                {
                    epOut = ind & 0xf;
                }
            }
        }
        i += (size_t)len;
    }
}

void UsbCdc::datiControllo(const uint8_t *d, int n, bool corto)
{
    datiEp0.insert(datiEp0.end(), d, d + n);
    if ((int)datiEp0.size() < richiestiEp0 && !corto)
    {
        return;
    }
    statoOutEp0 = true;
    if (outPendente[0] && tOut[0] == INT64_MAX)
    {
        tOut[0] = chip->ora() + RITARDO_NS;
    }
}

void UsbCdc::statoControllo()
{
    switch (fase)
    {
        case FASE_INDIRIZZO:
            fase = FASE_CONFIG_BREVE;
            inviaSetup(0x80, 6, 0x0200, 0, 9);
            break;
        case FASE_IMPOSTA_CONFIG:
            fase = FASE_LINE_CODING;
            inviaSetup(0x21, 0x20, 0, (uint16_t)interfacciaCdc, 7);
            break;
        case FASE_LINE_CODING_DATI:
            fase = FASE_LINEA;
            inviaSetup(0x21, 0x22, 3, (uint16_t)interfacciaCdc, 0);
            break;
        case FASE_LINEA:
            fase = FASE_PRONTA;
            break;
        default:
            break;
    }
}

void UsbCdc::completaIn(int ep)
{
    inPendente[ep] = false;
    tIn[ep] = INT64_MAX;
    uint32_t bc = controlloBuffer(ep, false);
    int n = (int)(bc & BC_LUNGHEZZA);
    uint32_t ind = indirizzoBuffer(ep, false);
    std::vector<uint8_t> d(ram->begin() + ind, ram->begin() + ind + n);
    bc &= ~(BC_DISPONIBILE | BC_PIENO);
    scriviControlloBuffer(ep, false, bc);
    bufferPronto(ep, false);
    if (ep == 0)
    {
        if (n == 0 && richiestiEp0 == (int)datiEp0.size() && !statoOutEp0)
        {
            statoControllo();
            return;
        }
        if (n == 0 && (fase == FASE_INDIRIZZO || fase == FASE_IMPOSTA_CONFIG || fase == FASE_LINE_CODING_DATI || fase == FASE_LINEA))
        {
            statoControllo();
            return;
        }
        datiControllo(d.data(), n, n < 64);
        return;
    }
    if (ep == epIn)
    {
        uscita.insert(uscita.end(), d.begin(), d.end());
    }
}

void UsbCdc::completaOut(int ep)
{
    uint32_t bc = controlloBuffer(ep, true);
    int max = (int)(bc & BC_LUNGHEZZA);
    uint32_t ind = indirizzoBuffer(ep, true);
    int n = 0;
    if (ep == 0)
    {
        if (fase == FASE_LINE_CODING && !statoOutEp0)
        {
            static const uint8_t lc[7] = {0x00, 0xc2, 0x01, 0x00, 0x00, 0x00, 0x08};
            n = max < 7 ? max : 7;
            for (int i = 0; i < n; i++)
            {
                (*ram)[ind + i] = lc[i];
            }
            fase = FASE_LINE_CODING_DATI;
        }
        else if (!statoOutEp0)
        {
            tOut[0] = INT64_MAX;
            return;
        }
        else
        {
            statoOutEp0 = false;
            if (fase == FASE_CONFIG_BREVE && datiEp0.size() >= 4)
            {
                int tot = datiEp0[2] | (datiEp0[3] << 8);
                fase = FASE_CONFIG_INTERA;
                outPendente[0] = false;
                tOut[0] = INT64_MAX;
                bc = (bc & ~(BC_DISPONIBILE | BC_LUNGHEZZA)) | BC_PIENO;
                scriviControlloBuffer(0, true, bc);
                bufferPronto(0, true);
                inviaSetup(0x80, 6, 0x0200, 0, (uint16_t)tot);
                return;
            }
            if (fase == FASE_CONFIG_INTERA)
            {
                descrittori = datiEp0;
                analizzaDescrittori();
                fase = FASE_IMPOSTA_CONFIG;
                outPendente[0] = false;
                tOut[0] = INT64_MAX;
                bc = (bc & ~(BC_DISPONIBILE | BC_LUNGHEZZA)) | BC_PIENO;
                scriviControlloBuffer(0, true, bc);
                bufferPronto(0, true);
                inviaSetup(0x00, 9, 1, 0, 0);
                return;
            }
        }
    }
    else if (ep == epOut)
    {
        if (ingresso.empty() || fase != FASE_PRONTA)
        {
            tOut[ep] = INT64_MAX;
            return;
        }
        while (n < max && !ingresso.empty())
        {
            (*ram)[ind + n] = ingresso.front();
            ingresso.pop_front();
            n++;
        }
    }
    else
    {
        tOut[ep] = INT64_MAX;
        return;
    }
    outPendente[ep] = false;
    tOut[ep] = INT64_MAX;
    bc = (bc & ~(BC_DISPONIBILE | BC_LUNGHEZZA)) | BC_PIENO | (uint32_t)n;
    scriviControlloBuffer(ep, true, bc);
    bufferPronto(ep, true);
}

void UsbCdc::ricevi(uint8_t b)
{
    ingresso.push_back(b);
    if (epOut >= 0 && outPendente[epOut] && tOut[epOut] == INT64_MAX)
    {
        tOut[epOut] = chip->ora() + RITARDO_NS;
    }
}

int64_t UsbCdc::prossimo() const
{
    int64_t t = tReset;
    for (int i = 0; i < 16; i++)
    {
        if (tIn[i] < t)
        {
            t = tIn[i];
        }
        if (tOut[i] < t)
        {
            t = tOut[i];
        }
    }
    return t;
}

void UsbCdc::aggiorna(int64_t ns)
{
    if (ns >= tReset)
    {
        tReset = INT64_MAX;
        sieStatus |= SIE_RESET_BUS | SIE_CONNESSO;
        sieStatus = (sieStatus & ~(3u << 2)) | (1u << 2);
        aggiornaIrq();
    }
    for (int giri = 0; giri < 4; giri++)
    {
        bool fatto = false;
        for (int i = 0; i < 16; i++)
        {
            if (ns >= tIn[i])
            {
                completaIn(i);
                fatto = true;
            }
            if (ns >= tOut[i])
            {
                completaOut(i);
                fatto = true;
            }
        }
        if (!fatto)
        {
            break;
        }
    }
}
