#include "rp2040.h"
#include "rp_m0.h"
#include "rp_rv.h"
#include "rp_m33.h"

#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <fstream>

static const uint32_t FLASH_BASE = 0x10000000;
static const uint32_t SRAM_BASE = 0x20000000;

static inline uint32_t l32(const uint8_t *p)
{
    return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) | ((uint32_t)p[3] << 24);
}

static inline void s32(uint8_t *p, uint32_t v)
{
    p[0] = (uint8_t)v;
    p[1] = (uint8_t)(v >> 8);
    p[2] = (uint8_t)(v >> 16);
    p[3] = (uint8_t)(v >> 24);
}

Uart::Uart(Rp2040 *c, int n) : numero(n), chip(c)
{
    reset();
}

void Uart::reset()
{
    fifoTx.clear();
    fifoRx.clear();
    ibrd = 0;
    fbrd = 0;
    lcrH = 0;
    cr = 0x300;
    ifls = 0x12;
    imsc = 0;
    ris = 0;
    dmacr = 0;
    trasmette = false;
    lineaTx = true;
    timeoutRx = INT64_MAX;
    prossimoRx = 0;
}

double Uart::nsPerBit() const
{
    double div = (double)ibrd + (double)fbrd / 64.0;
    if (div <= 0 || chip->clkPeri() <= 0)
    {
        return 8680.0;
    }
    return 1e9 * 16.0 * div / chip->clkPeri();
}

int Uart::livelloFifo(int campo) const
{
    static const int livelli[5] = {4, 8, 16, 24, 28};
    int k = campo & 7;
    if (k > 4)
    {
        k = 4;
    }
    return livelli[k];
}

void Uart::aggiornaIrq()
{
    bool fen = (lcrH & 0x10) != 0;
    int dimTx = fen ? 32 : 1;
    if (fen)
    {
        if ((int)fifoTx.size() <= dimTx - livelloFifo(ifls & 7) || fifoTx.empty())
        {
            ris |= 0x20;
        }
        if ((int)fifoRx.size() >= livelloFifo((ifls >> 3) & 7))
        {
            ris |= 0x10;
        }
    }
    else
    {
        if (fifoTx.empty())
        {
            ris |= 0x20;
        }
        if (!fifoRx.empty())
        {
            ris |= 0x10;
        }
    }
    chip->impostaIrq(numero == 0 ? IRQ_UART0 : IRQ_UART1, (ris & imsc) != 0);
}

uint32_t Uart::leggi(uint32_t off)
{
    switch (off)
    {
        case 0x00:
        {
            if (fifoRx.empty())
            {
                return 0;
            }
            uint16_t v = fifoRx.front();
            fifoRx.pop_front();
            if (fifoRx.empty())
            {
                ris &= ~0x50u;
                timeoutRx = INT64_MAX;
            }
            else if ((lcrH & 0x10) && (int)fifoRx.size() < livelloFifo((ifls >> 3) & 7))
            {
                ris &= ~0x10u;
            }
            aggiornaIrq();
            return v;
        }
        case 0x04:
            return 0;
        case 0x18:
        {
            bool fen = (lcrH & 0x10) != 0;
            int dimTx = fen ? 32 : 1;
            int dimRx = fen ? 32 : 1;
            uint32_t v = 0;
            if (trasmette || !fifoTx.empty())
            {
                v |= 0x08;
            }
            if (fifoRx.empty())
            {
                v |= 0x10;
            }
            if ((int)fifoTx.size() >= dimTx)
            {
                v |= 0x20;
            }
            if ((int)fifoRx.size() >= dimRx)
            {
                v |= 0x40;
            }
            if (fifoTx.empty())
            {
                v |= 0x80;
            }
            return v;
        }
        case 0x24:
            return ibrd;
        case 0x28:
            return fbrd;
        case 0x2c:
            return lcrH;
        case 0x30:
            return cr;
        case 0x34:
            return ifls;
        case 0x38:
            return imsc;
        case 0x3c:
            return ris;
        case 0x40:
            return ris & imsc;
        case 0x48:
            return dmacr;
        case 0xfe0:
            return 0x11;
        case 0xfe4:
            return 0x10;
        case 0xfe8:
            return 0x34;
        case 0xfec:
            return 0x00;
        case 0xff0:
            return 0x0d;
        case 0xff4:
            return 0xf0;
        case 0xff8:
            return 0x05;
        case 0xffc:
            return 0xb1;
    }
    return 0;
}

void Uart::scrivi(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x00:
        {
            int dim = (lcrH & 0x10) ? 32 : 1;
            if ((int)fifoTx.size() < dim)
            {
                fifoTx.push_back((uint8_t)v);
                if ((int)fifoTx.size() > dim - livelloFifo(ifls & 7))
                {
                    ris &= ~0x20u;
                }
            }
            if (!trasmette)
            {
                aggiorna(chip->ora());
            }
            aggiornaIrq();
            break;
        }
        case 0x04:
            break;
        case 0x24:
            ibrd = v & 0xffff;
            break;
        case 0x28:
            fbrd = v & 0x3f;
            break;
        case 0x2c:
            lcrH = v & 0xff;
            break;
        case 0x30:
            cr = v & 0xffff;
            break;
        case 0x34:
            ifls = v & 0x3f;
            aggiornaIrq();
            break;
        case 0x38:
            imsc = v & 0x7ff;
            aggiornaIrq();
            break;
        case 0x44:
            ris &= ~v;
            aggiornaIrq();
            break;
        case 0x48:
            dmacr = v & 7;
            break;
    }
}

void Uart::ricevi(uint8_t b)
{
    ingresso.push_back(b);
    if (prossimoRx < chip->ora())
    {
        prossimoRx = chip->ora();
    }
}

int64_t Uart::prossimo() const
{
    int64_t t = INT64_MAX;
    if (trasmette)
    {
        t = fineTx;
    }
    if (!ingresso.empty() && prossimoRx < t)
    {
        t = prossimoRx;
    }
    if (timeoutRx < t)
    {
        t = timeoutRx;
    }
    return t;
}

void Uart::aggiorna(int64_t ns)
{
    bool abilitata = (cr & 1) != 0;
    double bit = nsPerBit();
    int bitDati = 5 + ((lcrH >> 5) & 3);
    int bitFrame = 1 + bitDati + ((lcrH & 0x02) ? 1 : 0) + ((lcrH & 0x08) ? 2 : 1);
    for (int giri = 0; giri < 64; giri++)
    {
        if (trasmette && ns >= fineTx)
        {
            trasmette = false;
            uscita.push_back(byteTx);
            aggiornaIrq();
        }
        if (!trasmette && !fifoTx.empty() && abilitata && (cr & 0x100))
        {
            byteTx = fifoTx.front();
            fifoTx.pop_front();
            trasmette = true;
            inizioTx = ns;
            fineTx = ns + (int64_t)(bit * bitFrame);
            chip->uartByte(numero, true, inizioTx, byteTx, bit, bitDati, (lcrH & 0x08) ? 2 : 1);
            aggiornaIrq();
            continue;
        }
        break;
    }
    while (!ingresso.empty() && ns >= prossimoRx)
    {
        uint8_t b = ingresso.front();
        ingresso.pop_front();
        chip->uartByte(numero, false, prossimoRx, b, bit, bitDati, (lcrH & 0x08) ? 2 : 1);
        if (abilitata && (cr & 0x200))
        {
            int dim = (lcrH & 0x10) ? 32 : 1;
            if ((int)fifoRx.size() < dim)
            {
                fifoRx.push_back(b);
            }
            else
            {
                ris |= 0x400;
            }
            timeoutRx = prossimoRx + (int64_t)(bit * 32);
        }
        prossimoRx += (int64_t)(bit * bitFrame);
        aggiornaIrq();
    }
    if (ns >= timeoutRx)
    {
        timeoutRx = INT64_MAX;
        if (!fifoRx.empty())
        {
            ris |= 0x40;
            aggiornaIrq();
        }
    }
}

void FlashSpi::selezione(bool a)
{
    if (a && !attiva)
    {
        fase = 0;
    }
    if (!a && attiva)
    {
        if (comando == 0x02 || comando == 0x20 || comando == 0xd8 || comando == 0x52 || comando == 0xc7 || comando == 0x60)
        {
            abilitaScrittura = false;
        }
        comando = 0;
    }
    attiva = a;
}

uint8_t FlashSpi::trasferisci(uint8_t b)
{
    if (!attiva || !dati)
    {
        return 0xff;
    }
    uint8_t risp = 0xff;
    if (fase == 0)
    {
        comando = b;
        indirizzo = 0;
        fase = 1;
        if (comando == 0x06)
        {
            abilitaScrittura = true;
        }
        else if (comando == 0x04)
        {
            abilitaScrittura = false;
        }
        else if ((comando == 0xc7 || comando == 0x60) && abilitaScrittura)
        {
            std::fill(dati->begin(), dati->end(), 0xff);
            modificata = true;
        }
        return 0xff;
    }
    switch (comando)
    {
        case 0x05:
            risp = abilitaScrittura ? 0x02 : 0x00;
            break;
        case 0x35:
            risp = 0x02;
            break;
        case 0x9f:
        {
            static const uint8_t id[3] = {0xef, 0x40, 0x15};
            risp = (fase - 1 < 3) ? id[fase - 1] : 0;
            break;
        }
        case 0x4b:
            if (fase >= 5)
            {
                risp = (uint8_t)(0xe6 + fase);
            }
            break;
        case 0x03:
        case 0x0b:
        case 0xeb:
        case 0xbb:
        {
            int nInd = 3;
            int fineInd = 1 + nInd;
            int dummy = (comando == 0x0b) ? 1 : 0;
            if (fase < fineInd)
            {
                indirizzo = (indirizzo << 8) | b;
            }
            else if (fase >= fineInd + dummy)
            {
                uint32_t ind = indirizzo % (uint32_t)dati->size();
                risp = (*dati)[ind];
                indirizzo++;
            }
            break;
        }
        case 0x02:
        {
            if (fase < 4)
            {
                indirizzo = (indirizzo << 8) | b;
            }
            else if (abilitaScrittura)
            {
                uint32_t pagina = indirizzo & ~0xffu;
                uint32_t ind = pagina | ((indirizzo + (uint32_t)(fase - 4)) & 0xff);
                if (ind < dati->size())
                {
                    (*dati)[ind] &= b;
                    modificata = true;
                }
            }
            break;
        }
        case 0x20:
        case 0x52:
        case 0xd8:
        {
            if (fase < 4)
            {
                indirizzo = (indirizzo << 8) | b;
                if (fase == 3 && abilitaScrittura)
                {
                    uint32_t dim = comando == 0x20 ? 4096 : (comando == 0x52 ? 32768 : 65536);
                    uint32_t inizio = indirizzo & ~(dim - 1);
                    for (uint32_t k = 0; k < dim && inizio + k < dati->size(); k++)
                    {
                        (*dati)[inizio + k] = 0xff;
                    }
                    modificata = true;
                }
            }
            break;
        }
        default:
            break;
    }
    fase++;
    return risp;
}

Rp2040::Rp2040(int n, int mod, bool rv) : nGpio(n)
{
    modello = mod;
    riscvCore = rv && mod == 2350;
    dimSram = mod == 2350 ? 520 * 1024 : 264 * 1024;
    dimRom = mod == 2350 ? 32768 : 16384;
    bootrom.assign(dimRom, 0);
    bootram.assign(1024, 0);
    sram.assign(dimSram, 0);
    cacheXip.assign(16384, 0);
    dpram.assign(4096, 0);
    flash.assign(mod == 2350 ? 4 * 1024 * 1024 : 2 * 1024 * 1024, 0xff);
    memFlash.dati = &flash;
    if (riscvCore)
    {
        core[0] = new Hazard3(this, 0);
        core[1] = new Hazard3(this, 1);
    }
    else if (mod == 2350)
    {
        core[0] = new CortexM33(this, 0);
        core[1] = new CortexM33(this, 1);
    }
    else
    {
        core[0] = new CortexM0(this, 0);
        core[1] = new CortexM0(this, 1);
    }
    if (mod == 2350)
    {
        costruisciRom2350();
    }
    uart[0] = new Uart(this, 0);
    uart[1] = new Uart(this, 1);
    usb = new UsbCdc(this, &dpram);
    i2c[0] = new I2c(this, 0);
    i2c[1] = new I2c(this, 1);
    spi[0] = new Spi(this, 0);
    spi[1] = new Spi(this, 1);
    pwm = new Pwm(this);
    adc = new Adc(this);
    dma = new Dma(this);
    pio[0] = new Pio(this, 0);
    pio[1] = new Pio(this, 1);
    pio[2] = new Pio(this, 2);
    bitBang[0] = new I2cBitBang(this, 0);
    bitBang[1] = new I2cBitBang(this, 1);
    for (int p = 0; p < 48; p++)
    {
        pinBb[p] = 2;
        pinOe[p] = 0;
        pinLiv[p] = 0;
        pinPull[p] = 0;
        pinPerif[p] = 0;
        pinEst[p] = 2;
    }
    reset();
}

Rp2040::~Rp2040()
{
    delete core[0];
    delete core[1];
    delete uart[0];
    delete uart[1];
    delete usb;
    delete i2c[0];
    delete i2c[1];
    delete spi[0];
    delete spi[1];
    delete pwm;
    delete adc;
    delete dma;
    delete pio[0];
    delete pio[1];
    delete pio[2];
    delete bitBang[0];
    delete bitBang[1];
}

void Rp2040::caricaBootrom(const uint8_t *d, size_t n)
{
    std::memcpy(bootrom.data(), d, n < bootrom.size() ? n : bootrom.size());
}

uint32_t Rp2040::wdContatore() const
{
    int64_t us = (tCorrente - wdRif) / 1000;
    int64_t c = (int64_t)wdLoad - (modello == 2350 ? us : 2 * us);
    if (!(wdCtrl & 0x40000000u))
    {
        c = wdLoad;
    }
    return c < 0 ? 0 : (uint32_t)c;
}

void Rp2040::riavvia(int causa)
{
    uint32_t scratch[8];
    for (int i = 0; i < 8; i++)
    {
        scratch[i] = wdScratch[i];
    }
    std::vector<uint8_t> copia = sram;
    int64_t t = tNs;
    reset();
    sram = copia;
    for (int i = 0; i < 8; i++)
    {
        wdScratch[i] = scratch[i];
    }
    wdReason = causa == 2 ? 2u : (causa == 1 ? 1u : 0u);
    tNs = t;
    tCorrente = t;
    tempoUsBase = 0;
    tempoAzzerato = t;
    if (modello != 2350)
    {
        core[0]->reset(0);
        core[1]->reset(0);
    }
    else
    {
        avvioHle();
    }
    riavvii++;
}

void Rp2040::reset()
{
    std::fill(sram.begin(), sram.end(), 0);
    tNs = 0;
    restoNs = 0;
    tempoAzzerato = 0;
    riavvioRichiesto = 0;
    wdCtrl = 0x07000000u;
    wdLoad = 0;
    wdRif = 0;
    wdReason = 0;
    rtcCtrl = 0;
    rtcSetup0 = 0;
    rtcSetup1 = 0;
    rtcSecondi = 0;
    rtcRif = 0;
    frequenzaSys = 6.5e6;
    frequenzaRef = 6.5e6;
    frequenzaPeri = 0;
    regResets = 0x01ffffff;
    psmFrceOn = 0;
    psmFrceOff = 0;
    for (int i = 0; i < 10; i++)
    {
        clkCtrl[i] = 0;
        clkDiv[i] = modello == 2350 ? 0x10000 : 0x100;
    }
    for (int i = 0; i < 2; i++)
    {
        pllCs[i] = 1;
        pllPwr[i] = 0x2d;
        pllFb[i] = 0;
        pllPrim[i] = 0x77000;
        fifo[i].clear();
        fifoWof[i] = false;
        fifoRoe[i] = false;
        divDividendo[i] = 0;
        divDivisore[i] = 0;
        divQuoziente[i] = 0;
        divResto[i] = 0;
        divCsr[i] = 1;
    }
    for (int i = 0; i < 8; i++)
    {
        wdScratch[i] = 0;
    }
    for (int i = 0; i < 48; i++)
    {
        ioCtrl[i] = 0x1f;
        padCtrl[i] = 0x56;
    }
    for (int i = 0; i < 6; i++)
    {
        ioIntr[i] = 0;
        ioInte[0][i] = ioInte[1][i] = 0;
        ioIntf[0][i] = ioIntf[1][i] = 0;
        qspiCtrl[i] = 0;
    }
    for (int i = 0; i < 4; i++)
    {
        allarme[i] = 0;
    }
    armati = 0;
    timerIntr = timerInte = timerIntf = 0;
    tempoUsBase = 0;
    spinlock = 0;
    gpioOut = 0;
    gpioOe = 0;
    irqLinee = 0;
    ssiEn = 0;
    ssiSer = 0;
    ssiRx.clear();
    flashSelezionata = false;
    memFlash.selezione(false);
    registri.clear();
    uart[0]->reset();
    uart[1]->reset();
    usb->reset();
    i2c[0]->reset();
    i2c[1]->reset();
    spi[0]->reset();
    spi[1]->reset();
    pwm->reset();
    adc->reset();
    dma->reset();
    pio[0]->reset();
    pio[1]->reset();
    pio[2]->reset();
    bitBang[0]->reset();
    bitBang[1]->reset();
    for (int p = 0; p < 48; p++)
    {
        pinBb[p] = 2;
    }
    tCorrente = 0;
    std::fill(dpram.begin(), dpram.end(), 0);
    core[0]->fermo = false;
    core[1]->fermo = false;
    core[0]->reset(0);
    core[1]->reset(0);
    if (modello == 2350)
    {
        regResets = 0x1fffffff;
        std::fill(bootram.begin(), bootram.end(), 0);
        mtimeCtrl = 0xd;
        mtimeBase = 0;
        mtimeRif = 0;
        mtimecmp[0] = mtimecmp[1] = ~0ull;
        softIrq = 0;
        campanelli[0] = campanelli[1] = 0;
        bootlock = 0;
        qmiCsr = 0;
        qmiRx.clear();
        qmiAutoCs = false;
        errore.clear();
        for (int p = 0; p < 48; p++)
        {
            padCtrl[p] = 0x116;
        }
        avvioHle();
    }
    for (int p = 0; p < 48; p++)
    {
        pinOe[p] = 0xff;
    }
    aggiornaPin(0);
    livelloPrec = livelliPin();
}

bool Rp2040::caricaElf(const std::string &percorso, std::string &err)
{
    std::ifstream f(percorso, std::ios::binary);
    if (!f)
    {
        err = "file non trovato";
        return false;
    }
    std::vector<uint8_t> d((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    if (d.size() < 52 || d[0] != 0x7f || d[1] != 'E' || d[2] != 'L' || d[3] != 'F' || d[4] != 1)
    {
        err = "non e' un ELF a 32 bit";
        return false;
    }
    uint32_t phoff = l32(&d[28]);
    uint16_t phentsize = (uint16_t)(d[42] | (d[43] << 8));
    uint16_t phnum = (uint16_t)(d[44] | (d[45] << 8));
    std::fill(flash.begin(), flash.end(), 0xff);
    bool caricato = false;
    for (int i = 0; i < phnum; i++)
    {
        size_t o = phoff + (size_t)i * phentsize;
        if (o + 32 > d.size())
        {
            break;
        }
        uint32_t tipo = l32(&d[o]);
        uint32_t offset = l32(&d[o + 4]);
        uint32_t paddr = l32(&d[o + 12]);
        uint32_t filesz = l32(&d[o + 16]);
        if (tipo != 1 || filesz == 0)
        {
            continue;
        }
        if (offset + filesz > d.size())
        {
            continue;
        }
        if (paddr >= FLASH_BASE && paddr + filesz <= FLASH_BASE + flash.size())
        {
            std::memcpy(&flash[paddr - FLASH_BASE], &d[offset], filesz);
            caricato = true;
        }
        else if (paddr >= SRAM_BASE && paddr + filesz <= SRAM_BASE + dimSram)
        {
            std::memcpy(&sram[paddr - SRAM_BASE], &d[offset], filesz);
        }
    }
    if (!caricato)
    {
        err = "nessun segmento in flash";
        return false;
    }
    return true;
}

bool Rp2040::caricaUf2(const std::string &percorso, std::string &err)
{
    std::ifstream f(percorso, std::ios::binary);
    if (!f)
    {
        err = "file non trovato";
        return false;
    }
    std::vector<uint8_t> d((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    std::fill(flash.begin(), flash.end(), 0xff);
    bool caricato = false;
    for (size_t o = 0; o + 512 <= d.size(); o += 512)
    {
        if (l32(&d[o]) != 0x0a324655 || l32(&d[o + 4]) != 0x9e5d5157)
        {
            continue;
        }
        uint32_t ind = l32(&d[o + 12]);
        uint32_t n = l32(&d[o + 16]);
        if (n > 476)
        {
            continue;
        }
        if (ind >= FLASH_BASE && ind + n <= FLASH_BASE + flash.size())
        {
            std::memcpy(&flash[ind - FLASH_BASE], &d[o + 32], n);
            caricato = true;
        }
    }
    if (!caricato)
    {
        err = "UF2 senza blocchi per la flash";
        return false;
    }
    return true;
}

int Rp2040::attesaAccesso(uint32_t a)
{
    uint32_t r = a >> 28;
    if (r == 0xd)
    {
        return 0;
    }
    if (r == 0x4)
    {
        return 3;
    }
    return 1;
}

void Rp2040::segnalaEvento(int c)
{
    core[c ^ 1]->evento();
    core[c]->evento();
}

void Rp2040::impostaIrq(int n, bool livello)
{
    if (n == IRQ_SIO_PROC0 || n == IRQ_SIO_PROC1 || n == IRQ_IO_BANK0 || n == IRQ_SIO_BELL || n == IRQ_SIO_MTIME)
    {
        return;
    }
    n = irqModello(n);
    if (n < 0)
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
    if (prima == irqLinee)
    {
        return;
    }
    core[0]->impostaIrq(n, livello);
    core[1]->impostaIrq(n, livello);
}

uint32_t Rp2040::leggi32(int c, uint32_t a)
{
    if (modello == 2350)
    {
        return leggi32_2350(c, a);
    }
    if (a < dimRom)
    {
        return l32(&bootrom[a & ~3u]);
    }
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        return l32(&sram[(a - 0x20000000) & ~3u]);
    }
    if (a >= 0x21000000 && a < 0x21000000 + dimSram)
    {
        return l32(&sram[(a - 0x21000000) & ~3u]);
    }
    if (a >= 0x10000000 && a < 0x14000000)
    {
        uint32_t o = (a & 0x00ffffff) & ~3u;
        if (o + 3 < flash.size())
        {
            return l32(&flash[o]);
        }
        return 0xffffffff;
    }
    if (a >= 0x15000000 && a < 0x15004000)
    {
        return l32(&cacheXip[(a - 0x15000000) & ~3u]);
    }
    if (a >= 0x50100000 && a < 0x50101000)
    {
        return l32(&dpram[(a - 0x50100000) & ~3u]);
    }
    if (a >= 0xd0000000 && a < 0xe0000000)
    {
        return leggiSio(c, a & 0xfff);
    }
    if (a >= 0xe0000000 && a < 0xe0100000)
    {
        return core[c]->leggiPpb(a & 0xffff);
    }
    return leggiPeriferica(c, a & ~3u);
}

uint16_t Rp2040::leggi16(int c, uint32_t a)
{
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        const uint8_t *p = &sram[(a - 0x20000000) & ~1u];
        return (uint16_t)(p[0] | (p[1] << 8));
    }
    if (a >= 0x10000000 && a < (modello == 2350 ? 0x11000000u : 0x13ffc000u))
    {
        uint32_t o = (a & 0x00ffffff) & ~1u;
        if (o + 1 < flash.size())
        {
            return (uint16_t)(flash[o] | (flash[o + 1] << 8));
        }
        return 0xffff;
    }
    if (a < dimRom)
    {
        const uint8_t *p = &bootrom[a & ~1u];
        return (uint16_t)(p[0] | (p[1] << 8));
    }
    uint32_t v = leggi32(c, a & ~3u);
    return (uint16_t)((a & 2) ? (v >> 16) : v);
}

uint8_t Rp2040::leggi8(int c, uint32_t a)
{
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        return sram[a - 0x20000000];
    }
    if (a >= 0x10000000 && a < (modello == 2350 ? 0x11000000u : 0x13ffc000u))
    {
        uint32_t o = a & 0x00ffffff;
        return o < flash.size() ? flash[o] : 0xff;
    }
    if (a < dimRom)
    {
        return bootrom[a];
    }
    uint32_t v = leggi32(c, a & ~3u);
    return (uint8_t)(v >> (8 * (a & 3)));
}

void Rp2040::scrivi32(int c, uint32_t a, uint32_t v)
{
    if (modello == 2350)
    {
        scrivi32_2350(c, a, v);
        return;
    }
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        s32(&sram[(a - 0x20000000) & ~3u], v);
        return;
    }
    if (a >= 0x21000000 && a < 0x21000000 + dimSram)
    {
        s32(&sram[(a - 0x21000000) & ~3u], v);
        return;
    }
    if (a >= 0x15000000 && a < 0x15004000)
    {
        s32(&cacheXip[(a - 0x15000000) & ~3u], v);
        return;
    }
    if (a >= 0x50100000 && a < 0x50101000)
    {
        s32(&dpram[(a - 0x50100000) & ~3u], v);
        usb->dpramScritta((a - 0x50100000) & ~3u);
        return;
    }
    if (a >= 0xd0000000 && a < 0xe0000000)
    {
        scriviSio(c, a & 0xfff, v);
        return;
    }
    if (a >= 0xe0000000 && a < 0xe0100000)
    {
        core[c]->scriviPpb(a & 0xffff, v);
        return;
    }
    if (a >= 0x10000000 && a < 0x15000000)
    {
        return;
    }
    if (a < dimRom)
    {
        return;
    }
    uint32_t base = a & ~0x3003u;
    int tipo = (int)((a >> 12) & 3);
    bool atomico = (a >= 0x40000000 && a < 0x40070000) || (a >= 0x50000000 && a < 0x50400000) || (a >= 0x14000000 && a < 0x14004000) ||
                   (a >= 0x18000000 && a < 0x18004000);
    if (base >= 0x50110000 && base < 0x50110100)
    {
        uint32_t off = base & 0xff;
        uint32_t vecchio = usb->leggi(off);
        uint32_t nuovo = tipo == 0 ? v : (tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v));
        usb->scrivi(off, nuovo, v);
        return;
    }
    if ((base >= 0x50000000 && base < 0x50001000) || (base >= 0x50200000 && base < 0x50200200) || (base >= 0x50300000 && base < 0x50300200))
    {
        uint32_t vecchio = tipo == 0 ? 0 : leggiPeriferica(c, base);
        uint32_t nuovo = tipo == 0 ? v : (tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v));
        if (base < 0x50100000)
        {
            dma->scrivi(base & 0xfff, nuovo, v);
        }
        else
        {
            pio[(base >> 20) & 1 ? 1 : 0]->scrivi(base & 0xfff, nuovo, tipo == 0 ? v : (tipo == 3 ? v : 0));
            pinCambiato();
        }
        return;
    }
    if (!atomico || tipo == 0)
    {
        scriviPeriferica(c, atomico ? base : (a & ~3u), v);
        return;
    }
    uint32_t vecchio = leggiPeriferica(c, base);
    uint32_t nuovo = vecchio;
    if (tipo == 1)
    {
        nuovo = vecchio ^ v;
    }
    else if (tipo == 2)
    {
        nuovo = vecchio | v;
    }
    else
    {
        nuovo = vecchio & ~v;
    }
    scriviPeriferica(c, base, nuovo);
}

void Rp2040::scrivi16(int c, uint32_t a, uint16_t v)
{
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        toccaRiserva(c, a);
        uint8_t *p = &sram[(a - 0x20000000) & ~1u];
        p[0] = (uint8_t)v;
        p[1] = (uint8_t)(v >> 8);
        return;
    }
    if (a >= 0x15000000 && a < 0x15004000)
    {
        uint8_t *p = &cacheXip[(a - 0x15000000) & ~1u];
        p[0] = (uint8_t)v;
        p[1] = (uint8_t)(v >> 8);
        return;
    }
    if (a >= 0x50100000 && a < 0x50101000)
    {
        uint8_t *p = &dpram[(a - 0x50100000) & ~1u];
        p[0] = (uint8_t)v;
        p[1] = (uint8_t)(v >> 8);
        usb->dpramScritta((a - 0x50100000) & ~3u);
        return;
    }
    scrivi32(c, a & ~3u, (uint32_t)v | ((uint32_t)v << 16));
}

void Rp2040::scrivi8(int c, uint32_t a, uint8_t v)
{
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        toccaRiserva(c, a);
        sram[a - 0x20000000] = v;
        return;
    }
    if (a >= 0x15000000 && a < 0x15004000)
    {
        cacheXip[a - 0x15000000] = v;
        return;
    }
    if (a >= 0x50100000 && a < 0x50101000)
    {
        dpram[a - 0x50100000] = v;
        usb->dpramScritta((a - 0x50100000) & ~3u);
        return;
    }
    uint32_t x = v;
    scrivi32(c, a & ~3u, x | (x << 8) | (x << 16) | (x << 24));
}

uint64_t Rp2040::tempoUs() const
{
    return (uint64_t)((tNs - tempoAzzerato) / 1000) + tempoUsBase;
}

void Rp2040::aggiornaTimer()
{
    uint32_t basso = (uint32_t)tempoUs();
    for (int i = 0; i < 4; i++)
    {
        if ((armati >> i) & 1)
        {
            if ((int32_t)(basso - allarme[i]) >= 0)
            {
                armati &= ~(1u << i);
                timerIntr |= 1u << i;
            }
        }
    }
    uint32_t ints = (timerIntr & timerInte) | timerIntf;
    for (int i = 0; i < 4; i++)
    {
        impostaIrq(IRQ_TIMER0 + i, ((ints >> i) & 1) != 0);
    }
}

uint32_t Rp2040::leggiTimer(uint32_t off)
{
    uint64_t t = tempoUs();
    switch (off)
    {
        case 0x08:
            return timerHrLatch;
        case 0x0c:
            timerHrLatch = (uint32_t)(t >> 32);
            return (uint32_t)t;
        case 0x10:
        case 0x14:
        case 0x18:
        case 0x1c:
            return allarme[(off - 0x10) / 4];
        case 0x20:
            return armati;
        case 0x24:
            return (uint32_t)(t >> 32);
        case 0x28:
            return (uint32_t)t;
        case 0x34:
            return timerIntr;
        case 0x38:
            return timerInte;
        case 0x3c:
            return timerIntf;
        case 0x40:
            return (timerIntr & timerInte) | timerIntf;
    }
    return 0;
}

void Rp2040::scriviTimer(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x10:
        case 0x14:
        case 0x18:
        case 0x1c:
        {
            int i = (int)(off - 0x10) / 4;
            allarme[i] = v;
            armati |= 1u << i;
            break;
        }
        case 0x20:
            armati &= ~v;
            break;
        case 0x34:
            timerIntr &= ~v;
            break;
        case 0x38:
            timerInte = v & 0xf;
            break;
        case 0x3c:
            timerIntf = v & 0xf;
            break;
    }
    aggiornaTimer();
}

void Rp2040::aggiornaSio()
{
    for (int c = 0; c < 2; c++)
    {
        bool irq = !fifo[c].empty() || fifoWof[c] || fifoRoe[c];
        core[c]->impostaIrq(irqModello(c == 0 ? IRQ_SIO_PROC0 : IRQ_SIO_PROC1), irq);
    }
}

uint32_t Rp2040::leggiSio(int c, uint32_t off)
{
    if (off >= 0x100 && off < 0x180)
    {
        uint32_t b = 1u << ((off - 0x100) / 4);
        if (spinlock & b)
        {
            return 0;
        }
        spinlock |= b;
        return b;
    }
    switch (off)
    {
        case 0x000:
            return (uint32_t)c;
        case 0x004:
            return (uint32_t)livelloPrec;
        case 0x008:
            return 0x3e;
        case 0x010:
            return (uint32_t)gpioOut;
        case 0x020:
            return (uint32_t)gpioOe;
        case 0x050:
        {
            uint32_t v = 0;
            if (!fifo[c].empty())
            {
                v |= 1;
            }
            if (fifo[c ^ 1].size() < 8)
            {
                v |= 2;
            }
            if (fifoWof[c])
            {
                v |= 4;
            }
            if (fifoRoe[c])
            {
                v |= 8;
            }
            return v;
        }
        case 0x058:
        {
            if (fifo[c].empty())
            {
                fifoRoe[c] = true;
                aggiornaSio();
                return 0;
            }
            uint32_t v = fifo[c].front();
            fifo[c].pop_front();
            aggiornaSio();
            return v;
        }
        case 0x05c:
            return spinlock;
        case 0x060:
        case 0x068:
            return (uint32_t)divDividendo[c];
        case 0x064:
        case 0x06c:
            return (uint32_t)divDivisore[c];
        case 0x070:
            divCsr[c] &= ~2u;
            return divQuoziente[c];
        case 0x074:
            divCsr[c] &= ~2u;
            return divResto[c];
        case 0x078:
            return divCsr[c];
    }
    return 0;
}

void Rp2040::scriviSio(int c, uint32_t off, uint32_t v)
{
    if (off >= 0x100 && off < 0x180)
    {
        spinlock &= ~(1u << ((off - 0x100) / 4));
        return;
    }
    uint64_t mask = (nGpio >= 32) ? 0xffffffffull : ((1ull << nGpio) - 1);
    uint64_t v64 = (uint64_t)v;
    switch (off)
    {
        case 0x010:
            gpioOut = (gpioOut & ~0xffffffffull) | (v64 & mask);
            pinCambiato();
            return;
        case 0x014:
            gpioOut |= v64 & mask;
            pinCambiato();
            return;
        case 0x018:
            gpioOut &= ~v64;
            pinCambiato();
            return;
        case 0x01c:
            gpioOut ^= v64 & mask;
            pinCambiato();
            return;
        case 0x020:
            gpioOe = (gpioOe & ~0xffffffffull) | (v64 & mask);
            pinCambiato();
            return;
        case 0x024:
            gpioOe |= v64 & mask;
            pinCambiato();
            return;
        case 0x028:
            gpioOe &= ~v64;
            pinCambiato();
            return;
        case 0x02c:
            gpioOe ^= v64 & mask;
            pinCambiato();
            return;
        case 0x050:
            if (v & 4)
            {
                fifoWof[c] = false;
            }
            if (v & 8)
            {
                fifoRoe[c] = false;
            }
            aggiornaSio();
            return;
        case 0x054:
            if (fifo[c ^ 1].size() >= 8)
            {
                fifoWof[c] = true;
            }
            else
            {
                fifo[c ^ 1].push_back(v);
            }
            aggiornaSio();
            return;
        case 0x060:
        case 0x068:
        case 0x064:
        case 0x06c:
        {
            bool segno = (off == 0x068 || off == 0x06c);
            if (off == 0x060 || off == 0x068)
            {
                divDividendo[c] = (int32_t)v;
            }
            else
            {
                divDivisore[c] = (int32_t)v;
            }
            if (divDivisore[c] == 0)
            {
                divQuoziente[c] = ((int32_t)divDividendo[c] < 0 && segno) ? 1u : 0xffffffffu;
                divResto[c] = (uint32_t)divDividendo[c];
            }
            else if (segno)
            {
                int64_t a = divDividendo[c];
                int64_t b = divDivisore[c];
                divQuoziente[c] = (uint32_t)(int32_t)(a / b);
                divResto[c] = (uint32_t)(int32_t)(a % b);
            }
            else
            {
                uint32_t a = (uint32_t)divDividendo[c];
                uint32_t b = (uint32_t)divDivisore[c];
                divQuoziente[c] = a / b;
                divResto[c] = a % b;
            }
            divCsr[c] = 3;
            return;
        }
        case 0x070:
            divQuoziente[c] = v;
            divCsr[c] = 3;
            return;
        case 0x074:
            divResto[c] = v;
            divCsr[c] = 3;
            return;
    }
}

double Rp2040::frequenzaPll(int n) const
{
    if (pllPwr[n] & 1)
    {
        return 0;
    }
    double rif = 12e6 / (double)((pllCs[n] & 0x3f) ? (pllCs[n] & 0x3f) : 1);
    double vco = rif * (double)(pllFb[n] & 0xfff);
    int pd1 = (int)((pllPrim[n] >> 16) & 7);
    int pd2 = (int)((pllPrim[n] >> 12) & 7);
    if (pd1 == 0 || pd2 == 0)
    {
        return 0;
    }
    return vco / (double)(pd1 * pd2);
}

void Rp2040::ricalcolaClock()
{
    double rosc = modello == 2350 ? 11e6 : 6.5e6;
    double xosc = 12e6;
    double pllSys = frequenzaPll(0);
    double pllUsb = frequenzaPll(1);
    uint32_t refSrc = clkCtrl[4] & 3;
    double ref = refSrc == 0 ? rosc : (refSrc == 2 ? xosc : (refSrc == 3 && modello == 2350 ? 32768.0 : pllUsb));
    double refDiv = modello == 2350 ? (double)((clkDiv[4] >> 16) & 0xff) : (double)((clkDiv[4] >> 8) & 3);
    if (refDiv <= 0)
    {
        refDiv = 1;
    }
    frequenzaRef = ref / refDiv;
    double sys;
    if ((clkCtrl[5] & 1) == 0)
    {
        sys = frequenzaRef;
    }
    else
    {
        switch ((clkCtrl[5] >> 5) & 7)
        {
            case 0:
                sys = pllSys;
                break;
            case 1:
                sys = pllUsb;
                break;
            case 2:
                sys = rosc;
                break;
            case 3:
                sys = xosc;
                break;
            default:
                sys = frequenzaRef;
                break;
        }
    }
    double divSys = (double)clkDiv[5] / (modello == 2350 ? 65536.0 : 256.0);
    if (divSys < 1)
    {
        divSys = 1;
    }
    sys /= divSys;
    if (sys > 1e5)
    {
        frequenzaSys = sys;
    }
    int k = (int)(frequenzaSys / 1e6 + 0.5);
    core[0]->cicliPerTickEsterno = k > 0 ? k : 1;
    core[1]->cicliPerTickEsterno = k > 0 ? k : 1;
    if (clkCtrl[6] & 0x800)
    {
        switch ((clkCtrl[6] >> 5) & 7)
        {
            case 0:
                frequenzaPeri = frequenzaSys;
                break;
            case 1:
                frequenzaPeri = pllSys;
                break;
            case 2:
                frequenzaPeri = pllUsb;
                break;
            case 3:
                frequenzaPeri = rosc;
                break;
            case 4:
                frequenzaPeri = xosc;
                break;
            default:
                frequenzaPeri = 0;
                break;
        }
    }
    else
    {
        frequenzaPeri = 0;
    }
}

uint32_t Rp2040::leggiClocks(uint32_t off)
{
    if (off < 0x78)
    {
        int gen = (int)(off / 12);
        int r = (int)(off % 12);
        if (r == 0)
        {
            return clkCtrl[gen];
        }
        if (r == 4)
        {
            return clkDiv[gen];
        }
        if (gen == 4)
        {
            return 1u << (clkCtrl[4] & 3);
        }
        if (gen == 5)
        {
            return 1u << (clkCtrl[5] & 1);
        }
        return 1;
    }
    switch (off)
    {
        case 0x94:
            return fc0Src;
        case 0x98:
            return 0x10;
        case 0x9c:
        {
            double f = 0;
            switch (fc0Src)
            {
                case 1:
                    f = frequenzaPll(0);
                    break;
                case 2:
                    f = frequenzaPll(1);
                    break;
                case 3:
                    f = 6.5e6;
                    break;
                case 5:
                    f = 12e6;
                    break;
                case 8:
                    f = frequenzaRef;
                    break;
                case 9:
                    f = frequenzaSys;
                    break;
                case 10:
                    f = frequenzaPeri;
                    break;
                default:
                    f = 0;
                    break;
            }
            return ((uint32_t)(f / 1000.0)) << 5;
        }
    }
    return 0;
}

void Rp2040::scriviClocks(uint32_t off, uint32_t v)
{
    if (off < 0x78)
    {
        int gen = (int)(off / 12);
        int r = (int)(off % 12);
        if (r == 0)
        {
            clkCtrl[gen] = v;
        }
        else if (r == 4)
        {
            clkDiv[gen] = v;
        }
        ricalcolaClock();
        return;
    }
    if (off == 0x94)
    {
        fc0Src = v & 0xff;
    }
}

int Rp2040::funzionePin(int p) const
{
    if (p < 0 || p >= nGpio)
    {
        return 31;
    }
    return (int)(ioCtrl[p] & 0x1f);
}

void Rp2040::calcolaPin(int p, int &oe, int &liv, int &pull, int &perif) const
{
    int f = funzionePin(p);
    oe = 0;
    liv = 0;
    perif = 0;
    switch (f)
    {
        case 1:
        {
            Spi *sp = spi[(p >> 3) & 1];
            int ruolo = p & 3;
            if (sp->attivo())
            {
                perif = 1;
                if (ruolo == 2)
                {
                    oe = 1;
                    liv = sp->cpol();
                }
                else if (ruolo == 3)
                {
                    oe = 1;
                    liv = 0;
                }
                else if (ruolo == 1)
                {
                    oe = 1;
                    liv = 1;
                }
            }
            break;
        }
        case 2:
        {
            Uart *u = uart[((p >> 2) ^ (p >> 3)) & 1];
            int ruolo = p & 3;
            uint32_t cr = u->leggi(0x30);
            if (ruolo == 0)
            {
                oe = 1;
                liv = 1;
                perif = (cr & 1) && (cr & 0x100) ? 1 : 0;
            }
            else if (ruolo == 1)
            {
                perif = (cr & 1) && (cr & 0x200) ? 1 : 0;
            }
            else if (ruolo == 3)
            {
                oe = 1;
                liv = 1;
            }
            break;
        }
        case 3:
            if (i2c[(p >> 1) & 1]->attivo())
            {
                perif = 1;
            }
            break;
        case 4:
            oe = 1;
            liv = pwm->livello(p < 32 ? ((p >> 1) & 7) : (8 + ((p >> 1) & 3)), p & 1);
            break;
        case 11:
            if (modello == 2350 && (p & 2))
            {
                Uart *u = uart[((p >> 2) ^ (p >> 3)) & 1];
                uint32_t cr = u->leggi(0x30);
                if ((p & 3) == 2)
                {
                    oe = 1;
                    liv = 1;
                    perif = (cr & 1) && (cr & 0x100) ? 1 : 0;
                }
                else
                {
                    perif = (cr & 1) && (cr & 0x200) ? 1 : 0;
                }
            }
            break;
        case 5:
            oe = (gpioOe >> p) & 1;
            liv = (gpioOut >> p) & 1;
            break;
        case 6:
        case 7:
        case 8:
            if (f == 8 && modello != 2350)
            {
                break;
            }
        {
            int ip = p - (int)pio[f - 6]->baseGpio;
            if (ip >= 0 && ip < 32)
            {
                oe = (pio[f - 6]->direzioni >> ip) & 1;
                liv = (pio[f - 6]->uscite >> ip) & 1;
            }
            break;
        }
        default:
            break;
    }
    uint32_t ov = (ioCtrl[p] >> 8) & 3;
    uint32_t oo = (ioCtrl[p] >> 12) & 3;
    if (ov == 1)
    {
        liv ^= 1;
    }
    else if (ov == 2)
    {
        liv = 0;
    }
    else if (ov == 3)
    {
        liv = 1;
    }
    if (oo == 1)
    {
        oe ^= 1;
    }
    else if (oo == 2)
    {
        oe = 0;
    }
    else if (oo == 3)
    {
        oe = 1;
    }
    if ((padCtrl[p] & 0x80) || (modello == 2350 && (padCtrl[p] & 0x100)))
    {
        oe = 0;
    }
    pull = (padCtrl[p] & 0x08) ? 1 : ((padCtrl[p] & 0x04) ? 2 : 0);
}

void Rp2040::pioCambiato(int n, uint32_t maschera, int64_t t)
{
    uint64_t m = 0;
    int b = (int)pio[n]->baseGpio;
    for (int p = b; p < nGpio && p < b + 32; p++)
    {
        if (((maschera >> (p - b)) & 1) && funzionePin(p) == 6 + n)
        {
            m |= 1ull << p;
        }
    }
    if (m)
    {
        aggiornaPin(t, m);
    }
}

bool Rp2040::dreqAttivo(int n, bool consuma)
{
    if (modello == 2350 && n >= 16)
    {
        if (n < 24)
        {
            int sm = n & 3;
            return (n & 4) ? pio[2]->dreqRx(sm) : pio[2]->dreqTx(sm);
        }
        if (n < 32)
        {
            n -= 8;
        }
        else if (n < 44)
        {
            if (n - 32 >= 8)
            {
                return false;
            }
            return consuma ? pwm->dreq(n - 32) : pwm->dreqPronto(n - 32);
        }
        else if (n <= 48)
        {
            n -= 12;
        }
        else
        {
            return false;
        }
    }
    if (n < 16)
    {
        Pio *pp = pio[n >> 3];
        int sm = n & 3;
        return (n & 4) ? pp->dreqRx(sm) : pp->dreqTx(sm);
    }
    switch (n)
    {
        case 16:
            return spi[0]->dreqTx();
        case 17:
            return spi[0]->dreqRx();
        case 18:
            return spi[1]->dreqTx();
        case 19:
            return spi[1]->dreqRx();
        case 20:
            return uart[0]->dreqTx();
        case 21:
            return uart[0]->dreqRx();
        case 22:
            return uart[1]->dreqTx();
        case 23:
            return uart[1]->dreqRx();
        case 32:
            return i2c[0]->dreqTx();
        case 33:
            return i2c[0]->dreqRx();
        case 34:
            return i2c[1]->dreqTx();
        case 35:
            return i2c[1]->dreqRx();
        case 36:
            return adc->dreq();
    }
    if (n >= 24 && n < 32)
    {
        return consuma ? pwm->dreq(n - 24) : pwm->dreqPronto(n - 24);
    }
    return false;
}

void Rp2040::aggiornaPin(int64_t t, uint64_t maschera)
{
    for (int p = 0; p < nGpio; p++)
    {
        if (!((maschera >> p) & 1))
        {
            continue;
        }
        int oe;
        int liv;
        int pull;
        int perif;
        calcolaPin(p, oe, liv, pull, perif);
        if (oe != pinOe[p] || liv != pinLiv[p] || pull != pinPull[p] || perif != pinPerif[p])
        {
            pinOe[p] = (uint8_t)oe;
            pinLiv[p] = (uint8_t)liv;
            pinPull[p] = (uint8_t)pull;
            pinPerif[p] = (uint8_t)perif;
            est()->pin(p, t, oe, liv, pull, perif);
        }
    }
    aggiornaIoIrq();
}

void Rp2040::pinCambiato()
{
    aggiornaPin(ora());
}

void Rp2040::impostaEsterno(int p, int livello)
{
    if (p < 0 || p >= nGpio)
    {
        return;
    }
    if (pinEst[p] == livello)
    {
        return;
    }
    pinEst[p] = (uint8_t)livello;
    aggiornaIoIrq();
}

int Rp2040::livelloIngresso(int p) const
{
    int v;
    if (pinOe[p] == 1)
    {
        v = pinLiv[p];
    }
    else if (pinBb[p] == 0)
    {
        v = 0;
    }
    else if (pinEst[p] <= 1)
    {
        v = pinEst[p];
    }
    else if (pinPull[p] == 1)
    {
        v = 1;
    }
    else
    {
        v = 0;
    }
    if (!(padCtrl[p] & 0x40) || (modello == 2350 && (padCtrl[p] & 0x100)))
    {
        v = 0;
    }
    uint32_t io = (ioCtrl[p] >> 16) & 3;
    if (io == 1)
    {
        v ^= 1;
    }
    else if (io == 2)
    {
        v = 0;
    }
    else if (io == 3)
    {
        v = 1;
    }
    return v;
}

uint64_t Rp2040::livelliPin() const
{
    uint64_t v = 0;
    for (int p = 0; p < nGpio; p++)
    {
        if (livelloIngresso(p))
        {
            v |= 1ull << p;
        }
    }
    return v;
}

void Rp2040::onda(int p, int64_t t, int livello)
{
    est()->onda(p, t, livello);
}

void Rp2040::nota(int p, int64_t t0, int64_t t1, const char *testo)
{
    est()->nota(p, t0, t1, testo);
}

bool Rp2040::pwmUsato(int s) const
{
    for (int p = 0; p + 1 < nGpio; p += 2)
    {
        int sp = p < 32 ? ((p >> 1) & 7) : (8 + ((p >> 1) & 3));
        if (sp == s && (funzionePin(p) == 4 || funzionePin(p + 1) == 4))
        {
            return true;
        }
    }
    return false;
}

bool Rp2040::dmaUsaPwm(int s) const
{
    return dma->usaPwm(s);
}

void Rp2040::uartByte(int n, bool tx, int64_t t, uint8_t v, double nsBit, int bit, int stop)
{
    int pin = -1;
    for (int p = 0; p < nGpio; p++)
    {
        if (funzionePin(p) == 2 && (((p >> 2) ^ (p >> 3)) & 1) == n && (p & 3) == (tx ? 0 : 1))
        {
            pin = p;
            break;
        }
    }
    if (pin < 0 || !pinPerif[pin])
    {
        return;
    }
    int64_t t0 = t;
    double tt = (double)t;
    onda(pin, (int64_t)tt, 0);
    tt += nsBit;
    for (int k = 0; k < bit; k++)
    {
        onda(pin, (int64_t)tt, (v >> k) & 1);
        tt += nsBit;
    }
    onda(pin, (int64_t)tt, 1);
    tt += nsBit * stop;
    char s[24];
    if (v >= 32 && v < 127)
    {
        std::snprintf(s, sizeof(s), "0x%02X '%c'", v, v);
    }
    else
    {
        std::snprintf(s, sizeof(s), "0x%02X", v);
    }
    nota(pin, t0, (int64_t)tt, s);
}

void Rp2040::aggiornaIoIrq()
{
    uint64_t liv = livelliPin();
    uint64_t cambiati = liv ^ livelloPrec;
    if (cambiati)
    {
        versioneIngressi++;
    }
    for (int p = 0; p < nGpio; p++)
    {
        int reg = p / 8;
        int sh = (p % 8) * 4;
        uint32_t b = (uint32_t)((liv >> p) & 1);
        uint32_t livelli = b ? 0x2u : 0x1u;
        uint32_t fronti = 0;
        if ((cambiati >> p) & 1)
        {
            fronti = b ? 0x8u : 0x4u;
        }
        ioIntr[reg] = (ioIntr[reg] & ~(0x3u << sh)) | (livelli << sh);
        ioIntr[reg] |= fronti << sh;
    }
    livelloPrec = liv;
    if (cambiati && !inBitBang)
    {
        inBitBang = true;
        bitBang[0]->controlla(ora());
        bitBang[1]->controlla(ora());
        inBitBang = false;
        uint64_t dopo = livelliPin();
        if (dopo != livelloPrec)
        {
            aggiornaIoIrq();
            return;
        }
    }
    for (int c = 0; c < 2; c++)
    {
        bool irq = false;
        for (int r = 0; r < 6; r++)
        {
            if (((ioIntr[r] & ioInte[c][r]) | ioIntf[c][r]) != 0)
            {
                irq = true;
            }
        }
        core[c]->impostaIrq(irqModello(IRQ_IO_BANK0), irq);
    }
}

uint32_t Rp2040::leggiIo(uint32_t off)
{
    if (off < 0xf0)
    {
        int p = (int)(off / 8);
        if (p >= nGpio)
        {
            return 0;
        }
        if (off & 4)
        {
            return ioCtrl[p];
        }
        uint64_t liv = livelliPin();
        return ((liv >> p) & 1) ? (1u << 17) | (1u << 19) : 0;
    }
    if (off >= 0xf0 && off < 0x100)
    {
        return ioIntr[(off - 0xf0) / 4];
    }
    if (off >= 0x100 && off < 0x160)
    {
        int c = (off >= 0x130) ? 1 : 0;
        uint32_t o = off - (c ? 0x130 : 0x100);
        int r = (int)((o % 16) / 4);
        if (o < 0x10)
        {
            return ioInte[c][r];
        }
        if (o < 0x20)
        {
            return ioIntf[c][r];
        }
        return (ioIntr[r] & ioInte[c][r]) | ioIntf[c][r];
    }
    return 0;
}

void Rp2040::scriviIo(uint32_t off, uint32_t v)
{
    if (off < 0xf0)
    {
        int p = (int)(off / 8);
        if (p < nGpio && (off & 4))
        {
            ioCtrl[p] = v;
            if ((v & 0x1f) == 3)
            {
                I2cBitBang *bb = bitBang[(p >> 1) & 1];
                if (p & 1)
                {
                    bb->scl = p;
                }
                else
                {
                    bb->sda = p;
                }
            }
            pinCambiato();
        }
        return;
    }
    if (off >= 0xf0 && off < 0x100)
    {
        int r = (int)((off - 0xf0) / 4);
        ioIntr[r] &= ~(v & 0xccccccccu);
        aggiornaIoIrq();
        return;
    }
    if (off >= 0x100 && off < 0x160)
    {
        int c = (off >= 0x130) ? 1 : 0;
        uint32_t o = off - (c ? 0x130 : 0x100);
        int r = (int)((o % 16) / 4);
        if (o < 0x10)
        {
            ioInte[c][r] = v;
        }
        else if (o < 0x20)
        {
            ioIntf[c][r] = v;
        }
        aggiornaIoIrq();
    }
}

void Rp2040::aggiornaFlashCs()
{
    uint32_t ov = (qspiCtrl[1] >> 8) & 3;
    bool sel;
    if (ov == 2)
    {
        sel = true;
    }
    else if (ov == 3)
    {
        sel = false;
    }
    else
    {
        sel = (ssiEn & 1) && (ssiSer & 1);
    }
    if (sel != flashSelezionata)
    {
        flashSelezionata = sel;
        memFlash.selezione(sel);
    }
}

uint32_t Rp2040::leggiSsi(uint32_t off)
{
    switch (off)
    {
        case 0x00:
            return ssiCtrl0;
        case 0x04:
            return ssiCtrl1;
        case 0x08:
            return ssiEn;
        case 0x10:
            return ssiSer;
        case 0x14:
            return ssiBaud;
        case 0x20:
            return 0;
        case 0x24:
            return (uint32_t)ssiRx.size();
        case 0x28:
            return 0x06 | (ssiRx.empty() ? 0 : 0x08);
        case 0x58:
            return 0x51535049;
        case 0x5c:
            return 0x3430312a;
        case 0x60:
        {
            if (ssiRx.empty())
            {
                return 0;
            }
            uint32_t v = ssiRx.front();
            ssiRx.pop_front();
            return v;
        }
        case 0xf4:
            return ssiSpiCtrl;
    }
    return 0;
}

void Rp2040::scriviSsi(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x00:
            ssiCtrl0 = v;
            break;
        case 0x04:
            ssiCtrl1 = v;
            break;
        case 0x08:
            ssiEn = v & 1;
            if (!ssiEn)
            {
                ssiRx.clear();
            }
            aggiornaFlashCs();
            break;
        case 0x10:
            ssiSer = v;
            aggiornaFlashCs();
            break;
        case 0x14:
            ssiBaud = v;
            break;
        case 0x60:
        {
            aggiornaFlashCs();
            int tmod = (int)((ssiCtrl0 >> 8) & 3);
            uint8_t r = memFlash.trasferisci((uint8_t)v);
            if (tmod == 0)
            {
                if (ssiRx.size() < 16)
                {
                    ssiRx.push_back(r);
                }
            }
            else if (tmod == 3)
            {
                uint32_t n = (ssiCtrl1 & 0xffff) + 1;
                (void)n;
            }
            break;
        }
        case 0xf4:
            ssiSpiCtrl = v;
            break;
    }
}

uint32_t Rp2040::leggiPeriferica(int c, uint32_t a)
{
    (void)c;
    uint32_t base = a & 0xffffc000u;
    uint32_t off = a & 0xfff;
    switch (base)
    {
        case 0x40000000:
            if (off == 0)
            {
                return 0x10002927;
            }
            if (off == 4)
            {
                return 2;
            }
            return 0;
        case 0x40004000:
            if (off == 0x08)
            {
                return 0x10000000;
            }
            break;
        case 0x40008000:
            return leggiClocks(off);
        case 0x4000c000:
            if (off == 0)
            {
                return regResets;
            }
            if (off == 8)
            {
                return ~regResets & 0x01ffffff;
            }
            break;
        case 0x40010000:
            if (off == 0)
            {
                return psmFrceOn;
            }
            if (off == 4)
            {
                return psmFrceOff;
            }
            if (off == 0xc)
            {
                return ~psmFrceOff & 0x1ffff;
            }
            break;
        case 0x40014000:
            return leggiIo(off);
        case 0x40018000:
            if (off < 0x30 && (off & 4))
            {
                return qspiCtrl[off / 8];
            }
            return 0;
        case 0x4001c000:
            if (off >= 4 && off < 4 + 4 * 32)
            {
                return padCtrl[(off - 4) / 4];
            }
            return 0;
        case 0x40024000:
            if (off == 0)
            {
                return xoscCtrl;
            }
            if (off == 4)
            {
                return ((xoscCtrl & 0xfff000) == 0xfab000) ? 0x80001000u : 0x80001000u;
            }
            break;
        case 0x40028000:
        case 0x4002c000:
        {
            int n = base == 0x40028000 ? 0 : 1;
            switch (off)
            {
                case 0x0:
                    return pllCs[n] | 0x80000000u;
                case 0x4:
                    return pllPwr[n];
                case 0x8:
                    return pllFb[n];
                case 0xc:
                    return pllPrim[n];
            }
            return 0;
        }
        case 0x40034000:
            return uart[0]->leggi(off);
        case 0x4003c000:
            return spi[0]->leggi(off);
        case 0x40040000:
            return spi[1]->leggi(off);
        case 0x40044000:
            return i2c[0]->leggi(off);
        case 0x40048000:
            return i2c[1]->leggi(off);
        case 0x4004c000:
            return adc->leggi(off);
        case 0x40050000:
            return pwm->leggi(off);
        case 0x40038000:
            return uart[1]->leggi(off);
        case 0x40054000:
            return leggiTimer(off);
        case 0x4005c000:
            if (modello != 2350)
            {
                return leggiRtc(off);
            }
            break;
        case 0x40058000:
            switch (off)
            {
                case 0x00:
                    return wdCtrl | (wdContatore() & 0xffffff);
                case 0x08:
                    return wdReason;
                case 0x2c:
                    return wdTick | ((wdTick & 0x200) ? 0x400u : 0u);
            }
            if (off >= 0x0c && off < 0x2c)
            {
                return wdScratch[(off - 0x0c) / 4];
            }
            return 0;
        case 0x40060000:
            if (off == 0x18)
            {
                return 0x80001000u;
            }
            if (off == 0x1c)
            {
                return (uint32_t)(rand() & 1);
            }
            break;
        case 0x40064000:
            if (off == 0)
            {
                return 0xb1;
            }
            if (off == 4)
            {
                return 0x91;
            }
            break;
        case 0x4006c000:
            if (off == 0)
            {
                return 5;
            }
            break;
        case 0x18000000:
            return leggiSsi(off);
        case 0x50110000:
            return usb->leggi(off);
        case 0x50000000:
            return dma->leggi(a & 0xfff);
        case 0x50200000:
            return pio[0]->leggi(off);
        case 0x50300000:
            return pio[1]->leggi(off);
        case 0x14000000:
            if (off == 0x08)
            {
                return 0x3;
            }
            break;
    }
    auto it = registri.find(a);
    if (it != registri.end())
    {
        return it->second;
    }
    return 0;
}

void Rp2040::scriviPeriferica(int c, uint32_t a, uint32_t v)
{
    (void)c;
    uint32_t base = a & 0xffffc000u;
    uint32_t off = a & 0xfff;
    switch (base)
    {
        case 0x40008000:
            scriviClocks(off, v);
            return;
        case 0x4000c000:
            if (off == 0)
            {
                regResets = v & 0x01ffffff;
                if (regResets & (1u << 22))
                {
                    uart[0]->reset();
                }
                if (regResets & (1u << 23))
                {
                    uart[1]->reset();
                }
                if (regResets & (1u << 24))
                {
                    usb->reset();
                }
                if (regResets & (1u << 0))
                {
                    adc->reset();
                }
                if (regResets & (1u << 3))
                {
                    i2c[0]->reset();
                }
                if (regResets & (1u << 4))
                {
                    i2c[1]->reset();
                }
                if (regResets & (1u << 14))
                {
                    pwm->reset();
                }
                if (regResets & (1u << 16))
                {
                    spi[0]->reset();
                }
                if (regResets & (1u << 17))
                {
                    spi[1]->reset();
                }
                if (regResets & (1u << 5))
                {
                    for (int p = 0; p < 30; p++)
                    {
                        ioCtrl[p] = 0x1f;
                    }
                }
                pinCambiato();
            }
            return;
        case 0x40010000:
            if (off == 0)
            {
                psmFrceOn = v & 0x1ffff;
            }
            else if (off == 4)
            {
                uint32_t prima = psmFrceOff;
                psmFrceOff = v & 0x1ffff;
                if ((psmFrceOff & 0x10000) && !(prima & 0x10000))
                {
                    core[1]->fermo = true;
                }
                if (!(psmFrceOff & 0x10000) && (prima & 0x10000))
                {
                    core[1]->reset(0);
                    core[1]->fermo = false;
                    fifo[0].clear();
                    fifo[1].clear();
                    aggiornaSio();
                }
            }
            return;
        case 0x40014000:
            scriviIo(off, v);
            return;
        case 0x40018000:
            if (off < 0x30 && (off & 4))
            {
                qspiCtrl[off / 8] = v;
                aggiornaFlashCs();
            }
            return;
        case 0x4001c000:
            if (off >= 4 && off < 4 + 4 * 32)
            {
                padCtrl[(off - 4) / 4] = v;
                pinCambiato();
            }
            return;
        case 0x40024000:
            if (off == 0)
            {
                xoscCtrl = v;
            }
            return;
        case 0x40028000:
        case 0x4002c000:
        {
            int n = base == 0x40028000 ? 0 : 1;
            switch (off)
            {
                case 0x0:
                    pllCs[n] = v & 0x13f;
                    break;
                case 0x4:
                    pllPwr[n] = v & 0x2d;
                    break;
                case 0x8:
                    pllFb[n] = v & 0xfff;
                    break;
                case 0xc:
                    pllPrim[n] = v & 0x77000;
                    break;
            }
            ricalcolaClock();
            return;
        }
        case 0x40034000:
            uart[0]->scrivi(off, v);
            pinCambiato();
            return;
        case 0x4003c000:
            spi[0]->scrivi(off, v);
            return;
        case 0x40040000:
            spi[1]->scrivi(off, v);
            return;
        case 0x40044000:
            i2c[0]->scrivi(off, v);
            return;
        case 0x40048000:
            i2c[1]->scrivi(off, v);
            return;
        case 0x4004c000:
            adc->scrivi(off, v);
            return;
        case 0x40050000:
            pwm->scrivi(off, v);
            return;
        case 0x40038000:
            uart[1]->scrivi(off, v);
            pinCambiato();
            return;
        case 0x40054000:
            scriviTimer(off, v);
            return;
        case 0x40058000:
            switch (off)
            {
                case 0x00:
                    if ((v & 0x40000000u) && !(wdCtrl & 0x40000000u))
                    {
                        wdRif = tCorrente;
                    }
                    wdCtrl = v & 0x7f000000u;
                    if (v & 0x80000000u)
                    {
                        riavvioRichiesto = 2;
                    }
                    return;
                case 0x04:
                    wdLoad = v & 0xffffff;
                    wdRif = tCorrente;
                    return;
                case 0x2c:
                    wdTick = v & 0x3ff;
                    return;
            }
            if (off >= 0x0c && off < 0x2c)
            {
                wdScratch[(off - 0x0c) / 4] = v;
            }
            return;
        case 0x18000000:
            scriviSsi(off, v);
            return;
        case 0x4005c000:
            if (modello != 2350)
            {
                scriviRtc(off, v);
                return;
            }
            break;
    }
    registri[a] = v;
}

static int64_t rtcGiorni(int anno, int mese, int giorno)
{
    static const int cum[12] = {0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334};
    int64_t g = (int64_t)anno * 365 + (anno - 1) / 4 - (anno - 1) / 100 + (anno - 1) / 400;
    if (mese < 1 || mese > 12)
    {
        mese = 1;
    }
    g += cum[mese - 1] + giorno - 1;
    bool bis = (anno % 4 == 0 && anno % 100 != 0) || anno % 400 == 0;
    if (bis && mese > 2)
    {
        g++;
    }
    return g;
}

uint32_t Rp2040::leggiRtc(uint32_t off)
{
    bool attivo = (rtcCtrl & 1) != 0;
    int64_t s = rtcSecondi + (attivo ? (tCorrente - rtcRif) / 1000000000LL : 0);
    int64_t giorni = s / 86400;
    int64_t resto = s % 86400;
    int anno = (int)(giorni / 366);
    while (rtcGiorni(anno + 1, 1, 1) <= giorni)
    {
        anno++;
    }
    int mese = 1;
    while (mese < 12 && rtcGiorni(anno, mese + 1, 1) <= giorni)
    {
        mese++;
    }
    int giorno = (int)(giorni - rtcGiorni(anno, mese, 1)) + 1;
    int dotw = (int)((giorni + 1) % 7);
    switch (off)
    {
        case 0x04:
            return rtcSetup0;
        case 0x08:
            return rtcSetup1;
        case 0x0c:
            return (rtcCtrl & 1) | (attivo ? 2u : 0u);
        case 0x18:
            return ((uint32_t)anno << 12) | ((uint32_t)mese << 8) | (uint32_t)giorno;
        case 0x1c:
            return ((uint32_t)dotw << 24) | ((uint32_t)(resto / 3600) << 16) | ((uint32_t)((resto / 60) % 60) << 8) | (uint32_t)(resto % 60);
    }
    auto it = registri.find(0x4005c000u + off);
    return it != registri.end() ? it->second : 0;
}

void Rp2040::scriviRtc(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x04:
            rtcSetup0 = v;
            return;
        case 0x08:
            rtcSetup1 = v;
            return;
        case 0x0c:
            if (v & 0x10)
            {
                int anno = (rtcSetup0 >> 12) & 0xfff;
                int mese = (rtcSetup0 >> 8) & 0xf;
                int giorno = rtcSetup0 & 0x1f;
                int ore = (rtcSetup1 >> 16) & 0x1f;
                int minuti = (rtcSetup1 >> 8) & 0x3f;
                int sec = rtcSetup1 & 0x3f;
                rtcSecondi = rtcGiorni(anno, mese, giorno) * 86400 + ore * 3600 + minuti * 60 + sec;
                rtcRif = tCorrente;
            }
            if ((v & 1) && !(rtcCtrl & 1))
            {
                rtcRif = tCorrente;
            }
            else if (!(v & 1) && (rtcCtrl & 1))
            {
                rtcSecondi += (tCorrente - rtcRif) / 1000000000LL;
            }
            rtcCtrl = v & 1;
            return;
    }
    registri[0x4005c000u + off] = v;
}

int64_t Rp2040::prossimoEvento() const
{
    int64_t t = INT64_MAX;
    for (int i = 0; i < 2; i++)
    {
        int64_t u = uart[i]->prossimo();
        if (u < t)
        {
            t = u;
        }
    }
    if (wdCtrl & 0x40000000u)
    {
        int64_t tw = wdRif + ((int64_t)wdLoad / (modello == 2350 ? 1 : 2) + 1) * 1000;
        if (tw < t)
        {
            t = tw;
        }
    }
    int64_t te = const_cast<Rp2040 *>(this)->est()->prossimoEsterno();
    if (te < t)
    {
        t = te;
    }
    int64_t cand[7] = {usb->prossimo(), i2c[0]->prossimo(), i2c[1]->prossimo(), spi[0]->prossimo(), spi[1]->prossimo(), pwm->prossimo(), adc->prossimo()};
    for (int k = 0; k < 7; k++)
    {
        if (cand[k] < t)
        {
            t = cand[k];
        }
    }
    if (armati)
    {
        uint32_t basso = (uint32_t)tempoUs();
        for (int i = 0; i < 4; i++)
        {
            if ((armati >> i) & 1)
            {
                int64_t dUs = (int64_t)(int32_t)(allarme[i] - basso);
                if (dUs < 0)
                {
                    dUs = 0;
                }
                int64_t tt = ((int64_t)(tNs / 1000) + dUs) * 1000;
                if (tt < t)
                {
                    t = tt;
                }
            }
        }
    }
    if (modello == 2350 && (mtimeCtrl & 1))
    {
        uint64_t adesso = mtimeAdesso();
        for (int c = 0; c < 2; c++)
        {
            if (mtimecmp[c] > adesso && mtimecmp[c] - adesso < (1ull << 40))
            {
                int64_t tt = tNs + (int64_t)(mtimecmp[c] - adesso) * 1000;
                if (tt < t)
                {
                    t = tt;
                }
            }
        }
    }
    for (int c = 0; c < 2; c++)
    {
        int64_t s = core[c]->cicliAlProssimoSystick();
        if (s != INT64_MAX)
        {
            int64_t tt = tNs + (int64_t)((double)s * 1e9 / frequenzaSys);
            if (tt < t)
            {
                t = tt;
            }
        }
    }
    return t;
}

void Rp2040::aggiornaPeriferiche()
{
    uart[0]->aggiorna(tNs);
    uart[1]->aggiorna(tNs);
    usb->aggiorna(tNs);
    i2c[0]->aggiorna(tNs);
    i2c[1]->aggiorna(tNs);
    spi[0]->aggiorna(tNs);
    spi[1]->aggiorna(tNs);
    pwm->aggiorna(tNs);
    adc->aggiorna(tNs);
    est()->scadenzeEsterne(tNs);
    aggiornaTimer();
    if (modello == 2350)
    {
        aggiornaMtime();
    }
}

void Rp2040::esegui(int64_t durata, int msMax)
{
    int64_t fine = tNs + durata;
    auto inizio = std::chrono::steady_clock::now();
    const int QUANTO = 64;
    int contatore = 0;
    while (tNs < fine)
    {
        if (riavvioRichiesto)
        {
            int causa = riavvioRichiesto;
            riavvioRichiesto = 0;
            riavvia(causa);
        }
        for (int c = 0; c < 2; c++)
        {
            if (core[c]->ultimoErrore == "SYSRESETREQ")
            {
                core[c]->ultimoErrore.clear();
                riavvia(0);
                break;
            }
        }
        if ((wdCtrl & 0x40000000u) && wdContatore() == 0)
        {
            riavvia(1);
        }
        bool tuttiFermi = !pio[0]->attivo() && !pio[1]->attivo() && !pio[2]->attivo() && !dma->pronto();
        for (int c = 0; c < 2; c++)
        {
            if (!core[c]->fermo && !core[c]->inAttesa())
            {
                tuttiFermi = false;
            }
        }
        double nsCiclo = 1e9 / frequenzaSys;
        if (tuttiFermi)
        {
            int64_t p = prossimoEvento();
            if (p > fine)
            {
                p = fine;
            }
            if (p <= tNs)
            {
                p = tNs + 1;
            }
            int64_t passati = (int64_t)((double)(p - tNs) / nsCiclo);
            for (int c = 0; c < 2; c++)
            {
                if (!core[c]->fermo)
                {
                    core[c]->avanzaSystick(passati);
                    core[c]->cicli += (uint64_t)passati;
                }
            }
            tNs = p;
            tCorrente = tNs;
            aggiornaPeriferiche();
            for (int c = 0; c < 2; c++)
            {
                if (!core[c]->fermo && core[c]->inAttesa())
                {
                    core[c]->passo();
                }
            }
            continue;
        }
        for (int c = 0; c < 2; c++)
        {
            Processore *pc = core[c];
            tCorrente = tNs;
            if (pc->fermo)
            {
                continue;
            }
            int fatti = 0;
            while (fatti < QUANTO)
            {
                if (pc->inAttesa())
                {
                    pc->passo();
                    if (pc->inAttesa())
                    {
                        pc->avanzaSystick(QUANTO - fatti);
                        pc->cicli += (uint64_t)(QUANTO - fatti);
                        break;
                    }
                }
                int dc = pc->passo();
                pc->avanzaSystick(dc);
                fatti += dc;
                tCorrente = tNs + (int64_t)(fatti * nsCiclo);
                if (!pc->ultimoErrore.empty() && errore.empty())
                {
                    errore = pc->ultimoErrore;
                }
            }
        }
        tCorrente = tNs;
        dma->esegui(QUANTO);
        pio[0]->esegui(QUANTO, tNs, nsCiclo);
        pio[1]->esegui(QUANTO, tNs, nsCiclo);
        pio[2]->esegui(QUANTO, tNs, nsCiclo);
        restoNs += QUANTO * nsCiclo;
        int64_t intero = (int64_t)restoNs;
        restoNs -= (double)intero;
        tNs += intero;
        tCorrente = tNs;
        aggiornaPeriferiche();
        if (msMax > 0 && ++contatore >= 256)
        {
            contatore = 0;
            auto ora = std::chrono::steady_clock::now();
            if (std::chrono::duration_cast<std::chrono::milliseconds>(ora - inizio).count() >= msMax)
            {
                break;
            }
        }
    }
}
