#include "rp2040.h"

#include <cstdlib>

static const uint32_t HLE_LOOKUP = 0x7000;
static const uint32_t HLE_NULLA = 0x7004;
static const uint32_t HLE_FUNZIONI = 0x7020;
static const uint32_t HLE_DATI = 0x7400;
static const uint32_t HLE_RAM = 0x7c00;
static const uint32_t HLE_RAM_FINE = 0x7d00;
static const uint32_t ROM_INGRESSO = 0x7dfc;
static const uint32_t RAM_DEVINFO = HLE_RAM + 0x00;
static const uint32_t RAM_XIPFUNC = HLE_RAM + 0x04;
static const uint32_t RAM_PT = HLE_RAM + 0x40;

static const uint16_t codiciRom[] = {
    'C' | ('X' << 8), 'E' | ('X' << 8), 'F' | ('C' << 8), 'I' | ('F' << 8), 'R' | ('E' << 8), 'R' | ('P' << 8), 'C' | ('4' << 8),
    'L' | ('3' << 8), 'M' | ('C' << 8), 'M' | ('S' << 8), 'P' | ('3' << 8), 'R' | ('3' << 8), 'S' | ('4' << 8), 'T' | ('3' << 8),
    'U' | ('B' << 8), 'A' | ('B' << 8), 'C' | ('I' << 8), 'E' | ('B' << 8), 'F' | ('A' << 8), 'F' | ('O' << 8), 'G' | ('B' << 8),
    'G' | ('P' << 8), 'G' | ('S' << 8), 'G' | ('U' << 8), 'L' | ('P' << 8), 'O' | ('A' << 8), 'R' | ('A' << 8), 'R' | ('B' << 8),
    'R' | ('C' << 8), 'S' | ('C' << 8), 'S' | ('P' << 8), 'S' | ('R' << 8), 'S' | ('S' << 8), 'X' | ('M' << 8), 'V' | ('B' << 8)};
static const int N_CODICI = (int)(sizeof(codiciRom) / sizeof(codiciRom[0]));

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

static inline void s16(uint8_t *p, uint16_t v)
{
    p[0] = (uint8_t)v;
    p[1] = (uint8_t)(v >> 8);
}

int Rp2040::irqModello(int n) const
{
    if (modello != 2350)
    {
        return n >= 32 ? -1 : n;
    }
    switch (n)
    {
        case 0:
        case 1:
        case 2:
        case 3:
            return n;
        case IRQ_PWM:
            return 8;
        case IRQ_USB:
            return 14;
        case IRQ_XIP:
            return 9;
        case IRQ_PIO0_0:
            return 15;
        case IRQ_PIO0_1:
            return 16;
        case IRQ_PIO1_0:
            return 17;
        case IRQ_PIO1_1:
            return 18;
        case IRQ_PIO2_0:
            return 19;
        case IRQ_PIO2_1:
            return 20;
        case IRQ_DMA0:
            return 10;
        case IRQ_DMA1:
            return 11;
        case IRQ_DMA2:
            return 12;
        case IRQ_DMA3:
            return 13;
        case IRQ_IO_BANK0:
            return 21;
        case IRQ_IO_QSPI:
            return 22;
        case IRQ_SIO_PROC0:
        case IRQ_SIO_PROC1:
            return 25;
        case IRQ_SIO_BELL:
            return 26;
        case IRQ_SIO_MTIME:
            return 29;
        case IRQ_CLOCKS:
            return 30;
        case IRQ_SPI0:
            return 31;
        case IRQ_SPI1:
            return 32;
        case IRQ_UART0:
            return 33;
        case IRQ_UART1:
            return 34;
        case IRQ_ADC:
            return 35;
        case IRQ_I2C0:
            return 36;
        case IRQ_I2C1:
            return 37;
    }
    return -1;
}

void Rp2040::costruisciRom2350()
{
    std::fill(bootrom.begin(), bootrom.end(), 0);
    bootrom[0x10] = 'M';
    bootrom[0x11] = 'u';
    bootrom[0x12] = 2;
    bootrom[0x13] = 2;
    s16(&bootrom[0x14], (uint16_t)HLE_DATI);
    s16(&bootrom[0x16], (uint16_t)(HLE_LOOKUP | 1));
    s16(&bootrom[0x7df8], (uint16_t)HLE_LOOKUP);
    s16(&bootrom[0x7dfa], (uint16_t)HLE_LOOKUP);
    s32(&bootrom[HLE_DATI], 0x52617469);
    const char *testo = "Ratio RP2350 HLE";
    for (int i = 0; testo[i]; i++)
    {
        bootrom[HLE_DATI + 0x10 + i] = (uint8_t)testo[i];
    }
}

uint32_t Rp2040::argomento(int c, int i)
{
    return core[c]->registro(core[c]->riscv() ? 10 + i : i);
}

void Rp2040::risultato(int c, uint32_t v)
{
    core[c]->impostaRegistro(core[c]->riscv() ? 10 : 0, v);
}

bool Rp2040::chiamataRom(int c, uint32_t pc)
{
    if (modello != 2350)
    {
        return false;
    }
    pc &= ~1u;
    if (pc == ROM_INGRESSO)
    {
        if (c == 1)
        {
            core1InRom = true;
            core[1]->fermo = true;
            lancioPasso = 0;
        }
        else
        {
            riavvioRichiesto = 2;
        }
        return true;
    }
    if (pc == HLE_LOOKUP)
    {
        uint32_t codice = argomento(c, 0) & 0xffff;
        uint32_t maschera = argomento(c, 1);
        uint32_t ris = 0;
        if (maschera & 0x40)
        {
            switch (codice)
            {
                case 'G' | ('R' << 8):
                    ris = HLE_DATI;
                    break;
                case 'C' | ('R' << 8):
                    ris = HLE_DATI + 0x10;
                    break;
                case 'F' | ('D' << 8):
                    ris = RAM_DEVINFO;
                    break;
                case 'P' | ('T' << 8):
                    ris = RAM_PT;
                    break;
                case 'X' | ('F' << 8):
                    ris = RAM_XIPFUNC;
                    break;
            }
        }
        else
        {
            for (int i = 0; i < N_CODICI; i++)
            {
                if (codiciRom[i] == codice)
                {
                    ris = HLE_FUNZIONI + 4 * (uint32_t)i;
                    if (!core[c]->riscv())
                    {
                        ris |= 1;
                    }
                    break;
                }
            }
        }
        risultato(c, ris);
        return true;
    }
    if (pc == HLE_NULLA)
    {
        return true;
    }
    if (pc >= HLE_FUNZIONI && pc < HLE_FUNZIONI + 4 * (uint32_t)N_CODICI && ((pc - HLE_FUNZIONI) & 3) == 0)
    {
        uint32_t r = eseguiRom(c, codiciRom[(pc - HLE_FUNZIONI) / 4]);
        risultato(c, r);
        return true;
    }
    return false;
}

uint32_t Rp2040::eseguiRom(int c, uint16_t codice)
{
    uint32_t a0 = argomento(c, 0);
    uint32_t a1 = argomento(c, 1);
    uint32_t a2 = argomento(c, 2);
    uint32_t a3 = argomento(c, 3);
    switch (codice)
    {
        case 'C' | ('X' << 8):
        case 'E' | ('X' << 8):
        case 'F' | ('C' << 8):
        case 'I' | ('F' << 8):
        case 'R' | ('A' << 8):
        case 'X' | ('M' << 8):
        case 'S' | ('R' << 8):
        case 'L' | ('P' << 8):
            return 0;
        case 'R' | ('E' << 8):
        {
            uint32_t inizio = a0 & 0x00ffffffu & ~0xfffu;
            uint32_t fine = (a0 & 0x00ffffffu) + a1;
            for (uint32_t k = inizio; k < fine && k < flash.size(); k++)
            {
                flash[k] = 0xff;
            }
            memFlash.modificata = true;
            return 0;
        }
        case 'R' | ('P' << 8):
        {
            uint32_t base = a0 & 0x00ffffffu;
            for (uint32_t k = 0; k < a2 && base + k < flash.size(); k++)
            {
                flash[base + k] &= leggi8(c, a1 + k);
            }
            memFlash.modificata = true;
            return 0;
        }
        case 'F' | ('O' << 8):
        {
            uint32_t op = (a0 >> 16) & 7;
            uint32_t ind = a1;
            if (ind >= 0x10000000)
            {
                ind -= 0x10000000;
            }
            ind &= 0x00ffffffu;
            if (ind + a2 > flash.size())
            {
                return (uint32_t)-10;
            }
            if (op == 0)
            {
                for (uint32_t k = ind & ~0xfffu; k < ind + a2; k++)
                {
                    flash[k] = 0xff;
                }
                memFlash.modificata = true;
            }
            else if (op == 1)
            {
                for (uint32_t k = 0; k < a2; k++)
                {
                    flash[ind + k] &= leggi8(c, a3 + k);
                }
                memFlash.modificata = true;
            }
            else if (op == 2)
            {
                for (uint32_t k = 0; k < a2; k++)
                {
                    scrivi8(c, a3 + k, flash[ind + k]);
                }
            }
            return 0;
        }
        case 'F' | ('A' << 8):
            if (a0 >= 0x10000000 && a0 < 0x10000000 + flash.size())
            {
                return a0 - 0x10000000;
            }
            return (uint32_t)-10;
        case 'M' | ('C' << 8):
        case 'C' | ('4' << 8):
            for (uint32_t k = 0; k < a2; k++)
            {
                scrivi8(c, a0 + k, leggi8(c, a1 + k));
            }
            return a0;
        case 'M' | ('S' << 8):
        case 'S' | ('4' << 8):
            for (uint32_t k = 0; k < a2; k++)
            {
                scrivi8(c, a0 + k, (uint8_t)a1);
            }
            return a0;
        case 'L' | ('3' << 8):
            return a0 ? (uint32_t)__builtin_clz(a0) : 32u;
        case 'T' | ('3' << 8):
            return a0 ? (uint32_t)__builtin_ctz(a0) : 32u;
        case 'P' | ('3' << 8):
            return (uint32_t)__builtin_popcount(a0);
        case 'R' | ('3' << 8):
        {
            uint32_t v = 0;
            for (int i = 0; i < 32; i++)
            {
                if ((a0 >> i) & 1)
                {
                    v |= 1u << (31 - i);
                }
            }
            return v;
        }
        case 'R' | ('B' << 8):
        case 'U' | ('B' << 8):
        {
            uint32_t tipo = codice == ('U' | ('B' << 8)) ? 2 : (a0 & 0xf);
            if (tipo == 2)
            {
                errore = "BOOTSEL";
                core[0]->fermo = true;
                core[1]->fermo = true;
            }
            else
            {
                wdScratch[4] = 0;
                riavvioRichiesto = 2;
            }
            return 0;
        }
        case 'G' | ('S' << 8):
        {
            uint32_t buf = a0;
            uint32_t max = a1;
            uint32_t flags = a2;
            uint32_t parole[16];
            uint32_t n = 1;
            uint32_t fatti = 0;
            if (flags & 1)
            {
                parole[n++] = 1;
                parole[n++] = 0x52617469;
                parole[n++] = 0x4c545a30;
                fatti |= 1;
            }
            if (flags & 2)
            {
                parole[n++] = 0;
                fatti |= 2;
            }
            if (flags & 4)
            {
                parole[n++] = riscvCore ? 1u : 0u;
                fatti |= 4;
            }
            if (flags & 8)
            {
                parole[n++] = 0x0a00;
                fatti |= 8;
            }
            if (flags & 0x10)
            {
                for (int i = 0; i < 4; i++)
                {
                    parole[n++] = (uint32_t)rand();
                }
                fatti |= 0x10;
            }
            if (flags & 0x40)
            {
                for (int i = 0; i < 4; i++)
                {
                    parole[n++] = 0;
                }
                fatti |= 0x40;
            }
            parole[0] = fatti;
            if (n > max)
            {
                return (uint32_t)-13;
            }
            for (uint32_t i = 0; i < n; i++)
            {
                scrivi32(c, buf + 4 * i, parole[i]);
            }
            return n;
        }
        case 'G' | ('P' << 8):
        {
            if (a1 < 3)
            {
                return (uint32_t)-13;
            }
            scrivi32(c, a0, a2 & 1);
            scrivi32(c, a0 + 4, 0);
            scrivi32(c, a0 + 8, 0xfc000000u);
            return 3;
        }
        case 'O' | ('A' << 8):
        {
            uint32_t n = a1 > 4096 ? 4096 : a1;
            if (!(a2 & 0x10000))
            {
                for (uint32_t k = 0; k < n; k++)
                {
                    scrivi8(c, a0 + k, 0);
                }
            }
            return 0;
        }
        case 'R' | ('C' << 8):
            return 0;
        case 'S' | ('S' << 8):
            return 0;
        case 'G' | ('B' << 8):
        case 'G' | ('U' << 8):
        case 'A' | ('B' << 8):
        case 'C' | ('I' << 8):
        case 'E' | ('B' << 8):
            return (uint32_t)-17;
        default:
            return (uint32_t)-4;
    }
}

void Rp2040::avvioHle()
{
    core1InRom = true;
    core[1]->fermo = true;
    lancioPasso = 0;
    s32(&bootrom[RAM_DEVINFO], 0x0a000a00u);
    s32(&bootrom[RAM_XIPFUNC], HLE_NULLA | (riscvCore ? 0u : 1u));
    for (uint32_t k = RAM_PT; k < RAM_PT + 0x40; k++)
    {
        bootrom[k] = 0;
    }
    s32(&bootram[0], riscvCore ? 0x00008067u : 0x00004770u);
    if (wdScratch[4] == 0xb007c0d3u && (wdScratch[5] ^ (uint32_t)(-(int32_t)0xb007c0d3)) == wdScratch[7])
    {
        uint32_t pc = wdScratch[7];
        wdScratch[4] = 0;
        core[0]->fermo = false;
        core[0]->avvia(pc & ~1u, wdScratch[6], 0);
        return;
    }
    uint32_t inizio = 0;
    bool trovato = false;
    uint32_t pc = 0;
    uint32_t sp = 0;
    uint32_t vt = 0x10000000;
    bool haIngresso = false;
    int cpu = -1;
    for (uint32_t o = 0; o < 4096 && !trovato; o += 4)
    {
        if (l32(&flash[o]) != 0xffffded3u)
        {
            continue;
        }
        uint32_t p = o + 4;
        bool immagine = false;
        bool valido = false;
        int cpuBlocco = -1;
        uint32_t pcB = 0;
        uint32_t spB = 0;
        uint32_t vtB = 0x10000000;
        bool ingressoB = false;
        while (p + 4 <= flash.size() && p < o + 1024)
        {
            uint8_t tipo = flash[p];
            uint32_t dim = flash[p + 1];
            if (tipo & 0x80)
            {
                dim |= (uint32_t)flash[p + 2] << 8;
            }
            if (tipo == 0xff)
            {
                if (l32(&flash[p + 4 * dim + 4]) == 0xab123579u || l32(&flash[p + 8]) == 0xab123579u)
                {
                    valido = true;
                }
                break;
            }
            if (dim == 0)
            {
                break;
            }
            if ((tipo & 0x7f) == 0x42)
            {
                uint16_t fl = (uint16_t)(flash[p + 2] | (flash[p + 3] << 8));
                if ((fl & 0xf) == 1)
                {
                    immagine = true;
                    cpuBlocco = (fl >> 8) & 7;
                }
            }
            else if ((tipo & 0x7f) == 0x44)
            {
                pcB = l32(&flash[p + 4]);
                spB = l32(&flash[p + 8]);
                ingressoB = true;
            }
            else if ((tipo & 0x7f) == 0x03)
            {
                vtB = l32(&flash[p + 4]);
            }
            else if ((tipo & 0x7f) == 0x06)
            {
                int n = flash[p + 3] & 0x7f;
                bool assoluto = (flash[p + 3] & 0x80) != 0;
                for (int k = 0; k < n; k++)
                {
                    uint32_t q = p + 4 + 12 * (uint32_t)k;
                    uint32_t mem = l32(&flash[q]);
                    uint32_t dest = l32(&flash[q + 4]);
                    uint32_t lun = l32(&flash[q + 8]);
                    if (assoluto)
                    {
                        lun -= dest;
                    }
                    else if (mem)
                    {
                        mem += 0x10000000u + o;
                    }
                    if (dest >= 0x20000000u && dest + lun <= 0x20000000u + dimSram && lun < dimSram)
                    {
                        for (uint32_t b = 0; b < lun; b++)
                        {
                            uint32_t src = mem - 0x10000000u + b;
                            sram[dest - 0x20000000u + b] = (mem && src < flash.size()) ? flash[src] : 0;
                        }
                    }
                }
            }
            p += 4 * dim;
        }
        if (valido && immagine)
        {
            trovato = true;
            inizio = o;
            cpu = cpuBlocco;
            pc = pcB;
            sp = spB;
            vt = vtB;
            haIngresso = ingressoB;
        }
    }
    (void)inizio;
    if (!trovato)
    {
        errore = "nessun IMAGE_DEF valido nei primi 4 KB della flash";
        core[0]->fermo = true;
        return;
    }
    if ((cpu == 1) != riscvCore)
    {
        errore = riscvCore ? "l'immagine e' per ARM, il simulatore e' RISC-V" : "l'immagine e' per RISC-V, il simulatore e' ARM";
        core[0]->fermo = true;
        return;
    }
    if (!haIngresso)
    {
        sp = leggi32(0, vt);
        pc = leggi32(0, vt + 4);
    }
    core[0]->fermo = false;
    core[0]->avvia(pc & ~1u, sp, riscvCore ? 0 : vt);
}

bool Rp2040::fifoLancio(uint32_t v)
{
    if (!core1InRom)
    {
        return false;
    }
    fifo[0].push_back(v);
    aggiornaSio();
    if (lancioPasso < 3)
    {
        uint32_t atteso = lancioPasso == 2 ? 1u : 0u;
        if (v == atteso)
        {
            lancioPasso++;
        }
        else
        {
            lancioPasso = v == 0 ? 1 : 0;
        }
        return true;
    }
    lancioDati[lancioPasso] = v;
    lancioPasso++;
    if (lancioPasso == 6)
    {
        lancioPasso = 0;
        core1InRom = false;
        core[1]->fermo = false;
        core[1]->avvia(lancioDati[5] & ~1u, lancioDati[4], lancioDati[3]);
    }
    return true;
}

uint64_t Rp2040::mtimeAdesso() const
{
    if (!(mtimeCtrl & 1))
    {
        return mtimeBase;
    }
    int64_t d = tCorrente - mtimeRif;
    if (d < 0)
    {
        d = 0;
    }
    return mtimeBase + (uint64_t)(d / 1000);
}

void Rp2040::aggiornaMtime()
{
    uint64_t t = mtimeAdesso();
    for (int c = 0; c < 2; c++)
    {
        bool lv = t >= mtimecmp[c];
        if (core[c]->riscv())
        {
            core[c]->impostaIrqLocale(7, lv);
        }
        else
        {
            core[c]->impostaIrq(29, lv);
        }
    }
}

void Rp2040::irqLocaleSio(int c)
{
    if (core[c]->riscv())
    {
        core[c]->impostaIrqLocale(3, ((softIrq >> c) & 1) != 0);
    }
    core[c]->impostaIrq(26, campanelli[c] != 0);
}

uint32_t Rp2040::leggiSio2350(int c, uint32_t off)
{
    if (off >= 0x100 && off < 0x180)
    {
        return leggiSio(c, off);
    }
    switch (off)
    {
        case 0x000:
            return (uint32_t)c;
        case 0x004:
            return (uint32_t)livelloPrec;
        case 0x008:
            return (uint32_t)((livelloPrec >> 32) & 0xffff) | (1u << 27) | (0xfu << 28);
        case 0x010:
            return (uint32_t)gpioOut;
        case 0x014:
            return (uint32_t)(gpioOut >> 32);
        case 0x030:
            return (uint32_t)gpioOe;
        case 0x034:
            return (uint32_t)(gpioOe >> 32);
        case 0x050:
        {
            uint32_t v = 0;
            if (!fifo[c].empty())
            {
                v |= 1;
            }
            if (fifo[c ^ 1].size() < 4 || (c == 0 && core1InRom))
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
        case 0x05c:
            return leggiSio(c, off);
        case 0x180:
        case 0x184:
            return campanelli[c ^ 1];
        case 0x188:
        case 0x18c:
            return campanelli[c];
        case 0x1a0:
            return softIrq;
        case 0x1a4:
            return mtimeCtrl;
        case 0x1b0:
            return (uint32_t)mtimeAdesso();
        case 0x1b4:
            return (uint32_t)(mtimeAdesso() >> 32);
        case 0x1b8:
            return (uint32_t)mtimecmp[c];
        case 0x1bc:
            return (uint32_t)(mtimecmp[c] >> 32);
    }
    return 0;
}

void Rp2040::scriviSio2350(int c, uint32_t off, uint32_t v)
{
    if (off >= 0x100 && off < 0x180)
    {
        scriviSio(c, off, v);
        return;
    }
    switch (off)
    {
        case 0x010:
            scriviSio(c, 0x010, v);
            return;
        case 0x018:
            scriviSio(c, 0x014, v);
            return;
        case 0x020:
            scriviSio(c, 0x018, v);
            return;
        case 0x028:
            scriviSio(c, 0x01c, v);
            return;
        case 0x030:
            scriviSio(c, 0x020, v);
            return;
        case 0x038:
            scriviSio(c, 0x024, v);
            return;
        case 0x040:
            scriviSio(c, 0x028, v);
            return;
        case 0x048:
            scriviSio(c, 0x02c, v);
            return;
        case 0x014:
        case 0x01c:
        case 0x024:
        case 0x02c:
        case 0x034:
        case 0x03c:
        case 0x044:
        case 0x04c:
        {
            uint64_t hm = nGpio > 32 ? (((1ull << (nGpio - 32)) - 1) << 32) : 0;
            uint64_t hv = ((uint64_t)v << 32) & hm;
            uint64_t &reg = off < 0x030 ? gpioOut : gpioOe;
            uint32_t tipo = (off < 0x030) ? (off - 0x014) / 8 : (off - 0x034) / 8;
            if (tipo == 0)
            {
                reg = (reg & ~hm) | hv;
            }
            else if (tipo == 1)
            {
                reg |= hv;
            }
            else if (tipo == 2)
            {
                reg &= ~hv;
            }
            else
            {
                reg ^= hv;
            }
            pinCambiato();
            return;
        }
        case 0x050:
            scriviSio(c, 0x050, v);
            return;
        case 0x054:
            if (c == 0 && fifoLancio(v))
            {
                return;
            }
            if (fifo[c ^ 1].size() >= 4)
            {
                fifoWof[c] = true;
            }
            else
            {
                fifo[c ^ 1].push_back(v);
            }
            aggiornaSio();
            return;
        case 0x180:
            campanelli[c ^ 1] |= v & 0xff;
            irqLocaleSio(c ^ 1);
            return;
        case 0x184:
            campanelli[c ^ 1] &= ~v;
            irqLocaleSio(c ^ 1);
            return;
        case 0x188:
            campanelli[c] |= v & 0xff;
            irqLocaleSio(c);
            return;
        case 0x18c:
            campanelli[c] &= ~v;
            irqLocaleSio(c);
            return;
        case 0x1a0:
            softIrq |= v & 3;
            softIrq &= ~((v >> 8) & 3);
            irqLocaleSio(0);
            irqLocaleSio(1);
            return;
        case 0x1a4:
            mtimeBase = mtimeAdesso();
            mtimeRif = tCorrente;
            mtimeCtrl = v & 0xf;
            aggiornaMtime();
            return;
        case 0x1b0:
            mtimeBase = (mtimeAdesso() & 0xffffffff00000000ull) | v;
            mtimeRif = tCorrente;
            aggiornaMtime();
            return;
        case 0x1b4:
            mtimeBase = (mtimeAdesso() & 0xffffffffull) | ((uint64_t)v << 32);
            mtimeRif = tCorrente;
            aggiornaMtime();
            return;
        case 0x1b8:
            mtimecmp[c] = (mtimecmp[c] & 0xffffffff00000000ull) | v;
            aggiornaMtime();
            return;
        case 0x1bc:
            mtimecmp[c] = (mtimecmp[c] & 0xffffffffull) | ((uint64_t)v << 32);
            aggiornaMtime();
            return;
    }
}

uint32_t Rp2040::leggi32_2350(int c, uint32_t a)
{
    if (a < dimRom)
    {
        return l32(&bootrom[a & ~3u]);
    }
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        return l32(&sram[(a - 0x20000000) & ~3u]);
    }
    if (a >= 0x10000000 && a < 0x20000000)
    {
        if (a >= 0x13ffc000 && a < 0x14000000)
        {
            return l32(&cacheXip[(a - 0x13ffc000) & ~3u]);
        }
        uint32_t fin = (a >> 24) & 0xf;
        if (fin == 0 || fin == 4 || fin == 0xc)
        {
            uint32_t o = (a & 0x00ffffff) & ~3u;
            if (o + 3 < flash.size())
            {
                return l32(&flash[o]);
            }
            return 0xffffffff;
        }
        return 0;
    }
    if (a >= 0x400e0000 && a < 0x400e0400)
    {
        return l32(&bootram[(a - 0x400e0000) & ~3u]);
    }
    if (a >= 0x50100000 && a < 0x50101000)
    {
        return l32(&dpram[(a - 0x50100000) & ~3u]);
    }
    if (a >= 0xd0000000 && a < 0xe0000000)
    {
        return leggiSio2350(c, a & 0xfff);
    }
    if (a >= 0xe0000000 && a < 0xe0100000)
    {
        return core[c]->leggiPpb(a & 0xfffff);
    }
    return leggiPeriferica2350(c, a & ~3u);
}

void Rp2040::scrivi32_2350(int c, uint32_t a, uint32_t v)
{
    if (a >= 0x20000000 && a < 0x20000000 + dimSram)
    {
        toccaRiserva(c, a);
        s32(&sram[(a - 0x20000000) & ~3u], v);
        return;
    }
    if (a >= 0x13ffc000 && a < 0x14000000)
    {
        s32(&cacheXip[(a - 0x13ffc000) & ~3u], v);
        return;
    }
    if (a < 0x20000000)
    {
        if (a >= HLE_RAM && a < HLE_RAM_FINE)
        {
            s32(&bootrom[a & ~3u], v);
        }
        return;
    }
    if (a >= 0x400e0000 && a < 0x400e0400)
    {
        s32(&bootram[(a - 0x400e0000) & ~3u], v);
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
        scriviSio2350(c, a & 0xfff, v);
        return;
    }
    if (a >= 0xe0000000 && a < 0xe0100000)
    {
        core[c]->scriviPpb(a & 0xfffff, v);
        return;
    }
    if (a < 0x40000000 || a >= 0x60000000)
    {
        return;
    }
    uint32_t base = a & ~0x3003u;
    int tipo = (int)((a >> 12) & 3);
    if (base >= 0x50110000 && base < 0x50110100)
    {
        uint32_t off = base & 0xff;
        uint32_t vecchio = usb->leggi(off);
        uint32_t nuovo = tipo == 0 ? v : (tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v));
        usb->scrivi(off, nuovo, v);
        return;
    }
    if (base >= 0x50000000 && base < 0x50001000)
    {
        uint32_t vecchio = tipo == 0 ? 0 : dma->leggi(base & 0xfff);
        uint32_t nuovo = tipo == 0 ? v : (tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v));
        dma->scrivi(base & 0xfff, nuovo, v);
        return;
    }
    if (base >= 0x50200000 && base < 0x50500000)
    {
        uint32_t off = base & 0xfff;
        int n = (int)((base >> 20) & 0xf) - 2;
        if (off == 0x168)
        {
            pio[n]->baseGpio = (nGpio > 32 && (v & 0x10)) ? 16u : 0u;
            pinCambiato();
            return;
        }
        if (off >= 0x128 && off < 0x16c)
        {
            return;
        }
        if (off >= 0x16c && off < 0x188)
        {
            off -= 0x44;
        }
        else if (off >= 0x188)
        {
            return;
        }
        uint32_t vecchio = tipo == 0 ? 0 : pio[n]->leggi(off);
        uint32_t nuovo = tipo == 0 ? v : (tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v));
        pio[n]->scrivi(off, nuovo, tipo == 0 ? v : (tipo == 3 ? v : 0));
        pinCambiato();
        return;
    }
    if (tipo == 0)
    {
        scriviPeriferica2350(c, base, v);
        return;
    }
    uint32_t vecchio = leggiPeriferica2350(c, base);
    uint32_t nuovo = tipo == 1 ? vecchio ^ v : (tipo == 2 ? vecchio | v : vecchio & ~v);
    scriviPeriferica2350(c, base, nuovo);
}

uint32_t Rp2040::leggiTimer2350(int n, uint32_t off)
{
    if (n == 0)
    {
        if (off < 0x2c)
        {
            return leggiTimer(off);
        }
        if (off >= 0x3c && off < 0x4c)
        {
            return leggiTimer(off - 8);
        }
        if (off == 0x2c)
        {
            return 6;
        }
        return 0;
    }
    uint64_t t = tempoUs();
    switch (off)
    {
        case 0x0c:
        case 0x28:
            return (uint32_t)t;
        case 0x08:
        case 0x24:
            return (uint32_t)(t >> 32);
    }
    return 0;
}

void Rp2040::scriviTimer2350(int n, uint32_t off, uint32_t v)
{
    if (n != 0)
    {
        return;
    }
    if (off < 0x2c)
    {
        scriviTimer(off, v);
    }
    else if (off >= 0x3c && off < 0x4c)
    {
        scriviTimer(off - 8, v);
    }
}

uint32_t Rp2040::leggiIo2350(uint32_t off)
{
    if (off < 0x180)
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
    if (off >= 0x200 && off < 0x220)
    {
        int k = (int)((off - 0x200) / 16);
        int meta = (off & 4) ? 1 : 0;
        uint32_t m = 0;
        for (int q = 0; q < 32; q++)
        {
            int p = meta * 32 + q;
            if (p >= nGpio)
            {
                break;
            }
            int r = p / 8;
            int sh = (p % 8) * 4;
            if ((((ioIntr[r] & ioInte[k][r]) | ioIntf[k][r]) >> sh) & 0xf)
            {
                m |= 1u << q;
            }
        }
        return m;
    }
    if (off >= 0x230 && off < 0x248)
    {
        return ioIntr[(off - 0x230) / 4];
    }
    if (off >= 0x248 && off < 0x2d8)
    {
        int c = (off >= 0x290) ? 1 : 0;
        uint32_t o = off - (c ? 0x290 : 0x248);
        int g = (int)(o / 0x18);
        int r = (int)((o % 0x18) / 4);
        if (g == 0)
        {
            return ioInte[c][r];
        }
        if (g == 1)
        {
            return ioIntf[c][r];
        }
        return (ioIntr[r] & ioInte[c][r]) | ioIntf[c][r];
    }
    return 0;
}

void Rp2040::scriviIo2350(uint32_t off, uint32_t v)
{
    if (off < 0x180)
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
    if (off >= 0x230 && off < 0x248)
    {
        int r = (int)((off - 0x230) / 4);
        ioIntr[r] &= ~(v & 0xccccccccu);
        aggiornaIoIrq();
        return;
    }
    if (off >= 0x248 && off < 0x2d8)
    {
        int c = (off >= 0x290) ? 1 : 0;
        uint32_t o = off - (c ? 0x290 : 0x248);
        int g = (int)(o / 0x18);
        int r = (int)((o % 0x18) / 4);
        if (g == 0)
        {
            ioInte[c][r] = v;
        }
        else if (g == 1)
        {
            ioIntf[c][r] = v;
        }
        aggiornaIoIrq();
    }
}

void Rp2040::azzeraPerReset(uint32_t r)
{
    if (r & (1u << 0))
    {
        adc->reset();
    }
    if (r & (1u << 2))
    {
        dma->reset();
    }
    if (r & (1u << 4))
    {
        i2c[0]->reset();
    }
    if (r & (1u << 5))
    {
        i2c[1]->reset();
    }
    if (r & (1u << 6))
    {
        for (int p = 0; p < 48; p++)
        {
            ioCtrl[p] = 0x1f;
        }
        for (int i = 0; i < 6; i++)
        {
            ioIntr[i] = 0;
            ioInte[0][i] = ioInte[1][i] = 0;
            ioIntf[0][i] = ioIntf[1][i] = 0;
        }
    }
    if (r & (1u << 9))
    {
        for (int p = 0; p < 48; p++)
        {
            padCtrl[p] = 0x116;
        }
    }
    for (int k = 0; k < 3; k++)
    {
        if (r & (1u << (11 + k)))
        {
            pio[k]->reset();
        }
    }
    if (r & (1u << 16))
    {
        pwm->reset();
    }
    if (r & (1u << 18))
    {
        spi[0]->reset();
    }
    if (r & (1u << 19))
    {
        spi[1]->reset();
    }
    if (r & (1u << 26))
    {
        uart[0]->reset();
    }
    if (r & (1u << 27))
    {
        uart[1]->reset();
    }
    if (r & (1u << 28))
    {
        usb->reset();
    }
}

uint32_t Rp2040::leggiPeriferica2350(int c, uint32_t a)
{
    uint32_t base = a & 0xffff8000u;
    uint32_t off = a & 0xfff;
    if (a >= 0x50000000)
    {
        base = a & 0xfff00000u;
        if (base == 0x50100000)
        {
            base = a & 0xffff0000u;
        }
    }
    switch (base)
    {
        case 0x40000000:
            switch (off)
            {
                case 0x00:
                    return 0x20004927;
                case 0x04:
                    return 1;
                case 0x08:
                    return 2;
                case 0x14:
                    return 0x52617469;
            }
            return 0;
        case 0x40010000:
            if (off < 0x78)
            {
                return leggiClocks(off);
            }
            if (off >= 0x8c && off < 0xac)
            {
                return leggiClocks(off - 0xc);
            }
            break;
        case 0x40018000:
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
                return ~psmFrceOff & 0x1ffffff;
            }
            break;
        case 0x40020000:
            if (off == 0)
            {
                return regResets;
            }
            if (off == 8)
            {
                return ~regResets & 0x1fffffff;
            }
            break;
        case 0x40028000:
            return leggiIo2350(off);
        case 0x40038000:
            if (off >= 4 && off < 4 + 4 * 48)
            {
                return padCtrl[(off - 4) / 4];
            }
            break;
        case 0x40048000:
            if (off == 4)
            {
                return 0x80001000u;
            }
            if (off == 0)
            {
                return xoscCtrl;
            }
            if (off == 0x10)
            {
                return 0;
            }
            break;
        case 0x40050000:
            return leggiPeriferica(c, 0x40028000 | off);
        case 0x40058000:
            return leggiPeriferica(c, 0x4002c000 | off);
        case 0x40070000:
            return uart[0]->leggi(off);
        case 0x40078000:
            return uart[1]->leggi(off);
        case 0x40080000:
            return spi[0]->leggi(off);
        case 0x40088000:
            return spi[1]->leggi(off);
        case 0x40090000:
            return i2c[0]->leggi(off);
        case 0x40098000:
            return i2c[1]->leggi(off);
        case 0x400a0000:
            return adc->leggi(off);
        case 0x400a8000:
            return pwm->leggi(off);
        case 0x400b0000:
            return leggiTimer2350(0, off);
        case 0x400b8000:
            return leggiTimer2350(1, off);
        case 0x400c8000:
            if (off == 0x08)
            {
                return 2;
            }
            break;
        case 0x40030000:
            if (off == 0x18)
            {
                return ((qmiCsr & 4) || qmiAutoCs) ? 0u : 0x200u;
            }
            break;
        case 0x400d0000:
            if (off == 0x00)
            {
                if (qmiAutoCs)
                {
                    memFlash.selezione((qmiCsr & 4) != 0);
                    qmiAutoCs = false;
                }
                return (qmiCsr & ~0x30802u) | (qmiRx.empty() ? 0x10000u : 0) | 0x800u;
            }
            if (off == 0x08)
            {
                if (qmiRx.empty())
                {
                    return 0;
                }
                uint32_t v = qmiRx.front();
                qmiRx.pop_front();
                return v;
            }
            break;
        case 0x400d8000:
            if (off < 0x2c)
            {
                return leggiPeriferica(c, 0x40058000 | off);
            }
            return 0;
        case 0x400e0000:
            if (off == 0x808)
            {
                return bootlock;
            }
            if (off >= 0x80c && off < 0x82c)
            {
                uint32_t b = 1u << ((off - 0x80c) / 4);
                if (bootlock & b)
                {
                    return 0;
                }
                bootlock |= b;
                return b;
            }
            break;
        case 0x400e8000:
            if (off == 0x1c)
            {
                return 0x80001000u;
            }
            if (off == 0x20)
            {
                return (uint32_t)(rand() & 1);
            }
            if (off == 0x0c)
            {
                return (uint32_t)rand();
            }
            break;
        case 0x400f0000:
            if (off == 0x104)
            {
                return 1;
            }
            if (off >= 0x114 && off < 0x12c)
            {
                return ((uint32_t)rand() << 16) ^ (uint32_t)rand();
            }
            if (off == 0x1b8)
            {
                return 0;
            }
            break;
        case 0x50000000:
            return dma->leggi(a & 0xfff);
        case 0x50110000:
            return usb->leggi(a & 0xff);
        case 0x50200000:
        case 0x50300000:
        case 0x50400000:
        {
            int n = (int)((base >> 20) & 0xf) - 2;
            if (off == 0x168)
            {
                return pio[n]->baseGpio;
            }
            if (off >= 0x128 && off < 0x16c)
            {
                return 0;
            }
            if (off >= 0x16c && off < 0x188)
            {
                return pio[n]->leggi(off - 0x44);
            }
            if (off >= 0x188)
            {
                return 0;
            }
            return pio[n]->leggi(off);
        }
    }
    auto it = registri.find(a);
    if (it != registri.end())
    {
        return it->second;
    }
    return 0;
}

void Rp2040::scriviPeriferica2350(int c, uint32_t a, uint32_t v)
{
    uint32_t base = a & 0xffff8000u;
    uint32_t off = a & 0xfff;
    switch (base)
    {
        case 0x40010000:
            if (off < 0x78)
            {
                scriviClocks(off, v);
                return;
            }
            if (off >= 0x8c && off < 0xac)
            {
                scriviClocks(off - 0xc, v);
                return;
            }
            break;
        case 0x40018000:
            if (off == 0)
            {
                psmFrceOn = v & 0x1ffffff;
                return;
            }
            if (off == 4)
            {
                uint32_t prima = psmFrceOff;
                psmFrceOff = v & 0x1ffffff;
                const uint32_t P1 = 1u << 24;
                if ((psmFrceOff & P1) && !(prima & P1))
                {
                    core[1]->fermo = true;
                    core1InRom = false;
                }
                if (!(psmFrceOff & P1) && (prima & P1))
                {
                    core[1]->reset(0);
                    core[1]->fermo = true;
                    core1InRom = true;
                    lancioPasso = 0;
                    fifo[0].clear();
                    fifo[1].clear();
                    aggiornaSio();
                }
                return;
            }
            break;
        case 0x40020000:
            if (off == 0)
            {
                uint32_t nuovi = v & 0x1fffffff;
                regResets = nuovi;
                azzeraPerReset(nuovi);
                pinCambiato();
                return;
            }
            break;
        case 0x40028000:
            scriviIo2350(off, v);
            return;
        case 0x40038000:
            if (off >= 4 && off < 4 + 4 * 48)
            {
                padCtrl[(off - 4) / 4] = v;
                pinCambiato();
                return;
            }
            break;
        case 0x40048000:
            if (off == 0)
            {
                xoscCtrl = v;
                return;
            }
            break;
        case 0x40050000:
            scriviPeriferica(c, 0x40028000 | off, v);
            return;
        case 0x40058000:
            scriviPeriferica(c, 0x4002c000 | off, v);
            return;
        case 0x40070000:
            uart[0]->scrivi(off, v);
            pinCambiato();
            return;
        case 0x40078000:
            uart[1]->scrivi(off, v);
            pinCambiato();
            return;
        case 0x40080000:
            spi[0]->scrivi(off, v);
            return;
        case 0x40088000:
            spi[1]->scrivi(off, v);
            return;
        case 0x40090000:
            i2c[0]->scrivi(off, v);
            return;
        case 0x40098000:
            i2c[1]->scrivi(off, v);
            return;
        case 0x400a0000:
            adc->scrivi(off, v);
            return;
        case 0x400a8000:
            pwm->scrivi(off, v);
            return;
        case 0x400b0000:
            scriviTimer2350(0, off, v);
            return;
        case 0x400b8000:
            scriviTimer2350(1, off, v);
            return;
        case 0x400d0000:
            if (off == 0x00)
            {
                bool prima = (qmiCsr & 4) != 0 || qmiAutoCs;
                qmiAutoCs = false;
                qmiCsr = v;
                bool ora = (v & 4) != 0;
                if (ora != prima)
                {
                    memFlash.selezione(ora);
                }
                return;
            }
            if (off == 0x04)
            {
                if ((qmiCsr & 0x40) && !(qmiCsr & 4) && !qmiAutoCs)
                {
                    memFlash.selezione(true);
                    qmiAutoCs = true;
                }
                uint8_t r = memFlash.trasferisci((uint8_t)v);
                if (!(v & (1u << 20)))
                {
                    if (qmiRx.size() < 4)
                    {
                        qmiRx.push_back(r);
                    }
                }
                return;
            }
            break;
        case 0x400d8000:
            if (off < 0x2c)
            {
                scriviPeriferica(c, 0x40058000 | off, v);
            }
            return;
        case 0x400e0000:
            if (off >= 0x80c && off < 0x82c)
            {
                bootlock &= ~(1u << ((off - 0x80c) / 4));
                return;
            }
            break;
    }
    registri[a] = v;
}
