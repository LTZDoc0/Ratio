#include "rp_perif.h"
#include "rp2040.h"

#include <cstdio>

I2c::I2c(Rp2040 *c, int n) : numero(n), chip(c)
{
    reset();
}

void I2c::reset()
{
    con = 0x65;
    tar = 0x55;
    sar = 0x55;
    ssHcnt = 0x28;
    ssLcnt = 0x2f;
    fsHcnt = 0x06;
    fsLcnt = 0x0d;
    intrMask = 0x8ff;
    raw = 0;
    rxTl = 0;
    txTl = 0;
    abilita = 0;
    sdaHold = 1;
    abrtSorgente = 0;
    dmaCr = 0;
    dmaTdlr = 0;
    dmaRdlr = 0;
    sdaSetup = 0x64;
    spkLen = 7;
    fifoTx.clear();
    fifoRx.clear();
    occupato = false;
    lettura = false;
    tLibero = 0;
    tProssimo = INT64_MAX;
    cursore = 0;
}

int I2c::pinSda() const
{
    for (int p = 0; p < chip->nGpio; p += 2)
    {
        if (chip->funzionePin(p) == 3 && ((p >> 1) & 1) == numero)
        {
            return p;
        }
    }
    return -1;
}

int I2c::pinScl() const
{
    for (int p = 1; p < chip->nGpio; p += 2)
    {
        if (chip->funzionePin(p) == 3 && ((p >> 1) & 1) == numero)
        {
            return p;
        }
    }
    return -1;
}

double I2c::periodoNs() const
{
    int velocita = (int)((con >> 1) & 3);
    uint32_t h = velocita == 1 ? ssHcnt : fsHcnt;
    uint32_t l = velocita == 1 ? ssLcnt : fsLcnt;
    double f = chip->clkSys();
    if (f <= 0)
    {
        f = 125e6;
    }
    double ns = (double)(h + l + spkLen + 8) * 1e9 / f;
    if (ns < 100)
    {
        ns = 100;
    }
    return ns;
}

void I2c::aggiornaIrq()
{
    uint32_t r = raw & ~(0x14u | 0x04u);
    bool libero = fifoTx.empty() && (!(con & 0x100) || chip->ora() >= tLibero) && tProssimo == INT64_MAX;
    if ((int)fifoTx.size() <= (int)txTl && (libero || !(con & 0x100)) && (abilita & 1))
    {
        r |= 0x10;
    }
    if ((int)fifoRx.size() > (int)rxTl)
    {
        r |= 0x04;
    }
    raw = (raw & ~0x14u) | (r & 0x14u);
    chip->impostaIrq(numero == 0 ? IRQ_I2C0 : IRQ_I2C1, (raw & intrMask) != 0);
}

bool I2c::dreqTx() const
{
    return (abilita & 1) && fifoTx.size() < 16 && (dmaCr & 2);
}

bool I2c::dreqRx() const
{
    return !fifoRx.empty() && (dmaCr & 1);
}

uint32_t I2c::leggi(uint32_t off)
{
    aggiornaIrq();
    switch (off)
    {
        case 0x00:
            return con;
        case 0x04:
            return tar;
        case 0x08:
            return sar;
        case 0x10:
        {
            if (fifoRx.empty())
            {
                raw |= 0x01;
                aggiornaIrq();
                return 0;
            }
            uint8_t v = fifoRx.front();
            fifoRx.pop_front();
            aggiornaIrq();
            return v;
        }
        case 0x14:
            return ssHcnt;
        case 0x18:
            return ssLcnt;
        case 0x1c:
            return fsHcnt;
        case 0x20:
            return fsLcnt;
        case 0x2c:
            return raw & intrMask;
        case 0x30:
            return intrMask;
        case 0x34:
            return raw;
        case 0x38:
            return rxTl;
        case 0x3c:
            return txTl;
        case 0x40:
        {
            uint32_t v = (raw & intrMask) ? 1 : 0;
            raw &= 0x14;
            abrtSorgente = 0;
            aggiornaIrq();
            return v;
        }
        case 0x44:
        case 0x48:
        case 0x4c:
        case 0x50:
        case 0x54:
        case 0x58:
        case 0x5c:
        case 0x60:
        case 0x64:
        case 0x68:
        case 0xa8:
        {
            static const int bitPer[] = {0, 1, 3, 5, 6, 7, 8, 9, 10, 11};
            int k = (int)((off - 0x44) / 4);
            int b = off == 0xa8 ? 12 : bitPer[k];
            uint32_t v = (raw >> b) & 1;
            raw &= ~(1u << b);
            if (b == 6)
            {
                abrtSorgente = 0;
            }
            aggiornaIrq();
            return v;
        }
        case 0x6c:
            return abilita;
        case 0x70:
        {
            uint32_t v = 0;
            bool att = occupato || tProssimo != INT64_MAX || chip->ora() < tLibero;
            if (att)
            {
                v |= 0x01 | 0x20;
            }
            if (fifoTx.size() < 16)
            {
                v |= 0x02;
            }
            if (fifoTx.empty())
            {
                v |= 0x04;
            }
            if (!fifoRx.empty())
            {
                v |= 0x08;
            }
            if (fifoRx.size() >= 16)
            {
                v |= 0x10;
            }
            return v;
        }
        case 0x74:
            return (uint32_t)fifoTx.size();
        case 0x78:
            return (uint32_t)fifoRx.size();
        case 0x7c:
            return sdaHold;
        case 0x80:
            return abrtSorgente;
        case 0x88:
            return dmaCr;
        case 0x8c:
            return dmaTdlr;
        case 0x90:
            return dmaRdlr;
        case 0x94:
            return sdaSetup;
        case 0x98:
            return 1;
        case 0x9c:
            return abilita & 1;
        case 0xa0:
            return spkLen;
        case 0xf4:
            return 0x00ffff6e;
        case 0xf8:
            return 0x3230312a;
        case 0xfc:
            return 0x44570140;
    }
    return 0;
}

void I2c::scrivi(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x00:
            con = v & 0x7ff;
            break;
        case 0x04:
            tar = v & 0xfff;
            break;
        case 0x08:
            sar = v & 0x3ff;
            break;
        case 0x10:
            if (!(abilita & 1) || abrtSorgente)
            {
                if (abrtSorgente)
                {
                    abrtSorgente += 1u << 23;
                }
                break;
            }
            if (fifoTx.size() < 16)
            {
                fifoTx.push_back((uint16_t)(v & 0x7ff));
            }
            else
            {
                raw |= 0x08;
            }
            pianifica();
            break;
        case 0x14:
            ssHcnt = v & 0xffff;
            break;
        case 0x18:
            ssLcnt = v & 0xffff;
            break;
        case 0x1c:
            fsHcnt = v & 0xffff;
            break;
        case 0x20:
            fsLcnt = v & 0xffff;
            break;
        case 0x30:
            intrMask = v & 0x1fff;
            break;
        case 0x38:
            rxTl = v & 0xff;
            break;
        case 0x3c:
            txTl = v & 0xff;
            break;
        case 0x6c:
        {
            uint32_t prima = abilita;
            abilita = v & 7;
            if ((v & 2) && (prima & 1))
            {
                int n = (int)fifoTx.size();
                fifoTx.clear();
                abrtSorgente = (1u << 16) | ((uint32_t)n << 23);
                raw |= 0x40;
                abilita &= ~2u;
            }
            if (!(abilita & 1))
            {
                fifoTx.clear();
                fifoRx.clear();
                tProssimo = INT64_MAX;
                if (occupato)
                {
                    occupato = false;
                    chip->est()->i2cStop(numero);
                }
            }
            if ((abilita & 1) != (prima & 1))
            {
                chip->aggiornaPin(chip->ora());
            }
            pianifica();
            break;
        }
        case 0x7c:
            sdaHold = v;
            break;
        case 0x88:
            dmaCr = v & 3;
            break;
        case 0x8c:
            dmaTdlr = v & 0xf;
            break;
        case 0x90:
            dmaRdlr = v & 0xf;
            break;
        case 0x94:
            sdaSetup = v & 0xff;
            break;
        case 0xa0:
            spkLen = v & 0xff;
            break;
    }
    aggiornaIrq();
}

void I2c::pianifica()
{
    if (tProssimo != INT64_MAX || fifoTx.empty() || !(abilita & 1) || abrtSorgente)
    {
        return;
    }
    int64_t t = chip->ora();
    if (t < tLibero)
    {
        t = tLibero;
    }
    uint16_t cmd = fifoTx.front();
    bool rd = (cmd & 0x100) != 0;
    double T = periodoNs();
    double dur = 9 * T;
    if (!occupato || (cmd & 0x400) || rd != lettura)
    {
        dur += 10 * T;
    }
    if (cmd & 0x200)
    {
        dur += T;
    }
    cursore = t;
    tProssimo = t + (int64_t)dur;
}

void I2c::ondaBit(int64_t &t, double T, int b)
{
    int sda = pinSda();
    int scl = pinScl();
    if (sda >= 0)
    {
        chip->onda(sda, t, b);
    }
    if (scl >= 0)
    {
        chip->onda(scl, t + (int64_t)(T / 4), 1);
        chip->onda(scl, t + (int64_t)(3 * T / 4), 0);
    }
    t += (int64_t)T;
}

void I2c::ondaByte(uint8_t v, int ack, const char *testo)
{
    double T = periodoNs();
    int64_t t0 = cursore;
    for (int k = 7; k >= 0; k--)
    {
        ondaBit(cursore, T, (v >> k) & 1);
    }
    ondaBit(cursore, T, ack ? 0 : 1);
    int sda = pinSda();
    if (sda >= 0)
    {
        chip->nota(sda, t0, cursore, testo);
    }
}

void I2c::ondaStart(bool ripeti)
{
    double T = periodoNs();
    int sda = pinSda();
    int scl = pinScl();
    int64_t t = cursore;
    if (ripeti)
    {
        if (sda >= 0)
        {
            chip->onda(sda, t, 1);
        }
        if (scl >= 0)
        {
            chip->onda(scl, t + (int64_t)(T / 4), 1);
        }
        if (sda >= 0)
        {
            chip->onda(sda, t + (int64_t)(T / 2), 0);
        }
        if (scl >= 0)
        {
            chip->onda(scl, t + (int64_t)(3 * T / 4), 0);
        }
        cursore = t + (int64_t)T;
    }
    else
    {
        if (sda >= 0)
        {
            chip->onda(sda, t, 1);
            chip->onda(sda, t + (int64_t)(T / 4), 0);
        }
        if (scl >= 0)
        {
            chip->onda(scl, t, 1);
            chip->onda(scl, t + (int64_t)(T / 2), 0);
        }
        cursore = t + (int64_t)(3 * T / 4);
    }
}

void I2c::ondaStop()
{
    double T = periodoNs();
    int sda = pinSda();
    int scl = pinScl();
    if (sda >= 0)
    {
        chip->onda(sda, cursore, 0);
    }
    if (scl >= 0)
    {
        chip->onda(scl, cursore + (int64_t)(T / 4), 1);
    }
    if (sda >= 0)
    {
        chip->onda(sda, cursore + (int64_t)(T / 2), 1);
    }
    cursore += (int64_t)T;
}

void I2c::eseguiComando()
{
    Esterno *e = chip->est();
    tProssimo = INT64_MAX;
    if (fifoTx.empty())
    {
        return;
    }
    uint16_t cmd = fifoTx.front();
    fifoTx.pop_front();
    bool rd = (cmd & 0x100) != 0;
    bool stop = (cmd & 0x200) != 0;
    char s[24];
    int ind7 = (int)(tar & 0x7f);
    bool abort = false;
    if (!occupato || (cmd & 0x400) || rd != lettura)
    {
        ondaStart(occupato);
        if (!occupato)
        {
            raw |= 0x400 | 0x100;
        }
        else
        {
            raw |= 0x1000;
        }
        occupato = true;
        lettura = rd;
        int ack = e->i2cStart(numero, ind7, rd ? 1 : 0);
        std::snprintf(s, sizeof(s), "0x%02X %c%s", ind7, rd ? 'R' : 'W', ack ? "" : " NACK");
        ondaByte((uint8_t)((ind7 << 1) | (rd ? 1 : 0)), ack, s);
        if (!ack)
        {
            abrtSorgente = 1u;
            abort = true;
        }
    }
    if (!abort)
    {
        if (rd)
        {
            int ackm = stop ? 0 : 1;
            int v = e->i2cLeggi(numero, ackm) & 0xff;
            std::snprintf(s, sizeof(s), "0x%02X%s", v, ackm ? "" : " NACK");
            ondaByte((uint8_t)v, ackm, s);
            if (fifoRx.size() < 16)
            {
                fifoRx.push_back((uint8_t)v);
            }
            else
            {
                raw |= 0x02;
            }
        }
        else
        {
            uint8_t v = (uint8_t)cmd;
            int ack = e->i2cScrivi(numero, v);
            std::snprintf(s, sizeof(s), "0x%02X%s", v, ack ? "" : " NACK");
            ondaByte(v, ack, s);
            if (!ack)
            {
                abrtSorgente = 1u << 3;
                abort = true;
            }
        }
    }
    if (abort)
    {
        int n = (int)fifoTx.size();
        fifoTx.clear();
        abrtSorgente |= (uint32_t)n << 23;
        raw |= 0x40;
        stop = true;
    }
    if (stop)
    {
        ondaStop();
        e->i2cStop(numero);
        occupato = false;
        raw |= 0x200;
    }
    tLibero = cursore > chip->ora() ? cursore : chip->ora();
    aggiornaIrq();
    pianifica();
}

int64_t I2c::prossimo() const
{
    return tProssimo;
}

void I2c::aggiorna(int64_t ns)
{
    for (int k = 0; k < 32 && ns >= tProssimo; k++)
    {
        eseguiComando();
    }
    if (con & 0x100)
    {
        aggiornaIrq();
    }
}

Spi::Spi(Rp2040 *c, int n) : numero(n), chip(c)
{
    reset();
}

void Spi::reset()
{
    cr0 = 0;
    cr1 = 0;
    cpsr = 0;
    imsc = 0;
    ris = 0;
    dmacr = 0;
    fifoTx.clear();
    fifoRx.clear();
    occupato = false;
    tFine = INT64_MAX;
    tLibero = 0;
}

double Spi::nsBit() const
{
    double f = chip->clkPeri();
    if (f <= 0)
    {
        f = 125e6;
    }
    double d = (double)(cpsr & 0xfe) * (double)(((cr0 >> 8) & 0xff) + 1);
    if (d < 2)
    {
        d = 2;
    }
    return d * 1e9 / f;
}

void Spi::aggiornaIrq()
{
    ris &= ~0x0cu;
    if (fifoRx.size() >= 4)
    {
        ris |= 0x04;
    }
    if (fifoTx.size() <= 4)
    {
        ris |= 0x08;
    }
    chip->impostaIrq(numero == 0 ? IRQ_SPI0 : IRQ_SPI1, (ris & imsc) != 0);
}

bool Spi::dreqTx() const
{
    return (dmacr & 2) && fifoTx.size() < 8;
}

bool Spi::dreqRx() const
{
    return (dmacr & 1) && !fifoRx.empty();
}

int Spi::pinRuolo(int ruolo) const
{
    for (int p = 0; p < chip->nGpio; p++)
    {
        if (chip->funzionePin(p) == 1 && ((p >> 3) & 1) == numero && (p & 3) == ruolo)
        {
            return p;
        }
    }
    return -1;
}

uint32_t Spi::leggi(uint32_t off)
{
    switch (off)
    {
        case 0x00:
            return cr0;
        case 0x04:
            return cr1;
        case 0x08:
        {
            if (fifoRx.empty())
            {
                return 0;
            }
            uint16_t v = fifoRx.front();
            fifoRx.pop_front();
            aggiornaIrq();
            return v;
        }
        case 0x0c:
        {
            uint32_t v = 0;
            if (fifoTx.empty())
            {
                v |= 1;
            }
            if (fifoTx.size() < 8)
            {
                v |= 2;
            }
            if (!fifoRx.empty())
            {
                v |= 4;
            }
            if (fifoRx.size() >= 8)
            {
                v |= 8;
            }
            if (occupato || !fifoTx.empty())
            {
                v |= 16;
            }
            return v;
        }
        case 0x10:
            return cpsr;
        case 0x14:
            return imsc;
        case 0x18:
            return ris;
        case 0x1c:
            return ris & imsc;
        case 0x24:
            return dmacr;
        case 0xfe0:
            return 0x22;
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

void Spi::scrivi(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x00:
            cr0 = v & 0xffff;
            chip->aggiornaPin(chip->ora());
            break;
        case 0x04:
        {
            uint32_t prima = cr1;
            cr1 = v & 0xf;
            if ((prima ^ cr1) & 2)
            {
                chip->aggiornaPin(chip->ora());
            }
            if ((cr1 & 2) && !occupato && !fifoTx.empty())
            {
                avvia(chip->ora());
            }
            break;
        }
        case 0x08:
            if (fifoTx.size() < 8)
            {
                fifoTx.push_back((uint16_t)v);
            }
            if ((cr1 & 2) && !occupato)
            {
                avvia(chip->ora());
            }
            break;
        case 0x10:
            cpsr = v & 0xff;
            break;
        case 0x14:
            imsc = v & 0xf;
            break;
        case 0x20:
            ris &= ~(v & 3);
            break;
        case 0x24:
            dmacr = v & 3;
            break;
    }
    aggiornaIrq();
}

void Spi::avvia(int64_t t)
{
    if (fifoTx.empty())
    {
        occupato = false;
        tFine = INT64_MAX;
        return;
    }
    if (t < tLibero)
    {
        t = tLibero;
    }
    inCorso = fifoTx.front();
    fifoTx.pop_front();
    occupato = true;
    int bit = (int)(cr0 & 0xf) + 1;
    tFine = t + (int64_t)(nsBit() * bit);
    aggiornaIrq();
}

void Spi::ondaFrame(int64_t t, uint16_t mosi, uint16_t miso, int bit)
{
    int sck = pinRuolo(2);
    int tx = pinRuolo(3);
    int rx = pinRuolo(0);
    double T = nsBit();
    int cp = cpol();
    int ph = (cr0 >> 7) & 1;
    int64_t t0 = t;
    for (int k = bit - 1; k >= 0; k--)
    {
        int bo = (mosi >> k) & 1;
        int bi = (miso >> k) & 1;
        if (ph == 0)
        {
            if (tx >= 0)
            {
                chip->onda(tx, t, bo);
            }
            if (rx >= 0)
            {
                chip->onda(rx, t, bi);
            }
            if (sck >= 0)
            {
                chip->onda(sck, t + (int64_t)(T / 2), !cp);
                chip->onda(sck, t + (int64_t)T, cp);
            }
        }
        else
        {
            if (sck >= 0)
            {
                chip->onda(sck, t, !cp);
                chip->onda(sck, t + (int64_t)(T / 2), cp);
            }
            if (tx >= 0)
            {
                chip->onda(tx, t, bo);
            }
            if (rx >= 0)
            {
                chip->onda(rx, t, bi);
            }
        }
        t += (int64_t)T;
    }
    char s[24];
    if (tx >= 0)
    {
        std::snprintf(s, sizeof(s), bit > 8 ? "0x%04X" : "0x%02X", mosi);
        chip->nota(tx, t0, t, s);
    }
    if (rx >= 0)
    {
        std::snprintf(s, sizeof(s), bit > 8 ? "0x%04X" : "0x%02X", miso);
        chip->nota(rx, t0, t, s);
    }
}

int64_t Spi::prossimo() const
{
    return tFine;
}

void Spi::aggiorna(int64_t ns)
{
    for (int g = 0; g < 64 && occupato && ns >= tFine; g++)
    {
        int bit = (int)(cr0 & 0xf) + 1;
        uint16_t miso;
        if (cr1 & 1)
        {
            miso = inCorso;
        }
        else if (bit > 8)
        {
            int a = chip->est()->spiByte(numero, (uint8_t)(inCorso >> 8));
            int b = chip->est()->spiByte(numero, (uint8_t)inCorso);
            miso = (uint16_t)((((a < 0 ? 0xff : a) & 0xff) << 8) | ((b < 0 ? 0xff : b) & 0xff));
        }
        else
        {
            int a = chip->est()->spiByte(numero, (uint8_t)inCorso);
            miso = (uint16_t)(a < 0 ? 0xff : a);
        }
        miso &= (uint16_t)((1u << bit) - 1);
        int64_t inizio = tFine - (int64_t)(nsBit() * bit);
        ondaFrame(inizio, inCorso, miso, bit);
        if (fifoRx.size() < 8)
        {
            fifoRx.push_back(miso);
        }
        else
        {
            ris |= 1;
        }
        tLibero = tFine;
        occupato = false;
        int64_t t = tFine;
        tFine = INT64_MAX;
        if (!fifoTx.empty())
        {
            avvia(t);
        }
        aggiornaIrq();
    }
}

Pwm::Pwm(Rp2040 *c) : chip(c)
{
    nSlice = c->modello == 2350 ? 12 : 8;
    gb = (uint32_t)nSlice * 0x14;
    reset();
}

void Pwm::reset()
{
    for (int s = 0; s < nSlice; s++)
    {
        csr[s] = 0;
        div[s] = 0x10;
        cc[s] = 0;
        top[s] = 0xffff;
        t0[s] = 0;
        ctrBase[s] = 0;
        prossimoBordo[s] = INT64_MAX;
        uscita[s][0] = 0;
        uscita[s][1] = 0;
        dreqPendente[s] = 0;
    }
    intr = 0;
    inte = 0;
    intf = 0;
}

double Pwm::nsTick(int s) const
{
    double d = (double)((div[s] >> 4) & 0xff) + (double)(div[s] & 0xf) / 16.0;
    if (((div[s] >> 4) & 0xff) == 0)
    {
        d += 256.0;
    }
    double f = chip->clkSys();
    if (f <= 0)
    {
        f = 125e6;
    }
    return d * 1e9 / f;
}

int64_t Pwm::periodoTick(int s) const
{
    int64_t p = (int64_t)top[s] + 1;
    if (csr[s] & 2)
    {
        p *= 2;
    }
    return p;
}

uint32_t Pwm::contatore(int s, int64_t t) const
{
    if (!(csr[s] & 1) || ((csr[s] >> 4) & 3) != 0)
    {
        return ctrBase[s];
    }
    int64_t passi = (int64_t)((double)(t - t0[s]) / nsTick(s));
    int64_t per = periodoTick(s);
    int64_t pos = (passi + (int64_t)ctrBase[s]) % per;
    if (csr[s] & 2)
    {
        int64_t mezzo = (int64_t)top[s] + 1;
        if (pos >= mezzo)
        {
            pos = per - 1 - pos;
        }
    }
    return (uint32_t)pos;
}

void Pwm::ribasa(int s, int64_t t)
{
    ctrBase[s] = contatore(s, t);
    t0[s] = t;
}

void Pwm::livelliA(int s, uint32_t ctr, bool discesa, int &a, int &b) const
{
    (void)discesa;
    uint32_t ca = cc[s] & 0xffff;
    uint32_t cb = cc[s] >> 16;
    a = ctr < ca ? 1 : 0;
    b = ctr < cb ? 1 : 0;
    if (csr[s] & 4)
    {
        a ^= 1;
    }
    if (csr[s] & 8)
    {
        b ^= 1;
    }
}

void Pwm::calcolaProssimo(int s, int64_t t)
{
    prossimoBordo[s] = INT64_MAX;
    if (!(csr[s] & 1) || ((csr[s] >> 4) & 3) != 0)
    {
        return;
    }
    bool serve = (inte >> s) & 1;
    if (chip->pwmUsato(s))
    {
        serve = true;
    }
    if (dreqPendente[s] >= 0 && chip->dmaUsaPwm(s))
    {
        serve = true;
    }
    if (!serve)
    {
        return;
    }
    double tick = nsTick(s);
    int64_t passi = (int64_t)((double)(t - t0[s]) / tick);
    int64_t per = periodoTick(s);
    int64_t pos = (passi + (int64_t)ctrBase[s]) % per;
    int64_t candidati[4];
    int nc = 0;
    int64_t ca = (int64_t)(cc[s] & 0xffff);
    int64_t cb = (int64_t)(cc[s] >> 16);
    int64_t topp = (int64_t)top[s] + 1;
    if (csr[s] & 2)
    {
        candidati[nc++] = ca;
        candidati[nc++] = cb;
        candidati[nc++] = per - ca;
        candidati[nc++] = per - cb;
    }
    else
    {
        candidati[nc++] = ca;
        candidati[nc++] = cb;
    }
    int64_t meglio = per - pos;
    for (int k = 0; k < nc; k++)
    {
        int64_t c = candidati[k];
        if (c > pos && c < per && c - pos < meglio)
        {
            meglio = c - pos;
        }
    }
    (void)topp;
    int64_t base = passi + (meglio);
    prossimoBordo[s] = t0[s] + (int64_t)((double)base * tick) + 1;
    if (prossimoBordo[s] <= t)
    {
        prossimoBordo[s] = t + 1;
    }
}

void Pwm::aggiornaIrq()
{
    chip->impostaIrq(IRQ_PWM, ((intr & inte) | intf) != 0);
}

bool Pwm::dreq(int s)
{
    if (dreqPendente[s] > 0)
    {
        dreqPendente[s]--;
        return true;
    }
    return false;
}

void Pwm::sincronizza()
{
    int64_t t = chip->ora();
    for (int s = 0; s < nSlice; s++)
    {
        calcolaProssimo(s, t);
    }
}

uint32_t Pwm::leggi(uint32_t off)
{
    if (off < gb)
    {
        int s = (int)(off / 0x14);
        int r = (int)(off % 0x14);
        switch (r)
        {
            case 0x00:
                return csr[s];
            case 0x04:
                return div[s];
            case 0x08:
                return contatore(s, chip->ora());
            case 0x0c:
                return cc[s];
            case 0x10:
                return top[s];
        }
        return 0;
    }
    switch (off - gb)
    {
        case 0x00:
        {
            uint32_t v = 0;
            for (int s = 0; s < nSlice; s++)
            {
                v |= (csr[s] & 1) << s;
            }
            return v;
        }
        case 0x04:
            return intr;
        case 0x08:
            return inte;
        case 0x0c:
            return intf;
        case 0x10:
            return (intr & inte) | intf;
    }
    return 0;
}

void Pwm::scrivi(uint32_t off, uint32_t v)
{
    int64_t t = chip->ora();
    if (off < gb)
    {
        int s = (int)(off / 0x14);
        int r = (int)(off % 0x14);
        ribasa(s, t);
        switch (r)
        {
            case 0x00:
                csr[s] = v & 0x3f;
                break;
            case 0x04:
                div[s] = v & 0xfff;
                break;
            case 0x08:
                ctrBase[s] = v & 0xffff;
                break;
            case 0x0c:
                cc[s] = v;
                break;
            case 0x10:
                top[s] = v & 0xffff;
                break;
        }
        int a;
        int b;
        livelliA(s, contatore(s, t), false, a, b);
        if (!(csr[s] & 1))
        {
            a = (csr[s] & 4) ? 1 : 0;
            b = (csr[s] & 8) ? 1 : 0;
            if (cc[s] & 0xffff)
            {
                a = uscita[s][0];
            }
            if (cc[s] >> 16)
            {
                b = uscita[s][1];
            }
        }
        if (a != uscita[s][0] || b != uscita[s][1])
        {
            uscita[s][0] = a;
            uscita[s][1] = b;
            chip->aggiornaPin(t);
        }
        calcolaProssimo(s, t);
        return;
    }
    switch (off - gb)
    {
        case 0x00:
            for (int s = 0; s < nSlice; s++)
            {
                ribasa(s, t);
                csr[s] = (csr[s] & ~1u) | ((v >> s) & 1);
                calcolaProssimo(s, t);
            }
            break;
        case 0x04:
            intr &= ~v;
            break;
        case 0x08:
            inte = v & ((1u << nSlice) - 1);
            for (int s = 0; s < nSlice; s++)
            {
                calcolaProssimo(s, t);
            }
            break;
        case 0x0c:
            intf = v & ((1u << nSlice) - 1);
            break;
    }
    aggiornaIrq();
}

int64_t Pwm::prossimo() const
{
    int64_t m = INT64_MAX;
    for (int s = 0; s < nSlice; s++)
    {
        if (prossimoBordo[s] < m)
        {
            m = prossimoBordo[s];
        }
    }
    return m;
}

void Pwm::aggiorna(int64_t ns)
{
    for (int s = 0; s < nSlice; s++)
    {
        for (int g = 0; g < 100000 && prossimoBordo[s] <= ns; g++)
        {
            int64_t t = prossimoBordo[s];
            double tick = nsTick(s);
            int64_t passi = (int64_t)((double)(t - t0[s]) / tick);
            int64_t per = periodoTick(s);
            int64_t pos = (passi + (int64_t)ctrBase[s]) % per;
            if (pos == 0)
            {
                intr |= 1u << s;
                if (dreqPendente[s] < 64)
                {
                    dreqPendente[s]++;
                }
                aggiornaIrq();
            }
            int a;
            int b;
            livelliA(s, contatore(s, t), false, a, b);
            if (a != uscita[s][0] || b != uscita[s][1])
            {
                uscita[s][0] = a;
                uscita[s][1] = b;
                chip->aggiornaPin(t);
            }
            calcolaProssimo(s, t);
            if (prossimoBordo[s] <= t)
            {
                break;
            }
        }
    }
}

Adc::Adc(Rp2040 *c) : chip(c)
{
    nCanali = c->nGpio > 30 ? 9 : 5;
    reset();
}

void Adc::reset()
{
    cs = 0;
    risultato = 0;
    fcs = 0;
    divisore = 0;
    inte = 0;
    intf = 0;
    fifo.clear();
    tFine = INT64_MAX;
    sovraccarico = false;
    sottoflusso = false;
    for (int k = 0; k < 9; k++)
    {
        mvCanale[k] = -1;
    }
    mvCanale[nCanali - 1] = 706;
}

uint32_t Adc::intr() const
{
    int soglia = (int)((fcs >> 24) & 0xf);
    if (soglia < 1)
    {
        soglia = 1;
    }
    return (int)fifo.size() >= soglia ? 1u : 0u;
}

void Adc::aggiornaIrq()
{
    chip->impostaIrq(IRQ_ADC, ((intr() & inte) | intf) != 0);
}

bool Adc::dreq() const
{
    return (fcs & 8) && !fifo.empty();
}

void Adc::avvia(int64_t t)
{
    double f = 48e6;
    double cicli = 96;
    if ((cs & 8) && divisore)
    {
        double d = 1.0 + (double)((divisore >> 8) & 0xffff) + (double)(divisore & 0xff) / 256.0;
        if (d > cicli)
        {
            cicli = d;
        }
    }
    tFine = t + (int64_t)(cicli * 1e9 / f);
    cs &= ~0x100u;
}

uint32_t Adc::leggi(uint32_t off)
{
    switch (off)
    {
        case 0x00:
            return cs;
        case 0x04:
            return risultato;
        case 0x08:
        {
            uint32_t v = fcs & 0x0f00000fu;
            if (fifo.empty())
            {
                v |= 0x100;
            }
            if (fifo.size() >= 4)
            {
                v |= 0x200;
            }
            if (sottoflusso)
            {
                v |= 0x400;
            }
            if (sovraccarico)
            {
                v |= 0x800;
            }
            v |= (uint32_t)(fifo.size() & 0xf) << 16;
            return v;
        }
        case 0x0c:
        {
            if (fifo.empty())
            {
                sottoflusso = true;
                return 0;
            }
            uint32_t v = fifo.front();
            fifo.pop_front();
            aggiornaIrq();
            return v;
        }
        case 0x10:
            return divisore;
        case 0x14:
            return intr();
        case 0x18:
            return inte;
        case 0x1c:
            return intf;
        case 0x20:
            return (intr() & inte) | intf;
    }
    return 0;
}

void Adc::scrivi(uint32_t off, uint32_t v)
{
    switch (off)
    {
        case 0x00:
            cs = (v & (chip->modello == 2350 ? 0x01fff00fu : 0x001f700fu)) | (cs & 0x100u);
            if (!(cs & 1))
            {
                cs &= ~0x100u;
                tFine = INT64_MAX;
            }
            else if (tFine == INT64_MAX)
            {
                cs |= 0x100;
            }
            if ((cs & 1) && (cs & 4))
            {
                cs &= ~4u;
                avvia(chip->ora());
            }
            if ((cs & 1) && (cs & 8) && tFine == INT64_MAX)
            {
                avvia(chip->ora());
            }
            break;
        case 0x08:
            fcs = v & 0x0f00000fu;
            if (v & 0x400)
            {
                sottoflusso = false;
            }
            if (v & 0x800)
            {
                sovraccarico = false;
            }
            break;
        case 0x10:
            divisore = v & 0xffffff;
            break;
        case 0x18:
            inte = v & 1;
            break;
        case 0x1c:
            intf = v & 1;
            break;
    }
    aggiornaIrq();
}

int64_t Adc::prossimo() const
{
    return tFine;
}

void Adc::aggiorna(int64_t ns)
{
    for (int g = 0; g < 64 && ns >= tFine; g++)
    {
        int canale = (int)((cs >> 12) & (chip->modello == 2350 ? 0xf : 7));
        int mv;
        if (canale == nCanali - 1)
        {
            mv = mvCanale[nCanali - 1];
        }
        else if (canale < nCanali - 1)
        {
            mv = chip->est()->adcMv(canale);
            if (mvCanale[canale] >= 0)
            {
                mv = mvCanale[canale];
            }
        }
        else
        {
            mv = 0;
        }
        if (mv < 0)
        {
            mv = 0;
        }
        int v = (int)((double)mv * 4096.0 / 3300.0 + 0.5);
        if (v > 4095)
        {
            v = 4095;
        }
        risultato = (uint32_t)v;
        cs |= 0x100;
        if (fcs & 1)
        {
            uint32_t d = (fcs & 2) ? (risultato >> 4) : risultato;
            if (fifo.size() < 4)
            {
                fifo.push_back((uint16_t)d);
            }
            else
            {
                sovraccarico = true;
            }
        }
        uint32_t rr = (cs >> 16) & ((1u << nCanali) - 1);
        if (rr)
        {
            int c = canale;
            for (int k = 0; k < nCanali; k++)
            {
                c = (c + 1) % nCanali;
                if ((rr >> c) & 1)
                {
                    break;
                }
            }
            cs = (cs & ~0xf000u) | ((uint32_t)c << 12);
        }
        int64_t t = tFine;
        tFine = INT64_MAX;
        if ((cs & 1) && (cs & 8))
        {
            avvia(t);
        }
        aggiornaIrq();
    }
}

I2cBitBang::I2cBitBang(Rp2040 *c, int b) : bus(b), chip(c)
{
    reset();
}

void I2cBitBang::reset()
{
    stato = BB_LIBERO;
    prevSda = 1;
    prevScl = 1;
    nbit = 0;
    byte = 0;
    attivo = false;
}

void I2cBitBang::guida(int64_t t, int livello)
{
    if (sda < 0)
    {
        return;
    }
    if (chip->pinBb[sda] == livello)
    {
        return;
    }
    chip->pinBb[sda] = (uint8_t)livello;
    chip->est()->guidaEsterna(sda, t, livello);
}

void I2cBitBang::controlla(int64_t t)
{
    if (sda < 0 || scl < 0)
    {
        return;
    }
    if (chip->funzionePin(sda) == 3 && chip->funzionePin(scl) == 3 && chip->i2c[bus]->attivo())
    {
        prevSda = chip->livelloIngresso(sda);
        prevScl = chip->livelloIngresso(scl);
        return;
    }
    int d = chip->livelloIngresso(sda);
    int c = chip->livelloIngresso(scl);
    if (d == prevSda && c == prevScl)
    {
        return;
    }
    Esterno *e = chip->est();
    char s[24];
    if (c == 1 && prevScl == 1 && d != prevSda)
    {
        prevSda = d;
        if (d == 0)
        {
            stato = BB_BYTE;
            nbit = 0;
            byte = 0;
            indirizzo = true;
            tByte = t;
            guida(t, 2);
        }
        else
        {
            if (attivo)
            {
                e->i2cStop(bus);
            }
            attivo = false;
            stato = BB_LIBERO;
            guida(t, 2);
        }
        return;
    }
    if (c == 1 && prevScl == 0)
    {
        prevScl = 1;
        prevSda = d;
        if (stato == BB_BYTE)
        {
            byte = (uint8_t)((byte << 1) | (d & 1));
            nbit++;
        }
        else if (stato == BB_ACK_MASTER)
        {
            masterAck = d == 0;
        }
        return;
    }
    if (c == 0 && prevScl == 1)
    {
        prevScl = 0;
        prevSda = d;
        if (stato == BB_BYTE && nbit == 8)
        {
            if (indirizzo)
            {
                lettura = (byte & 1) != 0;
                ack = e->i2cStart(bus, byte >> 1, lettura ? 1 : 0) != 0;
                attivo = ack;
                std::snprintf(s, sizeof(s), "0x%02X %c%s", byte >> 1, lettura ? 'R' : 'W', ack ? "" : " NACK");
            }
            else
            {
                ack = attivo && e->i2cScrivi(bus, byte) != 0;
                std::snprintf(s, sizeof(s), "0x%02X%s", byte, ack ? "" : " NACK");
            }
            e->nota(sda, tByte, t, s);
            stato = BB_ACK_SLAVE;
            guida(t, ack ? 0 : 2);
            return;
        }
        if (stato == BB_ACK_SLAVE)
        {
            guida(t, 2);
            if (!ack)
            {
                stato = BB_ATTESA;
                return;
            }
            if (indirizzo && lettura)
            {
                indirizzo = false;
                byte = (uint8_t)e->i2cLeggi(bus, 1);
                nbit = 0;
                tByte = t;
                stato = BB_DATI_R;
                guida(t, (byte & 0x80) ? 2 : 0);
                return;
            }
            indirizzo = false;
            stato = BB_BYTE;
            nbit = 0;
            byte = 0;
            tByte = t;
            return;
        }
        if (stato == BB_DATI_R)
        {
            nbit++;
            if (nbit < 8)
            {
                guida(t, ((byte << nbit) & 0x80) ? 2 : 0);
            }
            else
            {
                guida(t, 2);
                stato = BB_ACK_MASTER;
                masterAck = false;
            }
            return;
        }
        if (stato == BB_ACK_MASTER)
        {
            std::snprintf(s, sizeof(s), "0x%02X%s", byte, masterAck ? "" : " NACK");
            e->nota(sda, tByte, t, s);
            if (masterAck)
            {
                byte = (uint8_t)e->i2cLeggi(bus, 1);
                nbit = 0;
                tByte = t;
                stato = BB_DATI_R;
                guida(t, (byte & 0x80) ? 2 : 0);
            }
            else
            {
                stato = BB_ATTESA;
            }
            return;
        }
        return;
    }
    prevSda = d;
    prevScl = c;
}
