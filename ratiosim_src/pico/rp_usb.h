#pragma once

#include <cstdint>
#include <deque>
#include <vector>

class Rp2040;

class UsbCdc
{
public:
    UsbCdc(Rp2040 *c, std::vector<uint8_t> *dpram);
    void reset();
    uint32_t leggi(uint32_t off);
    void scrivi(uint32_t off, uint32_t v, uint32_t grezzo);
    void dpramScritta(uint32_t off);
    void aggiorna(int64_t ns);
    int64_t prossimo() const;
    void ricevi(uint8_t b);
    bool connessa() const
    {
        return fase == FASE_PRONTA;
    }

    std::deque<uint8_t> uscita;

private:
    enum Fase
    {
        FASE_SPENTA,
        FASE_RESET,
        FASE_INDIRIZZO,
        FASE_CONFIG_BREVE,
        FASE_CONFIG_INTERA,
        FASE_IMPOSTA_CONFIG,
        FASE_LINE_CODING,
        FASE_LINE_CODING_DATI,
        FASE_LINEA,
        FASE_PRONTA
    };

    Rp2040 *chip;
    std::vector<uint8_t> *ram;
    uint32_t addrEndp = 0;
    uint32_t mainCtrl = 0;
    uint32_t sieCtrl = 0;
    uint32_t sieStatus = 0;
    uint32_t intEpCtrl = 0;
    uint32_t buffStatus = 0;
    uint32_t epAbort = 0;
    uint32_t epAbortDone = 0;
    uint32_t epStallArm = 0;
    uint32_t nakPoll = 0;
    uint32_t epStatusStallNak = 0;
    uint32_t muxing = 0;
    uint32_t pwr = 0;
    uint32_t intE = 0;
    uint32_t intF = 0;
    uint32_t sof = 0;

    Fase fase = FASE_SPENTA;
    int64_t tReset = INT64_MAX;
    int64_t tIn[16];
    int64_t tOut[16];
    bool inPendente[16];
    bool outPendente[16];
    std::vector<uint8_t> datiEp0;
    int richiestiEp0 = 0;
    bool statoOutEp0 = false;
    std::vector<uint8_t> descrittori;
    int epIn = -1;
    int epOut = -1;
    int interfacciaCdc = 0;
    std::deque<uint8_t> ingresso;

    uint32_t intRaw() const;
    void aggiornaIrq();
    uint32_t controlloBuffer(int ep, bool out) const;
    void scriviControlloBuffer(int ep, bool out, uint32_t v);
    uint32_t indirizzoBuffer(int ep, bool out) const;
    void inviaSetup(uint8_t tipo, uint8_t richiesta, uint16_t valore, uint16_t indice, uint16_t lunghezza);
    void bufferPronto(int ep, bool out);
    void completaIn(int ep);
    void completaOut(int ep);
    void datiControllo(const uint8_t *d, int n, bool corto);
    void statoControllo();
    void analizzaDescrittori();
};
