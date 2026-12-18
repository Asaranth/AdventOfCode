package aoc2020;

import java.util.List;
import java.util.logging.Logger;

/**
 * Day 25: Combo Breaker.
 * <p>
 * Reverses the cryptographic handshake protocol between an RFID keycard and door lock using modular arithmetic.
 * Determines the secret loop size for the card public key and derives the resulting shared encryption key.
 */
public class Day25 {
    private Day25() {/* This utility class should not be instantiated */}

    private static final Logger LOGGER = Logger.getLogger(Day25.class.getName());
    private static final long MODULO = 20201227;
    private static final long INITIAL_SUBJECT_NUMBER = 7;

    /**
     * Finds the secret loop size required to transform the initial subject number (7) into the target public key.
     *
     * @param targetPublicKey the target public key to match
     * @return the number of loop iterations
     */
    private static long findLoopSize(long targetPublicKey) {
        long value = 1;
        long loopSize = 0;
        while (value != targetPublicKey) {
            value = (value * INITIAL_SUBJECT_NUMBER) % MODULO;
            loopSize++;
        }
        return loopSize;
    }

    /**
     * Transforms a subject number using the specified loop size under modulo 20201227.
     *
     * @param subjectNumber the subject number to transform
     * @param loopSize the number of transformation cycles to perform
     * @return the resulting transformed value
     */
    private static long transform(long subjectNumber, long loopSize) {
        long value = 1;
        for (long i = 0; i < loopSize; i++) {
            value = (value * subjectNumber) % MODULO;
        }
        return value;
    }

    /**
     * Derives the shared encryption key by cracking the card's loop size and transforming the door's public key.
     *
     * @param cardPublicKey the public key of the RFID card
     * @param doorPublicKey the public key of the door lock
     * @return the resulting shared encryption key
     */
    private static long solve(long cardPublicKey, long doorPublicKey) {
        long cardLoopSize = findLoopSize(cardPublicKey);
        return transform(doorPublicKey, cardLoopSize);
    }

    public static void run() {
        String input = Utils.getInputData(25);
        List<Long> keys = input.lines().map(String::strip).filter(s -> !s.isEmpty()).map(Long::parseLong).toList();

        long cardPublicKey = keys.get(0);
        long doorPublicKey = keys.get(1);

        LOGGER.info(() -> "Solution: " + solve(cardPublicKey, doorPublicKey));
    }
}
