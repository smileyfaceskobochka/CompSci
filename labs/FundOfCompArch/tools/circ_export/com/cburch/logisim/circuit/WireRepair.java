// Replacement for Logisim-evolution's WireRepair used only by the headless
// exporter. The original implementation can blow up while loading some
// hand-drawn .circ files (Runaway wire-overlap merge), so for export we keep
// the wires exactly as stored in the file. Rendering does not need the repair.
package com.cburch.logisim.circuit;

import java.util.Collections;
import java.util.Map;

public class WireRepair extends CircuitTransaction {
    private final Circuit circuit;

    public WireRepair(Circuit circuit) {
        this.circuit = circuit;
    }

    @Override
    protected Map<Circuit, Integer> getAccessedCircuits() {
        return Collections.singletonMap(circuit, READ_WRITE);
    }

    @Override
    protected void run(CircuitMutator mutator) {
        // Keep the loaded wiring untouched.
    }
}
