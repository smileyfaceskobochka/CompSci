// Render a Logisim-evolution .circ circuit to a PNG using Logisim's own
// component renderer. This is the same drawing path as the GUI's
// "File -> Export Image..." action, but without a dialog.
//
// Usage: java CircExport <input.circ> <output.png> [scale] [printerView]
//
// Compiled and launched by tools/export_circ.sh.

import com.cburch.logisim.comp.ComponentDrawContext;
import com.cburch.logisim.data.Bounds;
import com.cburch.logisim.file.Loader;
import com.cburch.logisim.file.LogisimFile;
import com.cburch.logisim.proj.Project;
import com.cburch.logisim.circuit.Circuit;
import com.cburch.logisim.circuit.CircuitState;

import java.awt.Color;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.image.BufferedImage;
import java.io.File;

import javax.imageio.ImageIO;
import javax.swing.JPanel;

public final class CircExport {
    private CircExport() {
    }

    public static void main(String[] args) throws Exception {
        if (args.length < 2) {
            System.err.println("usage: CircExport <input.circ> <output.png> [scale] [printerView]");
            System.exit(2);
        }
        File input = new File(args[0]);
        File output = new File(args[1]);
        double scale = args.length > 2 ? Double.parseDouble(args[2]) : 2.0;
        boolean printerView = args.length <= 3 || Boolean.parseBoolean(args[3]);

        Loader loader = new Loader(null);
        LogisimFile file = loader.openLogisimFile(input);
        Project project = new Project(file);
        Circuit circuit = file.getMainCircuit();

        BufferedImage measure = new BufferedImage(1, 1, BufferedImage.TYPE_INT_ARGB);
        Graphics2D mg = measure.createGraphics();
        Bounds bounds = circuit.getBounds(mg).expand(5);
        mg.dispose();
        System.out.println("bounds " + bounds.getX() + " " + bounds.getY() + " "
                + bounds.getWidth() + " " + bounds.getHeight());

        int width = (int) Math.round(bounds.getWidth() * scale);
        int height = (int) Math.round(bounds.getHeight() * scale);
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = image.createGraphics();
        g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
        g.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON);
        g.setColor(Color.WHITE);
        g.fillRect(0, 0, width, height);
        g.scale(scale, scale);
        g.translate(-bounds.getX(), -bounds.getY());

        JPanel component = new JPanel();
        CircuitState state = project.getCircuitState(circuit);
        ComponentDrawContext context =
                new ComponentDrawContext(component, circuit, state, g, g, printerView);
        circuit.draw(context, null);
        g.dispose();

        ImageIO.write(image, "PNG", output);
        System.out.println("wrote " + output + " " + width + "x" + height);
        System.exit(0);
    }
}
