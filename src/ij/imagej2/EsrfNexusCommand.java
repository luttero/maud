package ij.imagej2;

import java.io.File;
import org.scijava.command.ContextCommand;
import org.scijava.command.Command;
import org.scijava.plugin.Parameter;
import org.scijava.plugin.Plugin;
import org.scijava.widget.FileWidget;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>Open NeXus Detector Frames...")
public class EsrfNexusCommand extends ContextCommand {

    @Parameter(label = "NeXus master file", style = FileWidget.OPEN_STYLE, persist = false)
    private File inputFile;

    @Override
    public void run() {
        if (inputFile == null || !inputFile.isFile()) {
            cancel("Choose an existing NeXus or HDF5 file.");
            return;
        }
        new Esrf_Nexus_Importer().open(inputFile.toPath().toAbsolutePath());
    }
}
