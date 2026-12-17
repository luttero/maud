package ij.imagej2;

import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Readers>ESRF Nexus-HDF5 settings")
public class EsrfReaderSettingsCommand implements Command {

    @Override
    public void run() {
        new Esrf_Nexus_Importer().configure();
    }
}
