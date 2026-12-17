package ij.imagej2;

import ij.plugin.filter.MultiSpectraFromReflectionFlatCCD;
import ij.plugin.filter.MaudImageFilter;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Spectra>Multi-Spectra from flat reflection image")
public class MultiSpectraFromReflectionFlatCCDCommand extends MaudFilterCommand {

  @Override
  protected MaudImageFilter createFilter() {
    return new MultiSpectraFromReflectionFlatCCD();
  }
}
