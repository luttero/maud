package ij.imagej2;

import ij.plugin.filter.SpectraProfiler;
import ij.plugin.filter.MaudImageFilter;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Spectra>Spectrum by linear integration")
public class SpectraProfilerCommand extends MaudFilterCommand {

  @Override
  protected MaudImageFilter createFilter() {
    return new SpectraProfiler();
  }
}
