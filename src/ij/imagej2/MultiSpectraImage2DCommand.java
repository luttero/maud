package ij.imagej2;

import ij.plugin.filter.MultiSpectraImage2D;
import ij.plugin.filter.MaudImageFilter;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Spectra>Multi-Spectra from normal transmission/reflection image")
public class MultiSpectraImage2DCommand extends MaudFilterCommand {

  @Override
  protected MaudImageFilter createFilter() {
    return new MultiSpectraImage2D();
  }
}
