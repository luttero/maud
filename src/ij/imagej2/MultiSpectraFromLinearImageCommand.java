package ij.imagej2;

import ij.plugin.filter.MultiSpectraFromLinearImage;
import ij.plugin.filter.MaudImageFilter;
import org.scijava.command.Command;
import org.scijava.plugin.Plugin;

@Plugin(type = Command.class, menuPath = "Plugins>MAUD>Spectra>Multi-Spectra from linear image")
public class MultiSpectraFromLinearImageCommand extends MaudFilterCommand {

  @Override
  protected MaudImageFilter createFilter() {
    return new MultiSpectraFromLinearImage();
  }
}
