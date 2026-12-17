package ij;

//import ij.gui.MessageDialog;
import it.unitn.ing.rista.diffr.DataFileSet;

public final class AreaImage {

  private static volatile DataFileSet data;

  private AreaImage() {}

  private static final class Imaging {
    static final net.imagej.ImageJ INSTANCE = new net.imagej.ImageJ();
  }

  public static void open(DataFileSet dataset) {
    data = dataset;
    net.imagej.ImageJ imageJ = Imaging.INSTANCE;
    imageJ.ui().showUI();
    System.out.println("ImageJ2 version: " + imageJ.getVersion());
  }

  public static DataFileSet getData() {
    return data;
  }

}
