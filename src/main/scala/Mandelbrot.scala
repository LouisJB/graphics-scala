
import java.awt.{Color, Graphics2D, Point, geom}
import java.awt.Dimension
import java.awt.Image
import java.awt.Color
import Math._
import scala.swing.MainFrame
import javax.swing.SwingUtilities
import scala.swing.{Frame, MainFrame, Panel, SimpleSwingApplication}
import scala.swing.BorderPanel
import java.awt.Rectangle
import java.awt.image.BufferedImage
import java.awt.RenderingHints
import scala.swing.event.Key
import scala.swing.event._
import scala.swing.Component
import javax.swing.Timer
import java.awt.{event => jae}

import utils._


object MandelbrotDemo {
  private val defaultSize = 800
  private val titleMsg = "Mandelbrot"
  private val zoomFactor = 2.0
  private val pixSize = 1
  private val defaultScale = 250.0
  private val defaultXloc = -2.25
  private val defaultYloc = -1.5
  private val defaultDepth = 25
  private val defaultColourOffsetSpeed = 4
  
  private val delayMs = 250.0

  // event and draw from awt so actually safe mutability here
  private var xScale = defaultScale
  private var yScale = defaultScale
  private var xLoc = defaultXloc
  private var yLoc = defaultYloc
  private var depth = defaultDepth
  private var showStats = false
  private var showDragRect = false

  private var mouseLoc = new Point(0, 0)
  private var mouseDownPoint = new Point(0, 0)
  private var draggedToPoint = new Point(0, 0)

  private var colourOffset = 0
  private var colourOffsetSpeed = defaultColourOffsetSpeed

  def rescale(upPoint: Point, size: Dimension) = {
    xLoc = xLoc + mouseDownPoint.x / xScale
    yLoc = yLoc + mouseDownPoint.y / yScale
    xScale  = xScale * size.width / abs(upPoint.x - mouseDownPoint.x)
    yScale  = yScale * size.height / abs(upPoint.y - mouseDownPoint.y)
  }

  def reset() = {
    xScale = defaultScale
    yScale = defaultScale
    xLoc = defaultXloc
    yLoc = defaultYloc
    depth = defaultDepth
    colourOffset = 0
  }

  def mkUi(frame: Frame): Panel = new Panel {
    val panelSize = defaultSize
    preferredSize = Dimension(panelSize, panelSize)
    focusable = true

    val timer = new Timer(delayMs.toInt, new jae.ActionListener() {
      def actionPerformed(e: jae.ActionEvent): Unit = {
        colourOffset += colourOffsetSpeed
        repaint()
      }
    })

    listenTo(keys)
    listenTo(mouse.clicks, mouse.moves)
    reactions += {
      case MousePressed(ource: Component, point: Point, modifiers: Key.Modifiers,
                        clicks: Int, triggersPopup: Boolean) =>
        mouseDownPoint = point
      case MouseMoved(source: Component, point: Point, modifiers: Key.Modifiers) =>
        mouseLoc = point
        repaint()
      case  MouseDragged(source: Component, point: Point, modifiers: Key.Modifiers) =>
        showDragRect = true
        draggedToPoint = point
        repaint()
      case MouseReleased(source: Component, point: Point, modifiers: Key.Modifiers,
                         clicks: Int, triggersPopup: Boolean) =>
        showDragRect = false
        rescale(point, size) // apply the zoom and new location rescaling on end drag rect
        repaint()
      case KeyPressed(_, key, modifiers, _) => key match {
        case Key.Plus | Key.I =>
          xScale = xScale * zoomFactor
          yScale = yScale * zoomFactor.toInt
        case Key.Minus =>
          xScale = xScale / zoomFactor
          yScale = yScale / zoomFactor
        case Key.Up => if (modifiers == Key.Modifier.Shift)
          yLoc *= 1.01
        else
          yLoc *= 1.1
        case Key.Down => if (modifiers == Key.Modifier.Shift)
          yLoc *= 0.99
        else
          yLoc *= 0.9
        case Key.Left => if (modifiers == Key.Modifier.Shift)
          xLoc *= 1.01
        else
          xLoc *= 1.1
        case Key.Right => if (modifiers == Key.Modifier.Shift)
          xLoc *= 0.99
        else
          xLoc *= 0.9
        case Key.D =>
          depth = min(depth * 1.2 + 1, Mandelbrot.maxDepth.toDouble).toInt
        case Key.E =>
          depth = max(depth / 1.2, 3).toInt - 1
        case Key.R =>
          reset()
        case Key.S =>
          showStats = !showStats
        case Key.C =>
          if (timer.isRunning) timer.stop else timer.start
        case Key.X | Key.Q | Key.Escape =>
          System.exit(0)
        case _ =>
      }
      case KeyReleased(_, _, _, _) =>
      repaint()
    }

    private val mamdelbrot = Mandelbrot(pixSize)

    override def paintComponent(g: Graphics2D): Unit = {
      super.paintComponent(g)
      
      // set up an offscreen screen buffer to render off
      val buffImg = new BufferedImage(size.width, size.height, BufferedImage.TYPE_INT_RGB)
      val g2d = buffImg.createGraphics()
      g2d.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)

      mamdelbrot.draw(g2d, size, xLoc, yLoc, xScale, yScale, depth, colourOffset)

      if (showDragRect) {
        g2d.setColor(Color.white)
        g2d.drawRect(
          min(mouseDownPoint.x, draggedToPoint.x), min(mouseDownPoint.y, draggedToPoint.y),
          abs(mouseDownPoint.x - draggedToPoint.x), abs(mouseDownPoint.y - draggedToPoint.y)
        )
      }
  
      if (showStats) {
        g2d.setColor(Color.white)
        g2d.drawString(s"xScale: $xScale, yScale: $yScale, depth: $depth", 10, 20)
        g2d.drawString(s"xLoc: $xLoc, yLoc: $yLoc", 10, 40)
        g2d.drawString(s"mouse: ${mouseLoc.x}, ${mouseLoc.y}", 10, 60)
        g2d.drawString(s"colour offset: ${colourOffset}", 10, 80)
      }

      // draw out the offline screen buffer to the displayed graphics screen, to display it
      val g2dr = g // g.asInstanceOf[Graphics2D]
      g2dr.drawImage(buffImg, 0, 0, null)
      g2d.dispose()
    }
  }

  def main(args: Array[String]): Unit = {
    println(s"Starting: $titleMsg")
    val winCloser = new WindowCloser()
    def createAndOpen(): Unit = {
      println(s"Creating GUI for: $titleMsg")
      val topFrame = new MainFrame()
      topFrame.peer.setUndecorated(false)
      topFrame.peer.setDefaultCloseOperation(javax.swing.WindowConstants.DISPOSE_ON_CLOSE)
      winCloser.addClosingHandler(topFrame)
      topFrame.bounds = new Rectangle(0, 0, defaultSize, defaultSize)
      topFrame.title = titleMsg
      topFrame.contents = new BorderPanel { add(mkUi(topFrame), BorderPanel.Position.Center) }
      topFrame.pack().centerOnScreen()
      topFrame.open()
      println("Open completed")
    }
    SwingUtilities.invokeAndWait { new Runnable {
      override def run(): Unit = createAndOpen()
    }}
    winCloser.waitOnClose()
    println("Ended")
  }
}

case class Mandelbrot(pixSize: Int) {
  import Mandelbrot._
  import Palettes._
  import Complex._

  private val palette = rainbowPalette

  def draw(g: Graphics2D, size: Dimension,
           xLoc: Double, yLoc: Double,
           xScale: Double, yScale: Double,
           depth: Int = maxDepth, colourOffset: Int = 0) = {
    val width = size.width
    val height = size.height
    val buffer = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB)
    val pixels = new Array[Int](width * height) // Use direct array
    val offset = Math.floorMod(colourOffset, paletteSize)

    for (x <- 0 until width by pixSize) {
      val cx = x / xScale + xLoc

      for (y <- 0 until height by pixSize) {
        val cy = y / yScale + yLoc
        
        val iter = computeMandelbrot(cx, cy, depth)
        val col = if (iter == depth)
          Color.black.getRGB
        else
          palette((iter + offset) % paletteSize)
        pixels(y * width + x) = col
      }
    }

    buffer.setRGB(0, 0, width, height, pixels, 0, width)
    g.drawImage(buffer, 0, 0, null)
  }

  // Optimized iteration (no allocations)
  private def computeMandelbrot(zx: Double, zy: Double, maxIter: Int): Int = {
    var re = zx
    var im = zy
    var iter = 0
    val maxRadiusSq = 4.0 // |z| > 2 → z² > 4

    while (iter < maxIter && (re * re + im * im) < maxRadiusSq) {
      val re2 = re * re - im * im
      im = 2 * re * im + zy
      re = re2 + zx
      iter += 1
    }
    iter
  }

  // older stuff
  private val colourPalette1 = (0 to maxDepth).map{ i =>
    i -> new Color(
        pow(i, 3).toInt % 255,
        pow(i, 7).toInt % 255,
        pow(i, 5).toInt % 255
      )
  }.toMap

  /**
   * highly optimzed version
   */
  def draw1(
    g: Graphics2D,
    size: Dimension,
    xLoc: Double,
    yLoc: Double,
    xScale: Double,
    yScale: Double,
    depth: Int,
    colourOffset: Int = 0
  ): Unit = {

    val width = size.width
    val height = size.height

    val image = new BufferedImage(
      width,
      height,
      BufferedImage.TYPE_INT_RGB
    )

    val pixels = new Array[Int](width * height)

    val paletteSize = maxDepth + 1
    val offset = Math.floorMod(colourOffset, paletteSize)

    // Precalculate colours
    val colourLookup = Array.tabulate(depth + 1) { n =>
      if (n == depth) Color.black.getRGB
      else colourPalette1((n + offset) % paletteSize).getRGB
    }

    val escapeColour = colourLookup(depth)

    // Check whether the vertical axis is symmetrical
    val symmetric = {
      val top = yLoc
      val bottom = (height - 1) / yScale + yLoc
      math.abs(top + bottom) < 1e-10
    }

    val rows = if (symmetric) (height + 1) / 2 else height

    for (j <- 0 until rows by pixSize) {

      val cy = j / yScale + yLoc

      for (i <- 0 until width by pixSize) {

        val cx = i / xScale + xLoc

        // Main cardioid / period-2 bulb tests
        val x = cx - 0.25
        val q = x * x + cy * cy

        val inCardioid =
          q * (q + x) <= 0.25 * cy * cy

        val bx = cx + 1.0
        val inBulb =
          bx * bx + cy * cy <= 0.0625

        val colour =
          if (inCardioid || inBulb) {
            escapeColour
          } else {

            var zr = cx
            var zi = cy

            var zr2 = zr * zr
            var zi2 = zi * zi

            var iterations = 0

            while (zr2 + zi2 < 4.0 && iterations < depth) {

              val nextZi = 2.0 * zr * zi + cy

              zr = zr2 - zi2 + cx
              zi = nextZi

              zr2 = zr * zr
              zi2 = zi * zi

              iterations += 1
            }

            colourLookup(iterations)
          }

        // Fill the pixel block
        val maxY = math.min(j + pixSize, height)
        val maxX = math.min(i + pixSize, width)

        var py = j

        while (py < maxY) {

          val row = py * width

          var px = i

          while (px < maxX) {
            pixels(row + px) = colour
            px += 1
          }

          // Mirror around the horizontal axis
          if (symmetric) {
            val mirrorY = height - 1 - py

            if (mirrorY != py) {
              val mirrorRow = mirrorY * width

              px = i

              while (px < maxX) {
                pixels(mirrorRow + px) = colour
                px += 1
              }
            }
          }

          py += 1
        }
      }
    }

    image.setRGB(0, 0, width, height, pixels, 0, width)
    g.drawImage(image, 0, 0, null)

    print(".")
  }

  /**
   * Optimized for speed version
   */
  def draw2(
    g: Graphics2D,
    size: Dimension,
    xLoc: Double,
    yLoc: Double,
    xScale: Double,
    yScale: Double,
    depth: Int,
    colourOffset: Int = 0
  ): Unit = {

    val width = size.width
    val height = size.height

    val paletteSize = maxDepth + 1

    for (i <- 0 until width by pixSize) {
      val cx = i / xScale + xLoc

      for (j <- 0 until height by pixSize) {
        val cy = j / yScale + yLoc

        var zr = cx
        var zi = cy

        var iterations = 0

        while (
          zr * zr + zi * zi < 4.0 &&
          iterations < depth
        ) {
          val zr2 = zr * zr
          val zi2 = zi * zi

          val nextZi = 2.0 * zr * zi + cy
          zr = zr2 - zi2 + cx
          zi = nextZi

          iterations += 1
        }

        val colour =
          if (iterations == depth)
            Color.black
          else
            colourPalette1((iterations + colourOffset) % paletteSize)

        g.setColor(colour)
        g.fillRect(i, j, pixSize, pixSize)
      }
    }

    print(".")
  }

  def drawSlow(g: Graphics2D, size: Dimension, xLoc: Double, yLoc: Double, xScale: Double, yScale: Double, depth: Int, colourOffset: Int = 0) = {
    for (i <- 0 to size.width by pixSize) {
      for (j <- 0 to size.height by pixSize) {
        val x = i / xScale + xLoc
        val y = j / yScale + yLoc
        val z0 = new Complex(x, y)
       
        var z = z0
        var iterations = 0
        var inSet = false

        // Mandelbrot looks for divergence up to max depth interations
        while (z.r < 2 && !inSet) {
          z = square(z) plus z0 // Mandelbrot
          //z = z mult sin(z)
          iterations += 1
          inSet = iterations == depth
        }
/*
        var isRoot = false
        while (!isRoot && !inSet) {
          val num = z.toPolar.pow(3).toCartesian minus 1
          val den = square(z) mult 3
          val znew = z minus (num divide den) plus z0
          iterations += 1
          isRoot = nearlyZero(num.r) || nearlyZero((znew minus z).r)
          z = znew
          inSet = iterations == depth
        }
*/
        val colour = if (inSet)
          Color.black
        else
          colourPalette1((iterations + colourOffset) % (maxDepth + 1))

        g.setColor(colour)
        g.drawRect(i, j, pixSize, pixSize)
      }
    }
    print(".")
  }

  def nearlyZero(x: Double, tol: Double = 0.001) = abs(x) < tol
}

object Mandelbrot {
  val maxDepth = 500
}

object Palettes {
  import Mandelbrot._
  val paletteSize = maxDepth + 1

  // Precompute palette
  val mbrotPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val hue = (iter * 256.0 / maxDepth).toInt % 256
      Color.getHSBColor(hue / 255.0f, 0.8f, 1.0f).getRGB
    }
  val rainbowPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val t = iter.toDouble / maxDepth

      val hue = (t * 360.0).toFloat
      val saturation = 0.95f
      val brightness =
        (0.65 + 0.35 * math.pow(math.sin(t * math.Pi * 8), 2)).toFloat

      Color.getHSBColor(
        hue / 360.0f,
        saturation,
        brightness
      ).getRGB
    }
  val ogPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val r = (pow(iter, 3).toInt % 256) << 16
      val g = (pow(iter, 7).toInt % 256) << 8
      val b = pow(iter, 5).toInt % 256
      (r | g | b)
  }  
}

case class Complex(val re: Double, val im: Double) {
  def r =
    sqrt(re * re + im * im)
  infix def plus(other: Complex) =
    Complex(re + other.re, im + other.im)
  infix def minus(other: Complex) =
    Complex(re - other.re, im - other.im)
  infix def minus(otherRe: Double) =
    Complex(re - otherRe, im)
  // ((a+ib)(c+id)=(ac-bd)+i(ad+bc)\)
  infix def mult(other: Complex) =
    Complex(re * other.re - this.im * other.im, re * other.im + im * other.re)
  infix def mult(scalar: Double) =
    Complex(re *  scalar, im * scalar)
  infix def divide(other: Complex) = {
    val d = pow(other.re, 2.0) + pow(other.im, 2.0)
    Complex(
      (re * other.re + im * other.im) / d,
      (im * other.re - re * other.im) / d
    )
  }

  def toPolar = Polar(r, atan(im/re))
}
case object Complex {
  def square(c: Complex) =
    Complex(c.re * c.re - c.im * c.im, 2.0 * c.re * c.im)

  // sin(𝑎 + 𝑏𝑖) = sin 𝑎 cosh 𝑏 + 𝑖cos𝑎 sinh 𝑏
  def sin(c: Complex) =
    Complex(Math.sin(c.re) * cosh(c.im), cos(c.re) * sinh(c.im))
}

case class Polar(r : Double, theta: Double) {
  def pow(n: Double) = Polar(Math.pow(r, n), n * theta)
  def toCartesian = Complex(r * cos(theta), r * Math.sin(theta))
}
