// Reference for tests/gen-encoding-parity.py: the JDK's XML parser (Xerces).
// stdin: one document per line, hex octets. stdout: one line per document,
// "T <hex of the root's text as UTF-8>" or "E <exception class>".
import java.io.*;
import java.nio.charset.StandardCharsets;
import java.util.HexFormat;
import javax.xml.parsers.DocumentBuilderFactory;

public class EncodingRef {
    public static void main(String[] args) throws Exception {
        BufferedReader in = new BufferedReader(new InputStreamReader(System.in, StandardCharsets.US_ASCII));
        HexFormat hex = HexFormat.of();
        for (String line; (line = in.readLine()) != null; ) {
            byte[] octets = hex.parseHex(line.trim());
            try {
                var builder = DocumentBuilderFactory.newInstance().newDocumentBuilder();
                builder.setErrorHandler(null);
                var doc = builder.parse(new ByteArrayInputStream(octets));
                String text = doc.getDocumentElement().getTextContent();
                System.out.println("T " + hex.formatHex(text.getBytes(StandardCharsets.UTF_8)));
            } catch (Exception e) {
                System.out.println("E " + e.getClass().getSimpleName());
            }
        }
    }
}
