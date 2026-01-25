package cc.listful.app;

import android.app.Activity;
import android.os.Bundle;
import android.webkit.WebChromeClient;
import android.webkit.WebView;
import android.webkit.WebViewClient;

public class MainActivity extends Activity {
  private static final String START_URL = "https://listful.cc";
  private WebView webView;

  @Override
  protected void onCreate(Bundle savedInstanceState) {
    super.onCreate(savedInstanceState);
        
    webView = new WebView(this);
    webView.setWebViewClient(new WebViewClient());
    webView.setWebChromeClient(new WebChromeClient());
    webView.getSettings().setJavaScriptEnabled(true);
    webView.getSettings().setDomStorageEnabled(true);
    webView.loadUrl(START_URL);
        
    setContentView(webView);
  }

  @Override
  public void onBackPressed() {
    if (webView.canGoBack() && webView.getUrl() != START_URL) {
      webView.goBack();
    } else {
      super.onBackPressed();
    }
  }
}
