package cc.listful.app;

import android.app.Activity;
import android.content.Intent;
import android.graphics.Color;
import android.net.Uri;
import android.os.Bundle;
import android.view.ViewGroup;
import android.webkit.WebChromeClient;
import android.webkit.WebResourceRequest;
import android.webkit.WebView;
import android.webkit.WebViewClient;
import android.widget.LinearLayout;

public class MainActivity extends Activity {
  private static final String START_URL = "https://listful.cc";
  private WebView webView;

  @Override
  protected void onCreate(Bundle savedInstanceState) {
    super.onCreate(savedInstanceState);

    webView = new WebView(this);
    webView.setWebViewClient(new WebViewClient() {
      @Override
      public boolean shouldOverrideUrlLoading(WebView view, WebResourceRequest request) {
        Uri uri = request.getUrl();
        return maybeBrowseUri(view, uri);
      }
    });

    // This gets confirm(), prompt(), alert(), etc.
    webView.setWebChromeClient(new WebChromeClient());

    // Uncomment to allow debugging via remote Chrome.
    // webView.setWebContentsDebuggingEnabled(true);

    webView.getSettings().setJavaScriptEnabled(true);
    webView.getSettings().setDomStorageEnabled(true);

    LinearLayout layout = new LinearLayout(this);
    layout.setOrientation(LinearLayout.VERTICAL);
    layout.setBackgroundColor(Color.parseColor("#333333"));
    layout.setPadding(0, getStatusBarHeight(), 0, 0);

    webView.setLayoutParams(new ViewGroup.LayoutParams(
      ViewGroup.LayoutParams.MATCH_PARENT,
      ViewGroup.LayoutParams.MATCH_PARENT
    ));
    layout.addView(webView);

    setContentView(layout);

    Uri uri = getIntent().getData();
    if (uri != null) {
      if (!maybeBrowseUri(webView, uri))
        webView.loadUrl(uri.toString());
    } else {
      webView.loadUrl(START_URL);
    }
  }

  @Override
  public void onBackPressed() {
    if (webView.canGoBack()) {
      webView.goBack();
    } else {
      super.onBackPressed();
    }
  }

  @Override
  protected void onNewIntent(Intent intent) {
    super.onNewIntent(intent);

    Uri uri = intent.getData();
    if (uri != null) {
      if (!maybeBrowseUri(webView, uri))
        webView.loadUrl(uri.toString());
      }
  }

  private boolean maybeBrowseUri(WebView view, Uri uri) {
    String path = uri.getPath();

    if (path != null && path.startsWith("/manual")) {
      Intent intent = new Intent(Intent.ACTION_VIEW, uri);
      intent.addCategory(Intent.CATEGORY_BROWSABLE);
      intent.setFlags(Intent.FLAG_ACTIVITY_NEW_TASK);
      view.getContext().startActivity(Intent.createChooser(intent, "Open with"));
      return true;
    }
    return false;
  }

  private int getStatusBarHeight() {
    int result = 0;
    int resourceId = getResources().getIdentifier(
      "status_bar_height", "dimen", "android");
    if (resourceId > 0) {
      result = getResources().getDimensionPixelSize(resourceId);
    }
    return result;
  }
}
