import React, { useState } from "react";
import { Highlight, themes } from "prism-react-renderer";

// A small tabbed code sample for the home page hero. It always uses a dark
// theme, since it sits on the dark hero in both color modes.
export default function CodeTabs({ tabs }) {
  const [active, setActive] = useState(0);
  const tab = tabs[active];
  return (
    <div className="code-tabs">
      <div className="code-tabs__bar" role="tablist">
        {tabs.map((t, i) => (
          <button
            key={t.label}
            role="tab"
            aria-selected={i === active}
            className={
              i === active ? "code-tabs__tab code-tabs__tab--active" : "code-tabs__tab"
            }
            onClick={() => setActive(i)}
          >
            {t.label}
          </button>
        ))}
      </div>
      <Highlight theme={themes.oneDark} code={tab.code} language={tab.language}>
        {({ className, tokens, getLineProps, getTokenProps }) => (
          <pre className={`${className} code-tabs__pre`}>
            {tokens.map((line, i) => (
              <div key={i} {...getLineProps({ line })}>
                {line.map((token, key) => (
                  <span key={key} {...getTokenProps({ token })} />
                ))}
              </div>
            ))}
          </pre>
        )}
      </Highlight>
    </div>
  );
}
