use serde_json::Value;

use ad4m_client::types::{Agent, LinkExpression, PerspectiveExpression, SentPerspectiveMessage};

/// One field of a hydrated instance as text: a string as it is, the items of a
/// collection separated by commas, anything else as JSON.
pub fn field_text(value: &Value) -> String {
    match value {
        Value::String(string) => string.clone(),
        Value::Array(items) => items.iter().map(field_text).collect::<Vec<_>>().join(", "),
        other => other.to_string(),
    }
}

fn maybe_decode_literal(uri: String) -> String {
    let literal = if uri.starts_with("literal://") {
        uri.replacen("literal://", "", 1)
    } else if uri.starts_with("literal:") {
        uri.replacen("literal:", "", 1)
    } else {
        return uri;
    };

    if literal.starts_with("string:") {
        let string = literal.replacen("string:", "", 1);
        urlencoding::decode(&string)
            .map(|s| s.to_string())
            .unwrap_or(string)
    } else if literal.starts_with("number:") {
        literal.replacen("number:", "", 1)
    } else if literal.starts_with("json:") {
        let json = literal.replacen("json:", "", 1);
        if let Ok(decoded_json) = urlencoding::decode(&json) {
            let decoded_json_string = decoded_json.to_string().replace("\\'", "'");
            match serde_json::from_str::<serde_json::Value>(&decoded_json_string) {
                Ok(expression) => return expression["data"].to_string(),
                Err(e) => {
                    println!("Failed to decode json literal: {}", e);
                    return decoded_json.to_string();
                }
            }
        } else {
            println!("Failed to decode url encoding");
        }
        json
    } else {
        literal
    }
}

pub fn print_link(link: LinkExpression) {
    let source = maybe_decode_literal(link.data.source);
    let target = maybe_decode_literal(link.data.target);

    match link.data.predicate {
        Some(pred) => {
            let predicate = maybe_decode_literal(pred);
            println!(
                "\x1b[90m[{}] \x1b[35m{} \x1b[97m--\x1b[95m{}\x1b[97m--> \x1b[32m{} \x1b[34m({})",
                link.timestamp, source, predicate, target, link.author
            );
        }
        None => {
            println!(
                "\x1b[90m[{}] \x1b[35m{} \x1b[97m----> \x1b[32m{} \x1b[34m({})",
                link.timestamp, source, target, link.author
            );
        }
    }
}

pub fn print_agent(agent: Agent) {
    println!("\x1b[36mDID: \x1b[97m{}", agent.did);
    println!(
        "\x1b[36mDirect message language: \x1b[97m{}",
        agent
            .direct_message_language
            .unwrap_or_else(|| "<NOT SET>".to_string())
    );
    println!("\x1b[36mPublic Perspective:");
    if let Some(perspective) = agent.perspective {
        for link in perspective.links {
            print_link(link);
        }
    }
}

pub fn print_message_perspective(perspective: PerspectiveExpression) {
    println!("\x1b[36mFrom: {}", perspective.author);
    println!("\x1b[36mTimestamp: {}", perspective.timestamp);
    for link in perspective.data.links {
        print_link(link);
    }
}

pub fn print_sent_message_perspective(sent: SentPerspectiveMessage) {
    println!("\x1b[36mTo: {}", sent.recipient);
    println!("\x1b[36mTimestamp: {}", sent.message.timestamp);
    for link in sent.message.data.links {
        print_link(link);
    }
}

#[cfg(test)]
mod tests {
    use super::field_text;
    use serde_json::json;

    #[test]
    fn field_text_prints_strings_bare_and_collections_joined() {
        assert_eq!(field_text(&json!("Write")), "Write");
        assert_eq!(
            field_text(&json!(["tag://a", "tag://b"])),
            "tag://a, tag://b"
        );
        assert_eq!(field_text(&json!(3)), "3");
        assert_eq!(field_text(&json!(true)), "true");
    }
}
