//! Google OAuth for the Device Access (SDM) API.

use serde_json::Value;

pub const TOKEN_URL: &str = "https://oauth2.googleapis.com/token";
pub const SCOPES: &str = "https://www.googleapis.com/auth/sdm.service https://www.googleapis.com/auth/pubsub";

#[derive(Debug, Clone, PartialEq)]
pub struct OAuthTokens {
    pub access_token: String,
    pub refresh_token: Option<String>,
    /// Epoch ms when the access token expires.
    pub expires_at: i64,
}

/// Google partner-connections consent URL the user opens in a browser.
pub fn build_auth_url(client_id: &str, device_access_project_id: &str, redirect_uri: &str) -> String {
    let mut u = url::Url::parse(&format!("https://nestservices.google.com/partnerconnections/{device_access_project_id}/auth")).expect("url");
    u.query_pairs_mut()
        .append_pair("redirect_uri", redirect_uri)
        .append_pair("access_type", "offline")
        .append_pair("prompt", "consent")
        .append_pair("client_id", client_id)
        .append_pair("response_type", "code")
        .append_pair("scope", SCOPES);
    u.to_string()
}

pub async fn token_request(http: &reqwest::Client, token_url: &str, params: &[(&str, &str)]) -> anyhow::Result<OAuthTokens> {
    let res = http.post(token_url).form(params).send().await?;
    let status = res.status();
    let body: Value = res.json().await.unwrap_or(Value::Null);
    if !status.is_success() {
        let s = |k: &str| body.get(k).and_then(Value::as_str).unwrap_or("").to_string();
        anyhow::bail!("{}", format!("OAuth token request failed ({}): {} {}", status.as_u16(), s("error"), s("error_description")).trim());
    }
    Ok(OAuthTokens {
        access_token: body.get("access_token").map(|v| v.as_str().map(str::to_string).unwrap_or_else(|| v.to_string())).unwrap_or_default(),
        refresh_token: body.get("refresh_token").and_then(Value::as_str).map(str::to_string),
        expires_at: nunsolar_core::now_ms() + body.get("expires_in").and_then(Value::as_f64).unwrap_or(3600.0) as i64 * 1000,
    })
}

/// Refresh-token grant. Google usually omits refresh_token here: the current one is kept.
pub async fn refresh(http: &reqwest::Client, token_url: &str, client_id: &str, client_secret: &str, refresh_token: &str) -> anyhow::Result<OAuthTokens> {
    let mut t = token_request(
        http,
        token_url,
        &[("client_id", client_id), ("client_secret", client_secret), ("refresh_token", refresh_token), ("grant_type", "refresh_token")],
    )
    .await?;
    if t.refresh_token.is_none() {
        t.refresh_token = Some(refresh_token.to_string());
    }
    Ok(t)
}

/// Authorization-code grant (the Settings OAuth callback).
pub async fn exchange_code(http: &reqwest::Client, client_id: &str, client_secret: &str, code: &str, redirect_uri: &str) -> anyhow::Result<OAuthTokens> {
    token_request(
        http,
        TOKEN_URL,
        &[("client_id", client_id), ("client_secret", client_secret), ("code", code), ("grant_type", "authorization_code"), ("redirect_uri", redirect_uri)],
    )
    .await
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builds_the_partner_connections_url_with_project_id_scopes_and_offline_access() {
        let u = url::Url::parse(&build_auth_url("cid.apps.googleusercontent.com", "da-project-123", "http://localhost:3001/api/nest/oauth/callback")).unwrap();
        assert_eq!(u.host_str(), Some("nestservices.google.com"));
        assert_eq!(u.path(), "/partnerconnections/da-project-123/auth");
        let q: std::collections::HashMap<String, String> = u.query_pairs().into_owned().collect();
        assert_eq!(q["client_id"], "cid.apps.googleusercontent.com");
        assert_eq!(q["access_type"], "offline");
        assert_eq!(q["prompt"], "consent");
        assert!(q["scope"].contains("sdm.service"));
        assert!(q["scope"].contains("pubsub"));
        assert_eq!(q["redirect_uri"], "http://localhost:3001/api/nest/oauth/callback");
    }
}
