<?php

class DaGdRequest {
  private $cookies = array();
  private $request = array();
  private $server = array();
  private $method;
  private $route_matches = array();
  private $session;

  public function setCookies($cookies) {
    $this->cookies = $cookies;
    try {
      $this->session = id(new DaGdSession())->loadSession($this);
    } catch (Throwable $ex) {
      // If we fail to initialize the session, it is likely that someone
      // manipulated the session cookies in some way. Continue without using
      // the session, let DaGdResponse clear out the old cookies, and start
      // anew.
      statsd_bump('setCookies_manipulated_session');
      error_log($ex);
      $this->session = new DaGdSession();
    }
    return $this;
  }

  public function getCookies() {
    return $this->cookies;
  }

  public function getCookie($cookie, $default = null) {
    return idx($this->cookies, $cookie, $default);
  }

  public function setRequest($request) {
    $this->request = $request;
    return $this;
  }

  public function getRequest() {
    return $this->request;
  }

  public function setServer($server) {
    $this->server = $server;
    $this->method = $_SERVER['REQUEST_METHOD'];
    return $this;
  }

  public function getServer() {
    return $this->server;
  }

  public function getMethod() {
    return $this->method;
  }

  public function setRouteMatches($route_matches) {
    $this->route_matches = $route_matches;
    return $this;
  }

  public function getRouteMatches() {
    return $this->route_matches;
  }

  public function getRouteComponent($idx, $default = null, $urldecode = false) {
    $val = idx($this->route_matches, $idx, $default);
    if ($val === null) {
      // It's reasonable that we might get null here, possibly as a default.
      // We special case it. But if we get something "fancier" back (that isn't
      // a string) we'll throw below, because it's probably a bug.
      return $val;
    }
    if ($urldecode) {
      if (is_string($val)) {
        return urldecode($val);
      } else {
        throw new Exception('Cannot urldecode non-string route component.');
      }
    }
    return $val;
  }

  public function getSession() {
    if (!$this->session) {
      throw new Exception(
        'setCookies() must be called before a session can be established');
    }
    return $this->session;
  }

  public function getParamOrDefault(
    $key,
    $default = null,
    $allow_empty = false,
    $empty_default = null) {

    $raw_request = $this->getRequest();
    if ($allow_empty &&
        array_key_exists($key, $raw_request) &&
        strlen($raw_request[$key]) == 0) {
      return $empty_default;
    }
    return idx($raw_request, $key, $default);
  }

  /**
   * A shorter alias for getParamOrDefault().
   */
  public function param(
    $key,
    $default = null,
    $allow_empty = false,
    $empty_default = null) {

    return $this->getParamOrDefault(
      $key,
      $default,
      $allow_empty,
      $empty_default);
  }

  public function getHeaders() {
    $headers = array();
    foreach ($this->server as $k => $v) {
      if (strpos($k, 'HTTP_') === 0) {
        $k = substr($k, strlen('HTTP_'));
        $headers[$k] = $v;
      }
    }
    return $headers;
  }

  public function getHeader($header) {
    $header = strtoupper($header);
    $header = str_replace('-', '_', $header);
    $header = 'HTTP_'.$header;
    return idx($this->server, $header);
  }

  public function wantsCow() {
    return $this->getParamOrDefault('cow', false, true, true);
  }

  /**
   * Does the Accept header explicitly advertise an HTML representation?
   *
   * Unlike wantsText(), this intentionally ignores query parameters. Security
   * decisions must not be bypassable by adding something like ?text=1 to a
   * URL.
   */
  public function acceptsHTML() {
    $accept = $this->getHeader('Accept');
    if (!$accept) {
      return false;
    }

    $accept = strtolower(str_replace(' ', '', $accept));
    $html_accept_regex = implode('|', DaGdConfig::get('general.html_accept'));
    return (bool)preg_match('#(?:'.$html_accept_regex.')#i', $accept);
  }

  public function wantsText() {
    $text = $this->getParamOrDefault('text', null, true, true);
    if ($text !== null) {
      return $text;
    }

    return !$this->acceptsHTML();
  }

  public function wantsJson() {
    return $this->getParamOrDefault('json', false, true, true);
  }

  public function getClientIP() {
    $trusted_proxies = DaGdConfig::get('general.trusted_proxies');
    $connecting_ip = idx($this->server, 'REMOTE_ADDR');
    if (in_array($connecting_ip, $trusted_proxies) &&
        $this->getHeader('x-dagd-proxy') &&
        $proxied_ip = $this->getHeader('X-Forwarded-For')) {
      return $proxied_ip;
    }
    return $connecting_ip;
  }

  public function getFullRequestUri($include_querystring = true) {
    $protocol = idx($this->getServer(), 'HTTPS') ? 'https' : 'http';
    $host_and_port = idx($this->getServer(), 'HTTP_HOST');
    $path = idx($this->getServer(), 'REQUEST_URI');

    if (!$include_querystring) {
      $path = strtok($path, '?');
    }

    return $protocol.'://'.$host_and_port.$path;
  }
}
