<?php

/**
 * This is an initial attempt at application-level short URL scan prevention.
 *
 * We have seen where people (like the "researchers" behind
 * https://swarmtraces.org/) use hundreds of IPs across multiple /24s to try
 * to scan/copy the entire database.
 *
 * We aim to prevent this by counting how often an IP accesses short URLs
 * which do not exist. Most users will have a singular short URL
 * link and go to it successfully. If someone gets a bunch of 404s within a
 * short time, that indicates a likely scan.
 *
 * This uses a fixed window for simplicity, not a sliding window.
 */
final class DaGdShortURLEnumerationRateLimiter {
  private $controller;
  private $client_ip;
  private $events;
  private $window;
  private $ban_duration;
  private $excluded_ips;
  private $cache;

  public function __construct(DaGdController $controller) {
    $this->controller = $controller;
    $this->client_ip = $this->controller->getRequest()->getClientIP();
    $this->events = DaGdConfig::get('shorten.enumeration_events');
    $this->window = DaGdConfig::get('shorten.enumeration_window');
    $this->ban_duration = DaGdConfig::get('shorten.enumeration_ban_duration');
    $this->excluded_ips = DaGdConfig::get('shorten.enumeration_exclude_ips');
    $this->cache = $this->controller->cache();

    if (!$this->cache && ($this->events || $this->window)) {
      // Without a cache backend at all, we cannot do much here.
      // If this functionality is configured and no cache backend is, bail.
      throw new DaGdShortenRateLimiterNoCacheConfiguredException();
    }
  }

  public function isClientBanned() {
    if (in_array($this->client_ip, $this->excluded_ips)) {
      return false;
    }

    $key = 'DaGdShortURLEnumerationRateLimiter:ban:'.$this->client_ip;
    $is_banned = $this->cache->get($key, false);
    if ($is_banned) {
      statsd_bump('enumeration_rate_limiter_banned_hit');
    }
    return $is_banned;
  }

  public function ban() {
    $key = 'DaGdShortURLEnumerationRateLimiter:ban:'.$this->client_ip;
    $this->cache->set($key, true, $this->ban_duration);
  }

  public function targetDidNotExist() {
    if ($this->events === 0 && $this->window === 0) {
      // If these are both zero, then rate-limiting is disabled, so do nothing.
      return;
    }

    if (in_array($this->client_ip, $this->excluded_ips)) {
      return;
    }

    $key = 'DaGdShortURLEnumerationRateLimiter:404_counter:'.$this->client_ip;
    $this->cache->increase($key, 1, $this->window);
    $count_in_window = $this->cache->get($key, 0);
    if ($count_in_window >= $this->events) {
      // Add to ban list
      $this->ban();
      statsd_bump('enumeration_rate_limiter_ban');
      // And delete the now-useless window counter key
      $this->cache->delete($key);
    }
  }
}
