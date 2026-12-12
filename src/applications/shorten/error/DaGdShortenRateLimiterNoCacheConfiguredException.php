<?php

final class DaGdShortenRateLimiterNoCacheConfiguredException
  extends DaGdShortenException {

  public function getPublicMessage() {
    return 'Configuration error';
  }

  public function getPrivateMessage() {
    return 'Rate limiting requires a cache backend to be configured';
  }
}
