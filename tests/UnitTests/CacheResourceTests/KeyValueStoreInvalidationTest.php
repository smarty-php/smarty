<?php

/**
 * Regression test for combined cache invalidation with an empty cache_id.
 *
 * @see https://github.com/smarty-php/smarty/issues/1216
 */
class KeyValueStoreInvalidationTest extends PHPUnit_Smarty
{
    public function testCombinedInvalidationWithEmptyCacheIdIsRecognized()
    {
        $probe = new class extends \Smarty\Cacheresource\KeyValueStore {
            private $entries = array();

            protected function read(array $keys)
            {
                return array_intersect_key($this->entries, array_flip($keys));
            }

            protected function write(array $keys, $expire = null)
            {
                $this->entries = array_replace($this->entries, $keys);
                return true;
            }

            protected function delete(array $keys)
            {
                foreach ($keys as $key) {
                    unset($this->entries[$key]);
                }
                return true;
            }

            public function probe($cacheId)
            {
                $uid = 'uid';
                $name = 'normal.tpl';
                $compileId = 'versioned-compile';
                $cid = $uid . '#' . $this->sanitize($name) . '#'
                    . $this->sanitize($cacheId) . '#' . $this->sanitize($compileId);
                $this->invalidate($cid, $name, $cacheId, $compileId, $uid);
                return $this->getLatestInvalidationTimestamp(
                    $cid,
                    $name,
                    $cacheId,
                    $compileId,
                    $uid
                ) > 0;
            }
        };

        $this->assertTrue($probe->probe(''));
        $this->assertTrue($probe->probe('one'));
    }
}
