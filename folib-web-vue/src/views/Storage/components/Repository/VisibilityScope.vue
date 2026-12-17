<template>
  <a-spin :spinning="loading">
    <a-row :gutter="[24]" style="padding-top: 10px;">
      <a-col :span="24">
        <a-card :bordered="false" class="header-solid">
          <template #title>
            <h6>{{ $t('Storage.VisibilityRange') }}</h6>
            <p>{{ $t('Storage.VisibilityRangeTip') }}</p>
          </template>
          <a-radio-group v-model="scope">
            <a-radio :value="1">{{ $t('Storage.ScopeStorage') }}</a-radio>
            <a-radio :value="2">{{ $t('Storage.ScopePublic') }}</a-radio>
          </a-radio-group>
        </a-card>
      </a-col>
    </a-row>
    <a-row>
      <a-col :span="24" style="text-align: right;">
        <a-button type="primary" :loading="saving" :disabled="!loaded" @click="submit">{{ $t('Storage.Save') }}</a-button>
        <a-button class="ml-10" @click="reset">{{ $t('Storage.Cancel') }}</a-button>
      </a-col>
    </a-row>
  </a-spin>
</template>
<script>
import {
  getRepositoryPermission,
  repositoryPermission
} from "@/api/folib"

export default {
  name: "VisibilityScope",
  props: {
    folibRepository: {
      type: Object,
      default: () => ({}),
    },
    settingVisible: {
      type: Boolean,
      default: false,
    },
  },
  data() {
    return {
      loading: false,
      saving: false,
      loaded: false,
      scope: 1,
      sourceScope: 1,
      allowAnonymous: true,
    }
  },
  watch: {
    settingVisible(val) {
      if (val) {
        this.loadData()
      }
    },
  },
  created() {
    if (this.settingVisible) {
      this.loadData()
    }
  },
  methods: {
    loadData() {
      if (!this.folibRepository || !this.folibRepository.storageId || !this.folibRepository.id) {
        return
      }
      this.loading = true
      this.loaded = false
      getRepositoryPermission({
        storageId: this.folibRepository.storageId,
        repositoryId: this.folibRepository.id,
      }).then((res) => {
        this.scope = res.scope
        this.sourceScope = res.scope
        this.allowAnonymous = typeof res.allowAnonymous === 'boolean' ? res.allowAnonymous : true
        this.loaded = true
      }).catch((err) => {
        let error = (err.response && err.response.data) ? err.response.data : this.$t('Storage.UnknownError')
        this.$notification.error({
          message: error,
        })
      }).then(() => {
        this.loading = false
      })
    },
    reset() {
      this.scope = this.sourceScope
    },
    submit() {
      if (!this.loaded) {
        return
      }
      if (this.scope !== 1 && this.scope !== 2) {
        this.$notification.warning({
          message: this.$t('Storage.VisibilityRange'),
        })
        return
      }
      this.saving = true
      repositoryPermission(this.folibRepository.storageId, this.folibRepository.id, {
        scope: this.scope,
        allowAnonymous: this.allowAnonymous,
      }).then(() => {
        this.sourceScope = this.scope
        this.$notification.success({
          message: this.$t('Storage.OperationSuccessful'),
        })
        this.$emit('settingDrawerClose')
      }).catch((err) => {
        let msg = (err.response && err.response.data && err.response.data.message) ? err.response.data.message : (err.response && err.response.data ? err.response.data : this.$t('Storage.UnknownError'))
        this.$notification.error({
          message: msg,
        })
      }).then(() => {
        this.saving = false
      })
    },
  },
}
</script>
